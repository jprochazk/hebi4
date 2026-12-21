## Unsafe code

This project uses unsafe code in a few targeted places.

Care is taken to ensure soundness and most importantly _correctness_ of the compiler and VM.
Every corner of the implementation is tested. Every test must pass `miri`.
Unsafe code is paired with SAFETY comments as appropriate.
Code exposed to users must not be able to cause UB unless it is marked `unsafe`.

The ultimate goal here is to match or exceed the performance of programming languages in the
same category. Right now our main benchmark target is Lua 5.5. That's difficult to do: most of
those languages are written in C or C++, which are inherently unsafe languages, and they rely
on unchecked pointer manipulation for their performance characteristics.

To give a concrete example, the "traditional" way to write a bytecode interpreter in Rust is
to use a loop with a large `match` statement in it:

```rust
fn interpreter(bytecode: &[Instruction], stack: &mut [Value]) {
  let mut pc = 0;
  loop {
    match bytecode[pc] {
      Instruction::Nop => {}
      Instruction::Mov { src, dst } => {
        stack[dst] = stack[src];
      }
      Instruction::Jmp { offset } => {
        pc = pc.wrapping_add_signed(offset);
        continue;
      }
      Instruction::Halt => return,
    }
    pc += 1;
  }
}
```

This is perfectly functional, and it's fully safe. Unfortunately, it's also hopelessly slow:

- Stack accesses require bounds checks. Our bytecode compiler knows how large `stack`
  must be at the time it generates bytecode. So why are we doing any bounds checks?
- Reading an instruction also requires a bounds check.

The worst part is that the `loop+match` pattern (probably) won't be recognized by LLVM, and
optimized to "threaded" dispatch, where each instruction handler directly jumps to the next one.
Instead, they'll jump to the start of the loop, and _then_ jump to the next instruction handler.
This is not great for branch prediction.

In C, you can do something like this:

```c
void interpreter(Instruction* bytecode, Value* stack) {
  static const void* jump_table[] = {&&nop, &&mov, &&jmp, &&halt};

  Instruction insn = *bytecode;
  goto *jump_table[opcode(insn)];

  nop: {
    insn = *++bytecode;
    goto *jump_table[opcode(insn)];
  };

  mov: {
    Reg src = operand_a8(insn);
    Reg dst = operand_b8(insn);
    stack[dst] = stack[src];

    insn = *++bytecode;
    goto *jump_table[opcode(insn)];
  };

  jmp: {
    Offset offset = operand_a24(insn);

    bytecode += offset;
    insn = *bytecode;
    goto *jump_table[opcode(insn)];
  };

  halt: {
    return;
  };
}
```

There are a few ways in which this is faster:

1. Each instruction handler directly jumps to the next one using a _computed goto_.
2. There are no bounds checks, not when reading an instruction nor when accessing the stack.

Now, the problem with writing all your code in C is that all your code is in C! I like Rust. It has
a lot of nice features, and most of the compiler _can_ use safe code. Even a lot of the VM implementation
can use safe code. It feels bad to have to give that up, just so that the instruction dispatch method
used can be "optimal".

We can mostly have our cake and eat it too, using tail calls.

```rust
enum Control {
  Stop,
  Error,
}

const JUMP_TABLE: [fn(Ip, Sp, Instruction) -> Control; 256] = [
  nop,
  mov,
  jmp,
  halt,
  // ...
];

macro_rules! dispatch {
  ($ip:expr, $sp:expr) => {{
    let (ip, sp) = ($ip, $sp);

    let insn = ip.read();
    let op = JUMP_TABLE[opcode(insn)];
    return op(ip, sp, insn)
  }};
}

macro_rules! dispatch_next {
  ($ip:ident, $sp:ident) => {{
    let (ip, sp) = ($ip, $sp);

    dispatch!(ip.next(), sp)
  }};
}

fn nop(ip: Ip, sp: Sp, _insn: Instruction) -> Control {
  dispatch_next!(ip, sp)
}

fn mov(ip: Ip, sp: Sp, insn: Instruction) -> Control {
  let src = operand_a8(insn);
  let dst = operand_b8(insn);

  let tmp = sp.read(src);
  sp.write(dst, tmp);

  dispatch_next!(ip, sp)
}

fn jmp(ip: Ip, sp: Sp, insn: Instruction) -> Control {
  let offset = operand_a24(insn);

  dispatch!(ip.add(offset), sp)
}

fn halt(_ip: Ip, _sp: Sp, _insn: Instruction) -> Control {
  Control::Stop
}
```

The above code optimizes to something _very_ close to computed goto in performance.
Every instruction handler tail-calls the next one. The downside here is that each function
is still a full function, prelude and all. It needs to save/restore volatile registers,
and sometimes allocate stack space for additional intermediates.

Luckily, Rust has recently gained two features that can help us a lot:
- `preserve none` calling convention
- `become` for guaranteed tail call optimization

If we change all our handlers to:

```rust
unsafe extern "rust-preserve-none" fn nop(
  vm: &mut VmState,
  ip: Ip,
  insn: Insn,
  sp: Sp,
  lp: Lp,
) -> Control {
  dispatch_next!(vm, ip, sp, lp)
}
```

Now the function no longer has a meaningful prelude! We can use many more registers
for instruction handler arguments, and they'll generally stay pinned to those arguments.

And with `become`:

```rust
macro_rules! dispatch {
  ($vm:expr, $ip:expr, $sp:expr, $lp:expr) => {{
    let ip = $ip;
    let insn = unsafe { ip.get() };
    let op = unsafe { JT.as_ptr().at(insn) };
    unsafe { become op($vm, ip, insn, $sp, $lp) }
  }};
}
```

We can _guarantee_ that tail call optimization happens. If it can't, we get a compilation error.

### VM

When using a nightly `rustc`, the VM can use the aforementioned `rust_preserve_none_cc` and `explicit_tail_calls`
features to optimize instruction dispatch. This must be enabled with `--features tco`. Without it, the VM
falls back to a classic loop+match dispatch.

In the VM, we try to keep the number of lines of code inside `unsafe` blocks as low as possible.

Every instruction handler is still an `unsafe fn`, because the caller must ensure that the `ip` (instruction pointer),
`sp` (stack pointer), and `lp` (literals pointer) are valid pointers. Valid here isn't meant in the Rust `std::ptr`
sense. The invariants go beyond ensuring it is safe to read from or write to those pointers.
The VM must be able to safely execute until it hits a `ret` or `stop` instruction.

We want to avoid:

- panic branches, even if they never run
- calls to drop glue
- bounds checks
- stack spills of VM state
- etc.

A concrete example of something the VM does is it assumes that register operands are
always in bounds. Constructing operands like `Reg` is actually _unsafe_ via the `new_unchecked`
constructor. This adds unsafe surface area to the compiler. The VM then relies on these `Reg`
operands being in bounds for the current call frame. There are other approaches to this problem,
but any of the other ones I've managed to come up with always come with _some_ downside, like a
practically unreachable panic path which just sits there, staring menacingly.

Another thing is that the _instruction pointer_ is just a pointer. We don't carry around its
length, and we don't perform a bounds check when reading from it. This means we assume that the compiler
will:

- Properly terminate all branches with a `ret` or `stop` instruction
- Generate all `jmp` instructions with in-bounds targets

Once again, big assumptions! But we need to make those assumptions in order to reach our performance targets.

### Garbage collection

The language implemented here is garbage collected.

The entire GC and embedding API is written in _fully_ safe Rust. Collection is precise and stop-the-world.

The design is inspired by:
- [safe-gc](https://docs.rs/safe-gc/latest/safe_gc/),
- [SpiderMonkey](https://spidermonkey.dev/),
- [V8](https://v8.dev/)'s `HandleScope`.

The embedding API uses stack-allocated `HandleScope`s to track handles.
A new `HandleScope` may be introduced at any point. Dropping it frees all handles allocated within it.

Rust's borrow checker ensures that `Local<'scope, T>` handles don't outlive their `HandleScope`.

To return a local directly to an outer scope, an "escapable" scope may be used. This allocates a slot
within the parent scope before opening the new scope. The returned value can then be placed inside
the reserved slot, and safely outlive its scope.

It is also possible to allocate "persistent" roots. These are reference-counted handles which exist
outside of any `HandleScope`. Because persistent roots aren't tied to any scope by a lifetime parameter,
they can be returned from any function and stored in an arbitrary location. They are not `Send` as they
aren't considered thread-safe.

To read or mutate an object, you call `as_ref` or `as_mut` and pass in the `Heap` or `Context`:

- `as_ref` takes `&Heap` and returns `&T`
- `as_mut` takes `&mut Heap` and returns `&mut T`

Because triggering a collection requires `&mut Heap`, the borrow checker ensures no `&T` or `&mut T`
can stay alive across a GC cycle.

It also enforces shared xor mutable access, so we don't need any interior mutability, or wrapper reference types.

There is some awkardness in our embedding API that's hard to get rid of. For example, writing a value read from
one array to another array.

Mutably borrowing the destination array mutably borrows the entire heap, so you can't also borrow from the source array
at the same time! For that reason, we do implement certain parts of our object APIs directly on top of `Local`s,
and we manipulate their underlying GC indices directly. Still all in safe code.

Each handle also stores the ID of its parent heap, so mixing handles between different heaps panics cleanly.

Using generational slabs does mean paying for more indirection compared to raw GC pointers. So far that trade-off
has been well worth it: with `-F tco`, Hebi still matches Lua 5.5 across our benchmark suite, including "allocation"
and GC benchmarks.

Because there is zero unsafe code in the GC or embedding API, at worst GC bugs may result in panics.
GC bugs caused by triggering undefined behavior are some of the worst heisenbugs in existence,
and I wouldn't wish them upon anybody. Anything exposed to users _must_ be safe code.
