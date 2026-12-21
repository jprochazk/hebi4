# Language reference

Describes implemented behavior. [Known deviations](#known-deviations) lists behavior that looks unintentional.

## Lexical

| item | rule |
|------|------|
| encoding | UTF-8 |
| whitespace | space, `\n`, `\r`, `\f`; not significant |
| tab | syntax error outside of strings and comments |
| comment | `// ...` to end of line; no block comments |
| shebang | `#! ...` to end of line; ignored |
| separators | none between statements; `;` is a syntax error |
| identifier | `[a-zA-Z_][a-zA-Z_0-9]*` |
| int | `0`, `[1-9][0-9]*(_?[0-9])*`; max `9223372036854775807` |
| float | `1.5`, `1e5`, `1.5E-3`; no `_`, no `.5`, no `5.` |
| string | `"..."`; may span lines; no single quotes, no interpolation |

Keywords:

```
let fn do loop while for in return break continue if else import from as
and or not true false nil
```

Escapes:

| escape | value | escape | value |
|--------|-------|--------|-------|
| `\a` | `07` | `\t` | tab |
| `\b` | `08` | `\e` `\E` | `1B` |
| `\v` | `0B` | `\\` `\"` `\'` | literal character |
| `\f` | `0C` | `\xHH` | code point `00`-`FF`, 2 hex digits |
| `\n` | newline | `\u{H...}` | Unicode code point |
| `\r` | carriage return | other | syntax error |

## Grammar

`X,*` = comma-separated, trailing comma allowed.

```
program    = stmt*
block      = "{" stmt* "}"

stmt       = "let" IDENT "=" expr
           | "fn" IDENT "(" IDENT,* ")" block
           | "loop" block
           | "while" expr block
           | "for" IDENT "in" expr ((".." | "..=") expr)? block
           | "import" IDENT ("from" (STRING | IDENT))?
           | "import" "{" (IDENT ("as" IDENT)?),* "}" "from" (STRING | IDENT)
           | target ("=" | "+=" | "-=" | "*=" | "/=" | "%=") expr
           | expr

target     = IDENT | postfix "." IDENT | postfix "[" expr "]"

expr       = "return" expr?
           | "break"
           | "continue"
           | "if" expr block ("else" "if" expr block)* ("else" block)?
           | "do" block
           | "fn" IDENT? "(" IDENT,* ")" block
           | infix

infix      = prefix (INFIX_OP prefix)*
prefix     = ("-" | "not") prefix | postfix
postfix    = primary ("(" expr,* ")" | "[" expr "]" | "." IDENT)*
primary    = "nil" | "true" | "false" | INT | FLOAT | STRING | IDENT
           | "[" expr,* "]"
           | "{" (IDENT | (IDENT | STRING) ":" expr),* "}"
           | "(" expr ")"
```

| construct | rule |
|-----------|------|
| `return` `break` `continue` `if` `do` `fn` as operand | requires parentheses: `1 + (if a { 1 } else { 2 })` |
| `if` as a value | `else` required; optional at statement start, including block tail |
| anonymous `fn` at statement start | requires parentheses: `(fn() { 1 })` |
| `return fn ...` | syntax error; use `return (fn ...)` |
| `break`, `continue` | only inside a loop of the same function |
| assignment | statement only |
| `for v in {` | syntax error |
| `(` or `[` after a newline | continues the previous expression: call or index; also after `let a = 0` |
| `-` after a newline | continues the previous expression: subtraction |
| `return` before a newline | takes the next expression as its value |

## Operators

Highest precedence first. All infix operators are left-associative.

| operators | notes |
|-----------|-------|
| `f()` `a[i]` `a.b` | |
| `-a` `not a` | `not a == b` is `(not a) == b` |
| `*` `/` `%` | |
| `+` `-` | |
| `<` `<=` `>` `>=` | no chaining: `a < b < c` is a type error |
| `==` `!=` | |
| `and` | |
| `or` | |

### Arithmetic

| operands | result |
|----------|--------|
| Int, Int | Int; wraps on overflow |
| any Float | Float (IEEE 754) |
| other, including Str + Str | error `type mismatch` |

| case | result |
|------|--------|
| Int `/` | truncates toward zero: `-7 / 2` = `-3` |
| `%` | sign of the left operand: `-7 % 3` = `-1` |
| Int `/ 0`, Int `% 0` | error `division by zero` |
| Float `/ 0` | `inf`, `-inf` or `NaN` |

### Comparison

| operands | `==` `!=` | `<` `<=` `>` `>=` |
|----------|-----------|-------------------|
| Int, Float (mixed) | numeric, as Float if mixed | numeric |
| Str, Str | by content | lexicographic, by bytes |
| Bool, Bool | by value | `false < true` |
| Nil, Nil | equal | equal |
| List, Table, functions | always `false`, for both operators, even for the same object | error `type mismatch` |
| other mixed types | `false`, for both operators | error `type mismatch` |

### Logic

| expression | result |
|------------|--------|
| falsy values | `nil`, `false`, `0`, `0.0` |
| truthy values | all others, including `""`, `[]`, `{}`, `NaN` |
| `a and b` | `a` if `a` is falsy, else `b`; short-circuits |
| `a or b` | `a` if `a` is truthy, else `b`; short-circuits |
| `not a` | Bool |

### Constant folding

Arithmetic, comparison and prefix operators on literals are evaluated at compile time. Errors become compile errors: `1 / 0`, `1 + "a"`, `1 == "a"`, `nil == 1`.

## Types

| `type_name` | literal | semantics |
|-------------|---------|-----------|
| `Nil` | `nil` | value |
| `Bool` | `true` `false` | value |
| `Int` | `1` | value, signed 64-bit |
| `Float` | `1.0` | value, 64-bit |
| `Str` | `"a"` | immutable, UTF-8 |
| `List` | `[1, 2]` | reference, mutable |
| `Table` | `{a: 1}` | reference, mutable, insertion-ordered, Str keys |
| `Function` | module-level `fn` | reference |
| `Closure` | any other `fn` | reference |
| `HostFunction` | core and imported functions | reference |
| `NativeModuleProto` | `import m` | reference |
| `ExternAny` | host objects | reference, opaque |

### Lists

| operation | behavior |
|-----------|----------|
| `l[i]` | `i` must be Int, `0 <= i < len`; no negative index |
| `l[i] = v` | existing index only; use `append` to grow |
| remove, slice, concat | not available |

### Tables

| operation | behavior |
|-----------|----------|
| `{a: 1, "b c": 2, x}` | `x` is `x: x`; last duplicate key wins; keywords must be quoted |
| `t.a`, `t["a"]` | error `missing key` if absent |
| `t.a = v`, `t["a"] = v` | inserts or replaces |
| `t.f(x)` | plain call; no implicit `self` |
| length, iteration, key test, removal | not available |

### Strings

| operation | behavior |
|-----------|----------|
| `s[i]`, `s + s`, `for c in s` | errors; use `byte_at`, `substr`, `format`, `bytes` |

## Variables and scope

| rule | module level | block or function |
|------|--------------|-------------------|
| `let` | module variable, visible in all functions | block-scoped, visible after declaration |
| redeclare in same scope | error | allowed |
| `fn` declaration | hoisted, mutual recursion works | not hoisted, self-recursion works |
| assign to `fn` name | error | error |
| assign to import | allowed | error |
| read before `let` runs | `nil` | error `could not resolve name` |

- Resolution order: locals, captures, enclosing functions, module, core library.
- Unresolved names are compile errors.
- Core library names can be shadowed, not assigned.
- Parameters are mutable. `for` variables are immutable.
- `a.b += v` and `a[i] += v` evaluate `a` and `i` once.

### Closures

| rule | behavior |
|------|----------|
| local variables | captured by value when the closure is created |
| assignment to a capture | changes only this closure's copy; persists between calls |
| module variables | shared, not captured |
| shared mutable state | capture a List or Table |

```rust
fn counter() {
  let n = 0
  return (fn() { n += 1 n })
}
```

## Blocks and functions

| rule | behavior |
|------|----------|
| value of a block, function or module | its last statement if it is an expression, else `nil` |
| assignment as last statement | `nil` |
| `if` without a taken branch | `nil` |
| `return` | `nil` if no value; at module level ends the module |
| arity | exact; no defaults, no variadics |
| wrong arity | compile error for module-level `fn` and core functions called by name, else runtime error |
| recursion | no depth limit, no tail calls |
| named function expression | name is debug-only, not in scope |

## Loops

| form | behavior |
|------|----------|
| `loop { }` | until `break` |
| `while c { }` | while `c` is truthy |
| `for i in a..b { }` | `a <= i < b`, step 1 |
| `for i in a..=b { }` | `a <= i <= b`, step 1 |
| `for v in x { }` | iterates List `x`, or calls 0-parameter function `x` until it returns `nil` |

- Loops are statements and have no value. `break` takes no value.
- Range bounds are evaluated once. Float bounds are allowed. `a > b` runs zero times.
- Ranges are only valid in `for`.
- Iteration stops at the first `nil` item, including inside a List.
- Changing the length of a List during iteration is an error. Replacing items is allowed.

## Modules

| form | binds |
|------|-------|
| `import m` | `m` to module `"m"` |
| `import x from m`, `import x from "m"` | `x` to module `"m"` |
| `import {a, b as c} from m` | `a`, `c` to functions of `"m"` |

- Only native modules registered by the host can be imported.
- An import runs when its statement is reached.
- A missing module or item is a runtime error.

## Errors

- A runtime error stops the module unless caught by `try`.
- There are no error values. `try` returns a Str: `error (START..END): MESSAGE`, with byte offsets.

| message | cause |
|---------|-------|
| `division by zero` | Int `/` or `%` by `0` |
| `type mismatch` | arithmetic, ordering or negation on wrong types |
| `not a list` | constant Int index on a non-List |
| `not a table` | field or constant Str index on a non-Table |
| `this value cannot be indexed` | dynamic index on a non-container |
| `value is not a valid array index` | non-Int index on a List |
| `value is not a valid table key` | non-Str key on a Table |
| `index out of bounds` | List or string index |
| `missing key` | absent Table key |
| `this value cannot be called` | call on a non-function |
| `invalid number of arguments` | wrong arity |
| `value is not an iterator or iterable` | `for` over an unsupported value |
| `module with this name does not exist` | `import` |
| `module has no such item` | `import` |
| `mismatched type, expected X got Y` | wrong argument type to a host function |

## Limits

| item | max |
|------|-----|
| parameters, arguments | 100 |
| registers per function (locals and temporaries) | 255 |
| captures per function | 255 |
| variables per module | 255 |
| functions per module | 65535 |
| literals per function | 65536 |

## Core library

Always in scope. `Int` and `Float` parameters accept both types; a Float passed as `Int` is truncated. Other parameter types are strict.

String positions are byte offsets. Where noted, `at` may be negative to count from the end.

### Output and formatting

| function | returns | behavior |
|----------|---------|----------|
| `print(v)` | Nil | writes `to_str(v)` and a newline to stdout |
| `printf(template: Str, args: Table)` | Nil | writes `format(template, args)` and a newline |
| `format(template: Str, args: Table)` | Str | replaces `{name}` with `to_str(args.name)` |

- Placeholder names: `[a-zA-Z_]*`, no digits. No escape for `{`. A lone `}` is literal.
- Errors: `unclosed argument name`, `argument names must be valid identifier`, `missing argument NAME`.

### Conversion

| function | returns | behavior |
|----------|---------|----------|
| `to_str(v)` | Str | see below |
| `to_int(v)` | Int | Int or Float; truncates toward zero, saturates, `NaN` is `0` |
| `to_float(v)` | Float | Int or Float |
| `parse_int(s: Str)` | Int | decimal, optional sign; no spaces, no `_` |
| `parse_float(s: Str)` | Float | also accepts exponents, `inf`, `NaN` |
| `to_digit(byte: Int, radix: Int)` | Int | ASCII digit value; case-insensitive; radix 2-36 |
| `type_name(v)` | Str | see [Types](#types) |

| value | `to_str` |
|-------|----------|
| `nil`, `true`, `1`, `1.0`, `"a"` | `nil`, `true`, `1`, `1.0`, `a` |
| `[1, 2.0, nil, "a"]` | `[Int(1), Float(2.0), Nil, "a"]` |
| `{a: true}` | `{"a": Bool(true)}` |

### Lists

| function | returns | behavior |
|----------|---------|----------|
| `append(list: List, v)` | List | mutates and returns `list` |
| `list_len(list: List)` | Int | |
| `list_iter(list: List)` | HostFunction | each call returns the next item, then `nil` |
| `map(list: List, f)` | List | new List of `f(item)`; error if `f` changes the length of `list` |

### Strings

| function | returns | behavior |
|----------|---------|----------|
| `str_len(s: Str)` | Int | length in bytes |
| `byte_at(s: Str, at: Int)` | Int | negative `at` allowed |
| `bytes(s: Str)` | List | bytes as Int |
| `substr(s: Str, at: Int, len: Int)` | Str | negative `at` allowed; `len >= 0`, clamped to the end |
| `split_at(s: Str, at: Int)` | List | `[head, tail]`; negative `at` allowed |
| `split(s: Str, by: Str)` | List | keeps empty parts; `by == ""` gives `[s]` |
| `lines(s: Str)` | List | splits on `\n` and `\r\n`; no trailing empty line |
| `trim(s: Str)` | Str | removes Unicode whitespace on both ends |
| `starts_with(s: Str, with: Str)` | Bool | |
| `strip_prefix(s: Str, with: Str)` | Str | returns `s` if not found; see [deviations](#known-deviations) |

### Math

| function | returns | behavior |
|----------|---------|----------|
| `powi(v: Int, exp: Int)` | Int | `exp >= 0`; see [deviations](#known-deviations) |
| `powf(v: Float, exp: Float)` | Float | |

### Errors

| function | returns | behavior |
|----------|---------|----------|
| `panic()` | never | error `explicit panic` |
| `assert(cond: Bool)` | Nil | error if `false`; no truthiness |
| `assert_eq(a, b)` | Nil | Nil, Bool, Int, Float, Str; errors on other or mixed types; Int and Float mix |
| `try(f)` | any | result of `f()`, or a Str if it fails |

## Known deviations

| code | behavior |
|------|----------|
| `let r = x != nil` | `false` if `x` is not Nil; same for all mixed types |
| `if x != nil { }` | `true` if `x` is not Nil: a literal operand in an `if` or `while` condition compares correctly |
| `if a == b or c { }` | runs the body if `a` and `b` have different types, or are Lists, Tables or functions; neither operand a literal |
| `if not (a == b) { }` | does not run the body in the same cases |
| `if n < x or c { }` | runs the body if `n` is `NaN` |
| `if f == 2 { }` | truncates Float `f`: true for `2.5` |
| `if v == true { }`, `if v == false { }` | tests truthiness: `1 == true`, `nil == false` |
| `-1.0 < 1.0` | constant folding compares Float bits: `false`; also `0.0 == -0.0` |
| `import {a as b} from m` | at module level, binds `a` instead of `b` |
| `import m`, then `m.f` | error `not a table`; module objects have no accessible items |
| `strip_prefix("abc", "b")` | `"c"`: removes everything up to the first match anywhere |
| `powi` with overflow or `exp < 0` | wrong result in release builds, host panic in debug builds |
| `substr` inside a multi-byte character | host panic |
| `to_str` on a cyclic List or Table | host stack overflow |
| source starts with `"\q"` (invalid escape) | host panic while rendering the error |
| captured `for` variable or local `fn` | assignable inside the closure |
