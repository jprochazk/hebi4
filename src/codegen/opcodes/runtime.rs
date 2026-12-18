mod private {
    pub trait Sealed {}
}

use core::ptr::NonNull;

use super::{Control, JumpTable, Opcode, ValueRaw, VmState};

pub trait OperandPack: private::Sealed + Sized {}

#[derive(Clone, Copy)]
#[repr(transparent)]
pub struct Sp(pub(crate) NonNull<ValueRaw>);

#[derive(Clone, Copy)]
#[repr(transparent)]
pub struct Ip(pub(crate) NonNull<Insn>);

#[derive(Clone, Copy)]
#[repr(transparent)]
pub struct Insn(u32);

impl Insn {
    #[inline(always)]
    pub fn tag(self) -> isize {
        (self.0 & 0xFF) as isize
    }
}

#[derive(Clone, Copy)]
#[repr(transparent)]
pub struct Jt(pub(crate) NonNull<OpaqueHandler>);

#[derive(Clone, Copy)]
#[repr(transparent)]
pub struct Lp(pub(crate) NonNull<ValueRaw>);

#[derive(Clone, Copy)]
#[repr(transparent)]
pub struct Vm(pub(crate) NonNull<VmState>);

const _: () = {
    use std::mem::align_of;
    assert!(align_of::<JumpTable>() == align_of::<[OpaqueHandler; 1]>());
};

#[allow(non_camel_case_types)]
#[derive(Clone, Copy, Hash)]
#[repr(transparent)]
pub struct u24(u32);

impl u24 {
    pub const MAX: u24 = u24(0xFFFFFF);
    pub const MIN: u24 = u24(0);
    pub const ZERO: u24 = u24(0);

    #[inline]
    pub const fn new(v: u32) -> Self {
        if v > Self::MAX.get() {
            panic!("value is out of bounds for u24");
        }

        Self(v)
    }

    #[inline]
    pub const unsafe fn new_unchecked(v: u32) -> Self {
        debug_assert!(v <= Self::MAX.get());
        Self(v)
    }

    #[inline]
    pub const fn get(self) -> u32 {
        self.0
    }

    #[inline]
    pub const fn as_i24(self) -> i24 {
        i24(self)
    }
}

impl PartialEq for u24 {
    #[inline]
    fn eq(&self, other: &Self) -> bool {
        PartialEq::eq(&self.get(), &other.get())
    }
}

impl Eq for u24 {}

impl PartialOrd for u24 {
    #[inline]
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        PartialOrd::partial_cmp(&self.get(), &other.get())
    }
}

impl Ord for u24 {
    #[inline]
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        Ord::cmp(&self.get(), &other.get())
    }
}

impl std::fmt::Debug for u24 {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        <u32 as std::fmt::Debug>::fmt(&self.get(), f)
    }
}

impl std::fmt::Display for u24 {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        <u32 as std::fmt::Display>::fmt(&self.get(), f)
    }
}

impl TryFrom<usize> for u24 {
    type Error = ();

    #[inline]
    fn try_from(value: usize) -> Result<Self, Self::Error> {
        if value > u24::MAX.zx() {
            return Err(());
        }

        Ok(u24(value as u32))
    }
}

#[allow(non_camel_case_types)]
#[derive(Clone, Copy, Hash)]
#[repr(transparent)]
pub struct i24(u24);

impl i24 {
    pub const MAX: i24 = i24(u24(16_777_215));
    pub const MIN: i24 = i24(u24::ZERO);
    pub const ZERO: i24 = i24(u24(8_388_608));

    const OFFSET: u32 = 8_388_608; // 2^23, which is i24::MAX + 1

    #[inline]
    pub const fn new(v: i32) -> Self {
        if v > Self::MAX.get() || v < Self::MIN.get() {
            panic!("value is out of bounds for i24");
        }

        Self(u24((v as u32).wrapping_add(Self::OFFSET)))
    }

    #[inline]
    pub const unsafe fn new_unchecked(v: i32) -> Self {
        Self(u24::new_unchecked((v as u32).wrapping_add(Self::OFFSET)))
    }

    #[inline]
    pub const fn get(self) -> i32 {
        self.0.get().wrapping_sub(Self::OFFSET) as i32
    }

    #[inline]
    pub const fn as_u24(self) -> u24 {
        self.0
    }
}

impl PartialEq for i24 {
    #[inline]
    fn eq(&self, other: &Self) -> bool {
        self.0.eq(&other.0)
    }
}

impl Eq for i24 {}

impl PartialOrd for i24 {
    #[inline]
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        self.0.partial_cmp(&other.0)
    }
}

impl Ord for i24 {
    #[inline]
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        self.0.cmp(&other.0)
    }
}

impl std::fmt::Debug for i24 {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        <i32 as std::fmt::Debug>::fmt(&self.get(), f)
    }
}

impl std::fmt::Display for i24 {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        <i32 as std::fmt::Display>::fmt(&self.get(), f)
    }
}

impl TryFrom<isize> for i24 {
    type Error = ();

    #[inline]
    fn try_from(value: isize) -> Result<Self, Self::Error> {
        if value > i24::MAX.get() as isize || value < i24::MIN.get() as isize {
            return Err(());
        }

        Ok(i24(u24((value as i32 as u32).wrapping_add(Self::OFFSET))))
    }
}

impl From<u24> for i24 {
    #[inline(always)]
    fn from(value: u24) -> Self {
        value.as_i24()
    }
}

impl From<i24> for u24 {
    #[inline(always)]
    fn from(value: i24) -> Self {
        value.as_u24()
    }
}

macro_rules! jump_table {
    {
        $($op:ident),* $(,)?
    } => {
        JumpTable {
            $($op: {
                type __Operands = $crate::codegen::opcodes::__operands::$op;
                const __OP: unsafe fn(Vm, Ip, __Operands, Sp) -> Control = $op;

                {
                    unsafe fn $op(vm: Vm, ip: Ip, args: Insn, sp: Sp) -> Control {
                        let args: __Operands = core::mem::transmute(args);
                        __OP(vm, ip, args, sp)
                    }

                    $op
                }
            }),*
        }
    };
}

/*
NOTE: Order of handler parameters matters:
We want `Insn` in a register with high-8-bits-of-low-16-bits monikers.

  abc: c:8  b:8  a:8  op:8
  aB:       B:16 a:8  op:8
  A:             A:16 op:8

x86-64 SysV: 6 registers, and their monikers:

    64   32   16   8-hi  8-lo
  0 RDI  EDI  DI   N/A   DIL
  1 RSI  ESI  SI   N/A   SIL
  2 RDX  EDX  DX   DH    DL
  3 RCX  ECX  CX   CH    CL
  4 R8   R8D  R8W  N/A   R8B
  5 R9   R9D  R9W  N/A   R9B

Windows x64: uses only 2-5 but `rcx` and `rdx` are flipped!
Well, too bad, Windows gets worse performance.

So the only suitable ones are `RDX` and `RCX`, because:
- The full instruction is in `EDX`/`ECX`,
- `op` is `movzx <dst>,DL/CL`
- `a` is `movzx <dst>,DH/CH`
- `b` is `movzx <dst>,DX/CX` + `shrn <dst>,8`
- `c` is `movzx <dst>,EDX/ECX` + `shrn <dst>,24`
- `B` is `movzx <dst>,EDX/ECX` + `shrn <dst>,16`
- `A` is `movxz <dst>,EDX/ECX` + `shrn <dst>,8`

If we used any other registers, `a` couldn't be decoded with just a `mov`.

  TODO: do the same for AArch64
  though i'm pretty sure things are less fucked up over there
*/

pub(crate) type Handler<Operands> = unsafe fn(Vm, Ip, Operands, Sp) -> Control;

pub(crate) type OpaqueHandler = unsafe fn(Vm, Ip, Insn, Sp) -> Control;

macro_rules! declare_operand_type {
    ($name:ident, $ty:ident, $fmt:literal) => {
        #[derive(Debug, Clone, Copy)]
        #[repr(transparent)]
        #[must_use = "unused operand"]
        pub struct $name(pub(super) $ty);

        impl $name {
            #[inline(always)]
            pub fn get(self) -> $ty {
                self.0
            }

            #[inline(always)]
            pub const unsafe fn new_unchecked(v: $ty) -> Self {
                Self(v)
            }

            #[inline(always)]
            pub fn zx(self) -> usize {
                self.0.zx()
            }

            #[inline(always)]
            pub fn sz(self) -> isize {
                self.0.sz()
            }
        }

        impl std::fmt::Display for $name {
            fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
                write!(f, $fmt, self.0)
            }
        }
    };
}

trait ExtendEx: Sized {
    fn zx(self) -> usize;
    fn sz(self) -> isize;
}

macro_rules! extend_primitive {
    ($ty:ty) => {
        impl ExtendEx for $ty {
            #[inline(always)]
            fn zx(self) -> usize {
                self as usize
            }

            #[inline(always)]
            fn sz(self) -> isize {
                self as isize
            }
        }
    };
}

extend_primitive!(u8);
extend_primitive!(u16);
extend_primitive!(i16);

impl ExtendEx for u24 {
    #[inline(always)]
    fn zx(self) -> usize {
        self.get() as usize
    }

    #[inline(always)]
    fn sz(self) -> isize {
        self.get() as isize
    }
}

impl ExtendEx for i24 {
    #[inline(always)]
    fn zx(self) -> usize {
        self.get() as usize
    }

    #[inline(always)]
    fn sz(self) -> isize {
        self.get() as isize
    }
}

macro_rules! declare_operand_types {
    (
        $(
            $name:ident($ty:ident) = $fmt:literal
        ),* $(,)?
    ) => {
        $(
            declare_operand_type!($name, $ty, $fmt);
        )*
    };
}

declare_operand_types! {
    Reg(u8) = "r{}",

    Mvar(u8) = "m{}",
    Uv(u8) = "u{}",

    Lit(u16) = "l{}",
    Lit8(u8) = "l{}",

    FnId(u16) = "fn{}",
    HostId(u16) = "h{}",

    Imm8(u8) = "{}",
    Imm16(u16) = "{}",
    Imm16s(i16) = "{}",
    Imm24(u24) = "{}",
    Imm24s(i24) = "{}",
}

impl TryFrom<Imm24s> for Imm16s {
    type Error = std::num::TryFromIntError;

    #[inline]
    fn try_from(value: Imm24s) -> Result<Self, Self::Error> {
        i16::try_from(value.0.get()).map(Self)
    }
}

impl TryFrom<i64> for Imm16s {
    type Error = std::num::TryFromIntError;

    #[inline]
    fn try_from(value: i64) -> Result<Self, Self::Error> {
        i16::try_from(value).map(Self)
    }
}

impl TryFrom<isize> for Imm24s {
    type Error = ();

    #[inline]
    fn try_from(value: isize) -> Result<Self, Self::Error> {
        i24::try_from(value).map(Self)
    }
}

#[allow(non_snake_case)]
#[inline(always)]
pub(super) const fn op_abc(op: Opcode, a: u8, b: u8, c: u8) -> Insn {
    let mut v = 0u32;
    v |= op as u32;
    v |= (a as u32) << 8;
    v |= (b as u32) << 16;
    v |= (c as u32) << 24;
    Insn(v)
}

#[allow(non_snake_case)]
#[inline(always)]
pub(super) const fn op_aB(op: Opcode, a: u8, B: u16) -> Insn {
    let mut v = 0u32;
    v |= op as u32;
    v |= (a as u32) << 8;
    v |= (B as u32) << 16;
    Insn(v)
}

#[allow(non_snake_case)]
#[inline(always)]
pub(super) const fn op_aS(op: Opcode, a: u8, B: i16) -> Insn {
    let mut v = 0u32;
    v |= op as u32;
    v |= (a as u32) << 8;
    v |= (B as u16 as u32) << 16;
    Insn(v)
}

#[allow(non_snake_case)]
#[inline(always)]
pub(super) const fn op_A(op: Opcode, A: u24) -> Insn {
    let mut v = 0u32;
    v |= op as u32;
    v |= (A.0) << 8;
    Insn(v)
}

#[allow(non_snake_case)]
#[inline(always)]
pub(super) const fn op_S(op: Opcode, A: i24) -> Insn {
    let mut v = 0u32;
    v |= op as u32;
    v |= (A.0.0) << 8;
    Insn(v)
}

impl Opcode {
    #[inline(always)]
    fn zx(self) -> usize {
        self as usize
    }
}

#[allow(non_snake_case)]
impl Insn {
    #[inline(always)]
    pub fn op(self) -> Opcode {
        Opcode::from_u8((self.0 & 0xFF) as u8)
    }

    #[inline(always)]
    pub(super) fn a(self) -> u8 {
        ((self.0 >> 8) & 0xFF) as u8
    }

    #[inline(always)]
    pub(super) fn b(self) -> u8 {
        ((self.0 >> 16) & 0xFF) as u8
    }

    #[inline(always)]
    pub(super) fn c(self) -> u8 {
        (self.0 >> 24) as u8
    }

    #[inline(always)]
    pub(super) fn B(self) -> u16 {
        (self.0 >> 16) as u16
    }

    #[inline(always)]
    pub(super) fn A(self) -> u24 {
        u24(self.0 >> 8)
    }
}
