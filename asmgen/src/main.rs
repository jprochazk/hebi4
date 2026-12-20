#![allow(dead_code)]

use std::{collections::HashMap, path::Path};

use proc_macro2::{Ident, Literal, Span, TokenStream};
use quote::{format_ident, quote};

fn main() {
    let args: Vec<String> = std::env::args().skip(1).take(2).collect();
    let [infile, outfile] = &args[..] else {
        panic!("invalid args: {args:?}\nexpected: infile outfile");
    };
    let infile = Path::new(&infile);
    let infile = std::fs::read_to_string(infile).expect("infile should exist");
    let infile = strip_single_line_comments(&infile);

    let instructions = parse(&infile);

    let out = emit(instructions);

    if outfile == "-" {
        use std::io::Write as _;
        std::io::stdout().write_all(out.as_bytes()).unwrap();
    } else {
        let outfile = Path::new(&outfile);
        std::fs::create_dir_all(outfile.parent().unwrap_or(outfile))
            .expect("failed to create parent directories");
        std::fs::write(&outfile, out).expect("failed to write file");
        cmd(format!("rustfmt {}", outfile.display()));
    }
}

fn cmd(cmd: impl AsRef<str>) {
    let cmd = cmd.as_ref();
    let mut parts = cmd.split_ascii_whitespace();
    let Some(cmd) = parts.next() else {
        return;
    };
    let args = parts;

    let mut p = std::process::Command::new(cmd)
        .args(args)
        .stdout(std::io::stdout())
        .stderr(std::io::stderr())
        .spawn()
        .unwrap();
    let status = p.wait().unwrap();
    if !status.success() {
        eprintln!("command exited with non-zero exit code");
        std::process::exit(1);
    }
}

#[derive(Debug, Default)]
struct Instructions<'a> {
    /// Used to panic if an opcode with the same name already exists
    by_name: HashMap<&'a str, usize>,
    /// Used to panic if an opcode with the same opcode value already
    /// exists. Only set after `auto` opcode is resolved.
    by_opcode: HashMap<u8, usize>,
    /// List of opcodes in the order they appear in input file.
    flat: Vec<Instruction<'a>>,
}

impl<'a> Instructions<'a> {
    fn add(&mut self, instruction: Instruction<'a>) {
        if self.by_name.contains_key(&instruction.name) {
            panic!("duplicate instruction name {:?}", instruction.name);
        }

        if let Some(existing) = self.by_opcode.get(&instruction.opcode) {
            let existing = &self.flat[*existing];
            panic!(
                "duplicate opcode {:?} used in {} and {}",
                instruction.opcode, instruction.name, existing.name,
            );
        }

        let i = self.flat.len();
        self.by_name.insert(instruction.name, i);
        self.by_opcode.insert(instruction.opcode, i);
        self.flat.push(instruction);
    }
}

#[derive(Debug, Clone)]
struct Instruction<'a> {
    /// Short name of the opcode.
    name: &'a str,

    /// Block comment placed before the opcode
    docs: String,

    /// Opcode value
    ///
    /// Can either be specified explicitly in hexadecimal (`0xAF`),
    /// or as `auto` in which case it is incremented by 1 from
    /// opcode placed before it.
    opcode: u8,

    operands: Operands<'a>,
}

impl Instruction<'_> {
    fn type_name(&self) -> impl std::fmt::Display + '_ {
        struct VariantName<'a>(&'a str);
        impl std::fmt::Display for VariantName<'_> {
            fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
                use std::fmt::Write as _;
                let first_char = self.0.chars().nth(0).unwrap().to_ascii_uppercase();
                let first_char_byte_len = first_char.len_utf8();
                f.write_char(first_char)?;
                f.write_str(&self.0[first_char_byte_len..])
            }
        }

        VariantName(self.name)
    }
}

// An operand may use at most 24 bits, here are different valid
// configurations of operand sets:
#[derive(Debug, Clone, Copy)]
enum Operands<'a> {
    None,
    A8 {
        a: Operand<'a>,
    },
    A24 {
        a: Operand<'a>,
    },
    A8B8 {
        a: Operand<'a>,
        b: Operand<'a>,
    },
    A8B16 {
        a: Operand<'a>,
        b: Operand<'a>,
    },
    A8B8C8 {
        a: Operand<'a>,
        b: Operand<'a>,
        c: Operand<'a>,
    },
}

#[allow(non_camel_case_types)]
#[derive(Debug, Clone, Copy)]
enum InsnMode {
    abc,
    aB,
    aS,
    A,
    S,
}

impl InsnMode {
    fn len(self) -> usize {
        match self {
            InsnMode::abc => 3,
            InsnMode::aB | InsnMode::aS => 2,
            InsnMode::A | InsnMode::S => 1,
        }
    }
}

impl std::fmt::Display for InsnMode {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        std::fmt::Debug::fmt(self, f)
    }
}

impl Instruction<'_> {
    fn mode(&self) -> InsnMode {
        match self.operands {
            Operands::None => InsnMode::abc,
            Operands::A8 { .. } => InsnMode::abc,
            Operands::A24 { a } => {
                if a.ty.is_signed() {
                    InsnMode::S
                } else {
                    InsnMode::A
                }
            }
            Operands::A8B8 { .. } => InsnMode::abc,
            Operands::A8B16 { b, .. } => {
                if b.ty.is_signed() {
                    InsnMode::aS
                } else {
                    InsnMode::aB
                }
            }
            Operands::A8B8C8 { .. } => InsnMode::abc,
        }
    }
}

impl Operands<'_> {
    fn fields(&self, r#pub: bool) -> String {
        let vis = if r#pub { "pub " } else { "" };
        match self {
            Operands::None => format!("_a: u8, _b: u8, _c: u8"),
            Operands::A8 { a } => format!("{vis}{}: {}, _b: u8, _c: u8", a.name, a.ty),
            Operands::A24 { a } => format!("{vis}{}: {}", a.name, a.ty),
            Operands::A8B8 { a, b } => {
                format!(
                    "{vis}{}: {}, {vis}{}: {}, _c: u8",
                    a.name, a.ty, b.name, b.ty
                )
            }
            Operands::A8B16 { a, b } => {
                format!("{vis}{}: {}, {vis}{}: {}", a.name, a.ty, b.name, b.ty)
            }
            Operands::A8B8C8 { a, b, c } => format!(
                "{vis}{}: {}, {vis}{}: {}, {vis}{}: {}",
                a.name, a.ty, b.name, b.ty, c.name, c.ty
            ),
        }
    }

    fn count(&self) -> usize {
        match self {
            Operands::None => 0,
            Operands::A8 { a: _ } => 1,
            Operands::A24 { a: _ } => 1,
            Operands::A8B8 { a: _, b: _ } => 2,
            Operands::A8B16 { a: _, b: _ } => 2,
            Operands::A8B8C8 { a: _, b: _, c: _ } => 3,
        }
    }

    fn iter(&self) -> OperandsIter<'_> {
        OperandsIter {
            operands: self,
            index: 0,
        }
    }
}

#[derive(Clone)]
struct OperandsIter<'a> {
    operands: &'a Operands<'a>,
    index: usize,
}

impl<'a> Iterator for OperandsIter<'a> {
    type Item = (OperandMode, Operand<'a>);

    fn next(&mut self) -> Option<Self::Item> {
        use OperandMode as M;
        let result = match self.operands {
            Operands::None => None,
            Operands::A8 { a } => match self.index {
                0 => Some((M::a, *a)),
                _ => None,
            },
            Operands::A24 { a } => match self.index {
                0 => Some((M::A, *a)),
                _ => None,
            },
            Operands::A8B8 { a, b } => match self.index {
                0 => Some((M::a, *a)),
                1 => Some((M::b, *b)),
                _ => None,
            },
            Operands::A8B16 { a, b } => match self.index {
                0 => Some((M::a, *a)),
                1 => Some((M::B, *b)),
                _ => None,
            },
            Operands::A8B8C8 { a, b, c } => match self.index {
                0 => Some((M::a, *a)),
                1 => Some((M::b, *b)),
                2 => Some((M::c, *c)),
                _ => None,
            },
        };
        self.index += 1;
        result
    }
}

#[allow(non_camel_case_types)]
#[derive(Debug, Clone, Copy)]
enum OperandMode {
    a,
    b,
    c,
    B,
    A,
}

impl std::fmt::Display for OperandMode {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        std::fmt::Debug::fmt(self, f)
    }
}

#[derive(Debug, Clone, Copy)]
struct Operand<'a> {
    /// Operand name
    name: &'a str,

    /// Operand type
    ty: OperandType,
}

#[derive(Debug, Clone, Copy)]
enum OperandType {
    /// 8-bit register
    Reg,

    /// 8-bit module variable ID
    Mvar,

    /// 8-bit upvalue ID
    Uv,

    /// 16-bit literal ID
    Lit,

    /// 8-bit literal ID
    Lit8,

    /// 16-bit function ID
    FnId,

    /// 16-bit host function ID
    HostId,

    /// 8-bit value
    Imm8,

    /// 16-bit value
    Imm16,

    /// 16-bit value, signed
    Imm16s,

    /// 24-bit value
    Imm24,

    /// 24-bit value, signed
    Imm24s,
}

impl OperandType {
    fn bits(&self) -> u8 {
        match self {
            OperandType::Reg => 8,
            OperandType::Mvar => 8,
            OperandType::Uv => 8,
            OperandType::Lit => 16,
            OperandType::Lit8 => 8,
            OperandType::FnId => 16,
            OperandType::HostId => 16,
            OperandType::Imm8 => 8,
            OperandType::Imm16 => 16,
            OperandType::Imm16s => 16,
            OperandType::Imm24 => 24,
            OperandType::Imm24s => 24,
        }
    }

    fn str(&self) -> &'static str {
        match self {
            OperandType::Reg => "Reg",
            OperandType::Mvar => "Mvar",
            OperandType::Uv => "Uv",
            OperandType::Lit => "Lit",
            OperandType::Lit8 => "Lit8",
            OperandType::FnId => "FnId",
            OperandType::HostId => "HostId",
            OperandType::Imm8 => "Imm8",
            OperandType::Imm16 => "Imm16",
            OperandType::Imm16s => "Imm16s",
            OperandType::Imm24 => "Imm24",
            OperandType::Imm24s => "Imm24s",
        }
    }

    fn base(&self) -> &'static str {
        match self {
            OperandType::Reg => "u8",
            OperandType::Mvar => "u8",
            OperandType::Uv => "u8",
            OperandType::Lit => "u16",
            OperandType::Lit8 => "u8",
            OperandType::FnId => "u16",
            OperandType::HostId => "u16",
            OperandType::Imm8 => "u8",
            OperandType::Imm16 => "u16",
            OperandType::Imm16s => "i16",
            OperandType::Imm24 => "u24",
            OperandType::Imm24s => "i24",
        }
    }

    fn is_signed(&self) -> bool {
        match self {
            OperandType::Reg
            | OperandType::Mvar
            | OperandType::Uv
            | OperandType::Lit
            | OperandType::Lit8
            | OperandType::FnId
            | OperandType::HostId
            | OperandType::Imm8
            | OperandType::Imm16
            | OperandType::Imm24 => false,
            OperandType::Imm16s | OperandType::Imm24s => true,
        }
    }
}

impl std::fmt::Display for OperandType {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(self.str())
    }
}

fn strip_single_line_comments(s: &str) -> String {
    s.lines()
        .map(|line| line.trim())
        .filter(|line| !line.starts_with("#") && !line.is_empty())
        .collect::<Vec<_>>()
        .join("\n")
}

// parse opcode descriptions
fn parse(s: &'_ str) -> Instructions<'_> {
    let mut instructions = Instructions::default();

    let mut opcode = 0;
    for description in s.split(';') {
        let mut description = description.trim();
        if description.is_empty() {
            continue;
        }

        // 1. find `/*` and `*/`, convert contents into docs

        let mut docs = String::new();

        if let Some(docs_start) = description.find("/*")
            && let Some(docs_end) = description[docs_start + 2..].find("*/")
        {
            // map index into original string
            let docs_end = docs_start + 2 + docs_end;
            let docs_content = &description[docs_start + 2..docs_end];

            // doc comment is possibly multi-line
            for line in docs_content.lines() {
                let line = line.trim().strip_prefix("*").unwrap_or(line).trim();
                if !line.is_empty() {
                    docs.push_str(line);
                }
                docs.push('\n');
            }

            description = &description[docs_end + 2..];
        }

        // 2. remainder is an instruction

        let instruction = parse_instruction(description, opcode, docs);
        instructions.add(instruction);
        opcode += 1;
    }

    instructions
}

// <name> <...operands> = <opcode>
//
// where <opcode> is either:
// - hexcode (`0xFF`)
// - `auto`, meaning "one plus the previous opcode"
fn parse_instruction(s: &'_ str, opcode: u8, docs: String) -> Instruction<'_> {
    let mut parts = s.split_ascii_whitespace();

    let Ok(name) = parts
        .next()
        .ok_or_else(|| panic!("missing instruction name:\n{s}"));

    let mut operands = Vec::new();
    while let Some(next) = parts.next() {
        let Ok((name, ty)) = next
            .split_once(':')
            .ok_or_else(|| panic!("invalid operand {next:?} in instruction:\n{s}"));

        let ty = match ty {
            "reg" => OperandType::Reg,
            "mvar" => OperandType::Mvar,
            "uv" => OperandType::Uv,
            "lit" => OperandType::Lit,
            "lit8" => OperandType::Lit8,
            "fnid" => OperandType::FnId,
            "hostid" => OperandType::HostId,
            "imm8" => OperandType::Imm8,
            "imm16" => OperandType::Imm16,
            "imm16s" => OperandType::Imm16s,
            "imm24" => OperandType::Imm24,
            "imm24s" => OperandType::Imm24s,
            other => panic!("invalid operand type {other:?} in instruction:\n{s}"),
        };

        operands.push((Operand { name, ty }, ty.bits()));
    }

    let operands = match &operands[..] {
        [] => Operands::None,
        [(a, 8)] => Operands::A8 { a: *a },
        [(a, 24)] => Operands::A24 { a: *a },
        [(a, 8), (b, 8)] => Operands::A8B8 { a: *a, b: *b },
        [(a, 8), (b, 16)] => Operands::A8B16 { a: *a, b: *b },
        [(a, 8), (b, 8), (c, 8)] => Operands::A8B8C8 {
            a: *a,
            b: *b,
            c: *c,
        },

        _ => panic!("invalid operand combination {operands:?} in instruction:\n{s}"),
    };

    Instruction {
        name,
        docs,
        opcode,
        operands,
    }
}

// `0xFF`
fn parse_hex_u8(s: &str) -> Option<u8> {
    let s = s.strip_prefix("0x")?;

    u8::from_str_radix(s, 16).ok()
}

fn ident(name: &str) -> Ident {
    Ident::new(name, Span::call_site())
}

fn emit(is: Instructions) -> String {
    // ...
    //
    // - generate assembly and disassembly
    //   - assembly = function to encode the instruction
    //     - note that certain instructions will need help, such as jumps
    //     - which have to be patched after-the-fact
    //
    //   - disassembly = function to decode the instruction and "pretty-print" it
    //     - should constants be printed inline?
    //     - should registers be transformed into variable names where appropriate?
    //     - it's possible, because "bytecode" isn't just the instruction encoding,
    //       but also constants and debug info.
    //     - debug info _could_ be optional if you don't plan to serialize.
    //     - printing should NOT require source code,
    //       but it could be optional to provide line-by-line disassembly
    //
    //   - each instruction needs a stable serialization for bytecode caching
    //     - stored as little-endian (no byte swaps on most CPUs)
    //     - NOT stable across "breaking" versions.
    //
    // jump table and dispatch will be written manually
    //
    //

    let prelude = emit_prelude();
    let instruction_enum = emit_instruction_enum(&is);
    let operand_structs = emit_operand_structs(&is);
    let instruction_asm = emit_instruction_asm(&is);
    let jump_table = emit_jump_table(&is);

    let tokens = quote! {
        #prelude
        #instruction_enum
        #operand_structs
        #instruction_asm
        #jump_table
    };

    let file = syn::parse2::<syn::File>(tokens).expect("generated tokens should be valid Rust");
    format_file(
        "// Generated by asmgen. DO NOT EDIT\n//\n// See `asmgen/src/main.rs` and `src/codegen/opcodes/runtime.rs`\n\n",
        &file,
    )
}

fn format_file(header: &str, file: &syn::File) -> String {
    let raw = prettyplease::unparse(file);
    let lines: Vec<&str> = raw.lines().collect();
    let mut out = String::with_capacity(header.len() + raw.len() + lines.len());
    out.push_str(header);

    for (i, &line) in lines.iter().enumerate() {
        out.push_str(line);
        out.push('\n');

        let Some(&next) = lines.get(i + 1) else {
            continue;
        };
        if next.is_empty() || next == "}" || next == "    }" {
            continue;
        }

        let is_top_end = line == "}"
            || line.starts_with("#![")
            || (line.ends_with(';')
                && !line.starts_with(' ')
                && !(line.starts_with("use ") && next.starts_with("use ")));
        let is_member_end = line == "    }" && next.starts_with("    ");

        if is_top_end || is_member_end {
            out.push('\n');
        }
    }

    out
}

fn emit_prelude() -> TokenStream {
    quote! {
        #![allow(unsafe_op_in_unsafe_fn, dead_code, unused_variables)]

        #[cfg(feature = "tco")]
        use core::ptr::NonNull;

        #[cfg(feature = "tco")]
        use super::{Control, VmState};
        use super::ValueRaw;

        #[macro_use]
        mod runtime;

        pub use runtime::*;
    }
}

fn emit_instruction_enum(is: &Instructions) -> TokenStream {
    let decoded_variants = is.flat.iter().map(|i| {
        let name = ident(&i.type_name().to_string());
        let opcode = Literal::u8_unsuffixed(i.opcode);
        let fields = i.operands.iter().map(|(_, Operand { name, ty })| {
            let fname = ident(name);
            let fty = ident(ty.str());
            quote! { #fname: #fty }
        });
        quote! { #name { #(#fields),* } = #opcode }
    });

    let into_enum_arms = is.flat.iter().map(|i| {
        let name = ident(&i.type_name().to_string());
        let fields = i.operands.iter().map(|(_, Operand { name: field, .. })| {
            let fname = ident(field);
            quote! { #fname: #name(self).#fname() }
        });
        quote! { Opcode::#name => DecodedInsn::#name { #(#fields),* } }
    });

    let opcode_variants = is.flat.iter().map(|i| {
        let name = ident(&i.type_name().to_string());
        let opcode = Literal::u8_unsuffixed(i.opcode);
        quote! { #name = #opcode }
    });

    let from_u8_arms = is.flat.iter().map(|i| {
        let name = ident(&i.type_name().to_string());
        let opcode = Literal::u8_unsuffixed(i.opcode);
        quote! { #opcode => Self::#name }
    });

    quote! {
        #[derive(Clone, Copy)]
        #[repr(u8, align(4))]
        pub enum DecodedInsn {
            #(#decoded_variants,)*
        }

        impl Insn {
            #[inline]
            pub fn into_enum(self) -> DecodedInsn {
                match self.op() {
                    #(#into_enum_arms,)*
                }
            }
        }

        #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
        #[repr(u8)]
        pub enum Opcode {
            #(#opcode_variants,)*
        }

        impl Opcode {
            #[inline(always)]
            pub(super) fn from_u8(raw: u8) -> Self {
                match raw {
                    #(#from_u8_arms,)*
                    other => unreachable!("invalid Opcode: {other}"),
                }
            }
        }
    }
}

fn emit_operand_structs(is: &Instructions) -> TokenStream {
    let structs = is.flat.iter().map(|i| {
        let doc = format!(" {}", i.docs.trim());
        let name = ident(&i.type_name().to_string());
        let methods = i
            .operands
            .iter()
            .map(|(mode, Operand { name: field, ty })| {
                let fname = ident(field);
                let fty = ident(ty.str());
                let mode_ident = ident(&mode.to_string());
                let expr = match ty {
                    OperandType::Imm16s => quote! { #fty(self.0.#mode_ident() as i16) },
                    OperandType::Imm24s => quote! { #fty(self.0.#mode_ident().as_i24()) },
                    _ => quote! { #fty(self.0.#mode_ident()) },
                };
                quote! {
                    #[inline(always)]
                    pub fn #fname(self) -> #fty {
                        #expr
                    }
                }
            });

        quote! {
            #[doc = #doc]
            #[derive(Clone, Copy)]
            #[repr(transparent)]
            pub struct #name(Insn);

            impl #name {
                #[inline(always)]
                pub const fn from_insn(insn: Insn) -> Self {
                    Self(insn)
                }

                #(#methods)*
            }
        }
    });

    quote! {
        #(#structs)*
    }
}

fn emit_instruction_asm(is: &Instructions) -> TokenStream {
    let fns = is.flat.iter().map(|i| {
        let name = ident(i.name);
        let ty_name = ident(&i.type_name().to_string());
        let docs = format!(" {}", i.docs.trim());
        let mode = i.mode();
        let op_fn = format_ident!("op_{mode}");

        let params = i.operands.iter().map(|(_, Operand { name, ty })| {
            let pname = ident(name);
            let pty = ident(ty.str());
            quote! { #pname: #pty }
        });

        let mut args: Vec<TokenStream> = i
            .operands
            .iter()
            .map(|(_, Operand { name, .. })| {
                let pname = ident(name);
                quote! { #pname.0 }
            })
            .collect();
        while args.len() < mode.len() {
            args.push(quote! { 0 });
        }

        quote! {
            #[doc = #docs]
            pub const fn #name(#(#params),*) -> Insn {
                #op_fn(Opcode::#ty_name, #(#args),*)
            }
        }
    });

    quote! {
        pub mod asm {
            use super::*;

            #(#fns)*
        }
    }
}

fn emit_jump_table(is: &Instructions) -> TokenStream {
    let fields = is.flat.iter().map(|i| {
        let name = ident(i.name);
        quote! { pub #name: OpaqueHandler }
    });

    let jump_table_entries = is.flat.iter().map(|i| {
        let name = ident(i.name);
        quote! { #name }
    });

    let match_arms = is.flat.iter().map(|i| {
        let name = ident(i.name);
        let ty = ident(&i.type_name().to_string());
        quote! {
            Opcode::#ty => #name($vm, $ip, #ty::from_insn($insn), $sp)
        }
    });

    quote! {
        #[cfg(feature = "tco")]
        #[repr(C)]
        pub struct JumpTable {
            #(#fields,)*
        }

        #[cfg(feature = "tco")]
        impl JumpTable {
            #[inline]
            pub fn as_ptr(&self) -> Jt {
                let ptr = self as *const JumpTable as *mut OpaqueHandler;
                let ptr = unsafe { NonNull::new_unchecked(ptr) };
                Jt(ptr)
            }
        }

        #[cfg(feature = "tco")]
        macro_rules! jump_table_all {
            () => {
                JumpTable {
                    #(#jump_table_entries,)*
                }
            };
        }

        #[cfg(not(feature = "tco"))]
        macro_rules! dispatch_match {
            ($insn:expr, $vm:expr, $ip:expr, $sp:expr) => {
                match $insn.op() {
                    #(#match_arms,)*
                }
            };
        }
    }
}
