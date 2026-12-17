//! Node categories:
//! - Stmt
//! - Expr
//!
//! Types of nodes:
//! - Empty nodes
//! - Fixed-arity nodes
//! - Variable-arity nodes
//! - Mixed-arity nodes
//! - Inline-value nodes
//!   - Ident/String/Float stores intern table id as u32
//!   - Int stores value up to u56
//!
//! NOTE: Previously also had `Misc`, which was just `Ident`,
//! but there was no difference between `Ident` and `ExprUse`.
//! Can make a 3rd node category for these kinds of things
//! which don't need to be "traversed", and are only stored
//! directly in other nodes.
//! It stings a bit that `ExprUse` is "wasteful" though, because
//! it won't directly store an ident intern id...
//!
//! Need to generate:
//! - Kind enum
//! - Category-specific kind enums
//! - `Packed` wrapper structs for:
//!   - Categories (Stmt, Expr)
//!   - Nodes (Return, If, Do, Fn, Int, etc.)
//! - "Packing" function (store subnodes in AST)
//!   - Must include spans
//! - "Unpacked" structures for nodes
//!   - Spans are stored externally, so need getters for
//!     individual fields' spans
//! - Visitor trait
//! - Debug implementation
//!
//!

#![allow(dead_code)]

use std::{collections::BTreeMap, path::Path, str::FromStr};

use heck::ToPascalCase;
use proc_macro2::{Ident, Literal, Span, TokenStream};
use quote::{format_ident, quote};

fn main() {
    let args: Vec<String> = std::env::args().skip(1).take(2).collect();
    let [infile, outfile] = &args[..] else {
        panic!("invalid args: {args:?}\nexpected: infile outfile");
    };
    let infile = Path::new(&infile);
    let infile = std::fs::read_to_string(infile).expect("infile should exist");

    let mut nodes = parse_root(&infile);

    assign_tag_numbers(&mut nodes);
    let out = emit_nodes(nodes);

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

#[derive(Debug)]
struct Node<'a> {
    name: &'a str,
    category: Category,
    kind: NodeKind<'a>,
    tag_n: u8,
}

impl Node<'_> {
    #[inline]
    fn has_tail(&self) -> bool {
        match &self.kind {
            NodeKind::Empty => false,
            NodeKind::FixedArity { .. } => false,
            NodeKind::VariableArity { .. } => true,
            NodeKind::MixedArity { .. } => true,
            NodeKind::InlineValue { .. } => false,
        }
    }

    #[inline]
    fn tail(&self) -> Option<&Field<'_>> {
        match &self.kind {
            NodeKind::VariableArity { tail } | NodeKind::MixedArity { tail, .. } => Some(tail),
            _ => None,
        }
    }
}

#[derive(Debug)]
enum NodeKind<'a> {
    Empty,
    FixedArity {
        fields: Vec<Field<'a>>,
        inline: Option<Inline<'a>>, // only u24
    },
    VariableArity {
        tail: Field<'a>,
    },
    MixedArity {
        fields: Vec<Field<'a>>,
        tail: Field<'a>,
    },
    InlineValue {
        inline: Inline<'a>, // u24-u56
    },
}

#[derive(Debug, Clone, Copy)]
enum Category {
    Root,
    Stmt,
    Expr,
    Data, // only used to store data for other nodes, not as a node itself
}

impl Category {
    /// Returns `true` if the category is [`Root`].
    ///
    /// [`Root`]: Category::Root
    #[inline]
    fn is_root(&self) -> bool {
        matches!(self, Self::Root)
    }

    /// Returns `true` if the category is [`Stmt`].
    ///
    /// [`Stmt`]: Category::Stmt
    #[inline]
    fn is_stmt(&self) -> bool {
        matches!(self, Self::Stmt)
    }

    /// Returns `true` if the category is [`Expr`].
    ///
    /// [`Expr`]: Category::Expr
    #[inline]
    fn is_expr(&self) -> bool {
        matches!(self, Self::Expr)
    }

    /// Returns `true` if the category is [`Data`].
    ///
    /// [`Data`]: Category::Data
    #[inline]
    fn is_data(&self) -> bool {
        matches!(self, Self::Data)
    }
}

#[derive(Debug)]
struct Field<'a> {
    name: &'a str,
    ty: &'a str,
    opt: bool,
    tail: bool,
}

fn is_builtin_ty(v: &str) -> bool {
    matches!(v, "u32" | "i32" | "f32" | "bool")
}

fn is_lowercase_ty(v: &str) -> bool {
    matches!(v, "u56" | "u32" | "i32" | "u24" | "f32" | "bool")
}

fn ident(name: &str) -> Ident {
    Ident::new(name, Span::call_site())
}

fn pascal_ident(name: &str) -> Ident {
    Ident::new(&name.to_pascal_case(), Span::call_site())
}

fn type_path(ty: &str, super_: bool) -> TokenStream {
    let ty_ident = if is_lowercase_ty(ty) {
        ident(ty)
    } else {
        pascal_ident(ty)
    };
    if super_ && !is_builtin_ty(ty) {
        quote! { super::#ty_ident }
    } else {
        quote! { #ty_ident }
    }
}

impl Field<'_> {
    fn resolved_ty(&self, super_: bool) -> TokenStream {
        assert!(
            !(self.opt && self.tail),
            "a type cannot be optional and tail at the same time"
        );
        let ty = type_path(self.ty, super_);
        if self.opt {
            quote! { Opt<#ty> }
        } else {
            ty
        }
    }

    fn resolved_ty_spanned(&self) -> TokenStream {
        assert!(
            !(self.opt && self.tail),
            "a type cannot be optional and tail at the same time"
        );
        let ty = type_path(self.ty, true);
        if self.opt {
            quote! { Spanned<Opt<#ty>> }
        } else if self.tail {
            quote! { &'a [Spanned<#ty>] }
        } else {
            quote! { Spanned<#ty> }
        }
    }
}

#[derive(Debug, Clone, Copy)]
struct Inline<'a> {
    name: &'a str,
    ty: &'a str,
    bits: Bits,
}

impl Inline<'_> {
    fn resolved_ty(&self, super_: bool) -> TokenStream {
        type_path(self.ty, super_)
    }
}

#[derive(Debug, Clone, Copy)]
enum Bits {
    U24,
    U32,
    U56,
}

#[derive(Debug)]
struct BitsParseError;
impl std::error::Error for BitsParseError {}
impl std::fmt::Display for BitsParseError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "failed to parse bits")
    }
}

impl FromStr for Bits {
    type Err = BitsParseError;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        let v = match s {
            "u24" => Bits::U24,
            "u32" => Bits::U32,
            "u56" => Bits::U56,
            _ => return Err(BitsParseError),
        };
        Ok(v)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
struct NodeId(usize);

#[derive(Debug)]
struct Nodes<'a> {
    flat: Vec<Node<'a>>,
    by_name: BTreeMap<&'a str, NodeId>,

    stmts: Vec<NodeId>,
    exprs: Vec<NodeId>,
    data: Vec<NodeId>,
}

impl<'a> Nodes<'a> {
    fn new() -> Self {
        let mut this = Self {
            flat: Default::default(),
            by_name: Default::default(),

            stmts: Default::default(),
            exprs: Default::default(),
            data: Default::default(),
        };

        let root = Node {
            name: "root",
            category: Category::Root,
            kind: NodeKind::VariableArity {
                tail: Field {
                    name: "body",
                    ty: "stmt",
                    opt: false,
                    tail: true,
                },
            },
            tag_n: 1,
        };
        this.add(root.name, root);

        this
    }

    #[inline]
    fn add(&mut self, name: &'a str, desc: Node<'a>) {
        let node_id = NodeId(self.flat.len());

        match desc.category {
            Category::Root => {}
            Category::Stmt => self.stmts.push(node_id),
            Category::Expr => self.exprs.push(node_id),
            Category::Data => self.data.push(node_id),
        }
        if self.by_name.insert(name, node_id).is_some() {
            panic!("duplicate node: {name}");
        }
        self.flat.push(desc);
    }

    #[inline]
    fn root(&self) -> &Node<'_> {
        &self.flat[0]
    }

    #[inline]
    fn in_order(&self) -> impl Iterator<Item = &Node<'_>> + '_ {
        std::iter::once(self.root()).chain(
            self.stmts
                .iter()
                .copied()
                .chain(self.exprs.iter().copied())
                .chain(self.data.iter().copied())
                .map(|node| &self.flat[node.0]),
        )
    }

    #[inline]
    fn stmts(&self) -> impl Iterator<Item = &Node<'_>> + '_ {
        self.stmts.iter().copied().map(|node| &self.flat[node.0])
    }

    #[inline]
    fn exprs(&self) -> impl Iterator<Item = &Node<'_>> + '_ {
        self.exprs.iter().copied().map(|node| &self.flat[node.0])
    }

    #[inline]
    fn category(&self, ty: &str) -> Category {
        match ty {
            "expr" => Category::Expr,
            "stmt" => Category::Stmt,
            _ => {
                let id = self.by_name[ty];
                self.flat[id.0].category
            }
        }
    }
}

fn parse_root<'a>(s: &'a str) -> Nodes<'a> {
    let mut nodes = Nodes::new();

    for node_desc in s.split(';') {
        let node_desc = node_desc.trim();
        if node_desc.is_empty() {
            continue;
        }

        parse_node_desc(&mut nodes, node_desc);
    }

    nodes
}

fn parse_node_desc<'a>(nodes: &mut Nodes<'a>, node_desc: &'a str) {
    let Some((kind, rest)) = node_desc.split_once(' ') else {
        panic!("failed to parse node:\n{node_desc:?}");
    };
    let kind = kind.trim_end();
    let rest = rest.trim_start();

    let category = match kind {
        "stmt" => Category::Stmt,
        "expr" => Category::Expr,
        "data" => Category::Data,
        _ => panic!("invalid category: {kind}\n{node_desc}"),
    };

    let name_end_idx = rest
        .find('(')
        .or_else(|| rest.find('{'))
        .unwrap_or(rest.len());
    let name = rest[..name_end_idx].trim();
    let rest = rest[name_end_idx..].trim();

    let inline = if let Some(inline_info) = rest.strip_prefix('(') {
        let Some(end_idx) = inline_info.find(')') else {
            panic!("missing closing ) in node:\n{node_desc}");
        };
        let inline_info = &inline_info[..end_idx];
        let Some((inline_name, inline_info)) = inline_info.split_once(':') else {
            panic!("missing : in inline info:\n{node_desc}");
        };
        let name = inline_name.trim();
        let inline_info = inline_info.trim();

        let Some((ty, bits)) = inline_info.split_once(" as ") else {
            panic!("missing type and/or bits in inline info:\n{node_desc}");
        };
        let ty = ty.trim();
        let bits = bits.trim().parse().unwrap();

        Some(Inline { name, ty, bits })
    } else {
        None
    };

    let mut fields = Vec::new();
    let mut tail = None;

    if let Some(body_idx) = rest.find('{') {
        let Some(body_end_idx) = rest.rfind('}') else {
            panic!("failed to find body end:\n{node_desc}");
        };

        let body = rest[body_idx + 1..body_end_idx].trim();
        for field_desc in body.split(',') {
            let field_desc = field_desc.trim();
            if field_desc.is_empty() {
                continue;
            }

            let Some((name, ty)) = field_desc.split_once(':') else {
                panic!("invalid field: {field_desc:?}\n{node_desc}");
            };
            let name = name.trim();
            let ty = ty.trim();
            let (ty, opt) = match ty.strip_suffix('?') {
                Some(ty) => (ty, true),
                None => (ty, false),
            };

            let is_tail = ty.starts_with('[');
            if is_tail {
                let ty = ty.strip_prefix('[').unwrap();
                let ty = ty.trim();
                let ty = match ty.strip_suffix(']') {
                    Some(v) => v,
                    None => panic!("invalid field ty, missing closing ]:\n{node_desc}"),
                };
                let ty = ty.trim();
                tail = Some(Field {
                    name,
                    ty,
                    opt: false,
                    tail: true,
                });
            } else {
                fields.push(Field {
                    name,
                    ty,
                    opt,
                    tail: false,
                });
            }
        }
    };

    let kind = match (&fields[..], inline, tail) {
        ([], None, None) => NodeKind::Empty,
        ([], None, Some(tail)) => NodeKind::VariableArity { tail },
        ([], Some(inline), None) => NodeKind::InlineValue { inline },
        ([_, ..], None, None) => NodeKind::FixedArity {
            fields,
            inline: None,
        },
        ([_, ..], Some(inline), None) => {
            assert!(
                matches!(inline.bits, Bits::U24),
                "invalid node {name}, fixed-arity nodes may use at most 24 bits of inline storage:\n{node_desc}"
            );
            NodeKind::FixedArity {
                fields,
                inline: Some(inline),
            }
        }
        ([_, ..], None, Some(tail)) => NodeKind::MixedArity { fields, tail },
        (_, Some(_), Some(_)) => {
            panic!(
                "invalid node {name}, mixed-arity nodes may not use inline storage:\n{node_desc}"
            );
        }
    };

    let node = Node {
        name,
        category,
        kind,
        tag_n: u8::MAX,
    };
    nodes.add(name, node);
}

fn assign_tag_numbers(nodes: &mut Nodes<'_>) {
    let mut n = 2; // 0 is invalid, 1 = root, 255 = none

    // order is stmt, expr, data
    for stmt in nodes.stmts.iter().copied() {
        nodes.flat[stmt.0].tag_n = n;
        n += 1;
    }

    for expr in nodes.exprs.iter().copied() {
        nodes.flat[expr.0].tag_n = n;
        n += 1;
    }

    for data in nodes.data.iter().copied() {
        nodes.flat[data.0].tag_n = n;
        n += 1;
    }
}

fn push_item(items: &mut Vec<String>, tokens: TokenStream) {
    items.push(tokens.to_string());
}

fn emit_nodes(nodes: Nodes<'_>) -> String {
    let mut items = Vec::new();

    emit_prelude(&mut items);
    emit_nodekind_enum(&nodes, &mut items);
    emit_category_kind_enums(&nodes, &mut items);
    emit_packed_wrappers(&nodes, &mut items);
    emit_node_parts(&nodes, &mut items);
    emit_pack_impls(&nodes, &mut items);
    emit_field_getters(&nodes, &mut items);
    emit_span_getters(&nodes, &mut items);
    emit_debug_impls(&nodes, &mut items);

    let mut out = String::from(
        "// Generated by astgen. DO NOT EDIT\n//\n// See `astgen/src/main.rs` and `src/ast/runtime.rs`\n\n",
    );
    out.push_str(&items.join("\n\n"));
    out.push('\n');
    out
}

fn emit_prelude(out: &mut Vec<String>) {
    push_item(out, quote! { #![allow(dead_code, unused_variables)] });
    push_item(out, quote! { use std::marker::PhantomData; });
    push_item(
        out,
        quote! {
            use super::{
                AssignOp, Ast, DebugIter, FloatId, FromU56, IdentId, InfixOp, IntId, IntoU56,
                Node, NodeCastError, NodeList, Opt, Pack, Packed, PackedNode, PrefixOp, RangeKind,
                StrId, ValueNode, u24, u56,
            };
        },
    );
    push_item(out, quote! { use crate::span::{Span, Spanned}; });
}

fn emit_nodekind_enum(nodes: &Nodes<'_>, out: &mut Vec<String>) {
    let variants = nodes.in_order().map(|node| {
        let name = pascal_ident(node.name);
        let tag = Literal::u8_unsuffixed(node.tag_n);
        quote! { #name = #tag }
    });
    push_item(
        out,
        quote! {
            #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
            #[repr(u8)]
            pub enum NodeKind {
                #(#variants,)*
                None = 255,
            }
        },
    );

    let from_arms = nodes.in_order().map(|node| {
        let name = pascal_ident(node.name);
        let tag = Literal::u8_unsuffixed(node.tag_n);
        quote! { #tag => Self::#name }
    });
    push_item(
        out,
        quote! {
            impl NodeKind {
                #[inline]
                pub(super) fn from_u8(raw: u8) -> Self {
                    match raw {
                        #(#from_arms,)*
                        255 => Self::None,
                        other => unreachable!("invalid NodeKind tag: {other}"),
                    }
                }
            }
        },
    );
}

fn emit_category_kind_enums(nodes: &Nodes<'_>, out: &mut Vec<String>) {
    // note: intentionally leaving out `data`
    for (category_name, members) in [("stmt", &nodes.stmts), ("expr", &nodes.exprs)] {
        let category_ident = pascal_ident(category_name);
        let kind_enum = format_ident!("{category_ident}Kind");

        let variants = members.iter().map(|&id| {
            let name = pascal_ident(nodes.flat[id.0].name);
            quote! { #name(Node<'a, #name>) = NodeKind::#name as u8 }
        });
        push_item(
            out,
            quote! {
                #[repr(u8)]
                pub enum #kind_enum<'a> {
                    #(#variants,)*
                }
            },
        );

        let arms = members.iter().map(|&id| {
            let name = pascal_ident(nodes.flat[id.0].name);
            quote! {
                NodeKind::#name => #kind_enum::#name(Node {
                    ast: self.ast,
                    node: #name::from_packed(self.node.0),
                })
            }
        });
        push_item(
            out,
            quote! {
                impl<'a> Node<'a, #category_ident> {
                    #[inline]
                    pub fn kind(&self) -> #kind_enum<'a> {
                        match self.node.0.kind() {
                            #(#arms,)*
                            other => unreachable!("invalid {} kind: {other:?}", stringify!(#category_ident)),
                        }
                    }
                }
            },
        );
    }
}

fn emit_packed_wrappers(nodes: &Nodes<'_>, out: &mut Vec<String>) {
    // note: intentionally leaving out `data`
    let things = ["stmt", "expr"]
        .iter()
        .copied()
        .chain(nodes.in_order().map(|node| node.name));
    for name in things {
        let ty = pascal_ident(name);
        push_item(
            out,
            quote! {
                #[derive(Clone, Copy)]
                #[repr(transparent)]
                pub struct #ty(pub(super) Packed);
            },
        );
        push_item(
            out,
            quote! {
                impl From<#ty> for Packed {
                    #[inline]
                    fn from(v: #ty) -> Self {
                        v.0
                    }
                }
            },
        );
    }

    for (category, ids) in [("stmt", &nodes.stmts), ("expr", &nodes.exprs)] {
        let name = pascal_ident(category);
        let range_start = pascal_ident(nodes.flat[ids[0].0].name);
        let range_end = pascal_ident(nodes.flat[ids[ids.len() - 1].0].name);
        push_item(
            out,
            quote! {
                impl PackedNode for #name {
                    #[inline]
                    fn check_kind(kind: NodeKind) -> bool {
                        kind >= NodeKind::#range_start && kind <= NodeKind::#range_end
                    }

                    #[inline]
                    fn from_packed(v: Packed) -> Self {
                        debug_assert!(Self::check_kind(v.kind()));
                        Self(v)
                    }

                    #[inline]
                    fn into_packed(self) -> Packed {
                        self.0
                    }
                }
            },
        );
        push_item(
            out,
            quote! {
                impl TryFrom<Packed> for #name {
                    type Error = ();

                    #[inline]
                    fn try_from(v: Packed) -> Result<Self, Self::Error> {
                        if Self::check_kind(v.kind()) {
                            Ok(Self(v))
                        } else {
                            Err(())
                        }
                    }
                }
            },
        );
    }

    push_item(
        out,
        quote! {
            impl TryFrom<Packed> for Root {
                type Error = ();

                #[inline]
                fn try_from(v: Packed) -> Result<Self, Self::Error> {
                    if Self::check_kind(v.kind()) {
                        Ok(Self(v))
                    } else {
                        Err(())
                    }
                }
            }
        },
    );

    for node in nodes.in_order() {
        let name = pascal_ident(node.name);
        push_item(
            out,
            quote! {
                impl PackedNode for #name {
                    #[inline]
                    fn check_kind(kind: NodeKind) -> bool {
                        kind == NodeKind::#name
                    }

                    #[inline]
                    fn from_packed(v: Packed) -> Self {
                        debug_assert!(Self::check_kind(v.kind()));
                        Self(v)
                    }

                    #[inline]
                    fn into_packed(self) -> Packed {
                        self.0
                    }
                }
            },
        );
    }

    for node in nodes.stmts() {
        emit_category_casts(node, "Stmt", out);
    }

    for node in nodes.exprs() {
        emit_category_casts(node, "Expr", out);
    }
}

fn emit_category_casts(node: &Node<'_>, category: &str, out: &mut Vec<String>) {
    let name = pascal_ident(node.name);
    let category = ident(category);
    push_item(
        out,
        quote! {
            impl From<#name> for #category {
                #[inline]
                fn from(v: #name) -> Self {
                    #category(v.0)
                }
            }
        },
    );
    push_item(
        out,
        quote! {
            impl TryFrom<#category> for #name {
                type Error = NodeCastError;

                #[inline]
                fn try_from(v: #category) -> Result<Self, Self::Error> {
                    if !matches!(v.0.kind(), NodeKind::#name) {
                        return Err(NodeCastError);
                    }

                    Ok(Self(v.0))
                }
            }
        },
    );
}

fn emit_node_parts(nodes: &Nodes<'_>, out: &mut Vec<String>) {
    let mut structs = Vec::new();
    for node in nodes.in_order() {
        let name = pascal_ident(node.name);
        let generics = node.has_tail().then(|| quote! { <'a> });
        let mut fields = Vec::new();

        match &node.kind {
            NodeKind::Empty => {}
            NodeKind::FixedArity {
                fields: node_fields,
                inline,
            } => {
                for field in node_fields {
                    let fname = ident(field.name);
                    let fty = field.resolved_ty_spanned();
                    fields.push(quote! { pub #fname: #fty });
                }
                if let Some(inline) = inline {
                    let iname = ident(inline.name);
                    let ity = inline.resolved_ty(true);
                    fields.push(quote! { pub #iname: #ity });
                }
            }
            NodeKind::VariableArity { tail } => {
                let tname = ident(tail.name);
                let tty = tail.resolved_ty_spanned();
                fields.push(quote! { pub #tname: #tty });
            }
            NodeKind::MixedArity {
                fields: node_fields,
                tail,
            } => {
                for field in node_fields {
                    let fname = ident(field.name);
                    let fty = field.resolved_ty_spanned();
                    fields.push(quote! { pub #fname: #fty });
                }
                let tname = ident(tail.name);
                let tty = tail.resolved_ty_spanned();
                fields.push(quote! { pub #tname: #tty });
            }
            NodeKind::InlineValue { inline } => {
                let iname = ident(inline.name);
                let ity = inline.resolved_ty(true);
                fields.push(quote! { pub #iname: #ity });
            }
        }

        push_item(
            &mut structs,
            quote! {
                pub struct #name #generics {
                    #(#fields,)*
                }
            },
        );
    }

    out.push(format!(
        "pub mod spanned {{\nuse super::{{Opt, Spanned}};\n\n{}\n}}",
        structs.join("\n\n")
    ));
}

fn emit_pack_impls(nodes: &Nodes<'_>, out: &mut Vec<String>) {
    for node in nodes.in_order() {
        let name = pascal_ident(node.name);
        let generics = node.has_tail().then(|| quote! { <'a> });

        let body = match &node.kind {
            NodeKind::Empty => quote! {
                let _ = (self, ast);
                let node = Packed::kind_only(NodeKind::#name);
                #name(node)
            },
            NodeKind::FixedArity { fields, inline } => {
                let fnames: Vec<_> = fields.iter().map(|field| ident(field.name)).collect();
                if let Some(inline) = inline {
                    let iname = ident(inline.name);
                    quote! {
                        let Self { #iname, #(#fnames),* } = self;
                        #(let #fnames = #fnames.map(PackedNode::into_packed);)*
                        let index = ast.append(&[#(#fnames),*]);
                        let #iname: u24 = #iname.into_u24();
                        let node = Packed::fixed_arity_inline(NodeKind::#name, #iname, index);
                        #name(node)
                    }
                } else {
                    quote! {
                        let Self { #(#fnames),* } = self;
                        #(let #fnames = #fnames.map(PackedNode::into_packed);)*
                        let index = ast.append(&[#(#fnames),*]);
                        let node = Packed::fixed_arity(NodeKind::#name, index);
                        #name(node)
                    }
                }
            }
            NodeKind::VariableArity { tail } => {
                let tname = ident(tail.name);
                quote! {
                    let Self { #tname } = self;
                    let length = #tname.len();
                    if length > u24::MAX.get() as usize {
                        panic!("length is out of bounds for u24");
                    }
                    let length = u24::new(length as u32);
                    let index = ast.append_packed(#tname);
                    let node = Packed::variable_arity(NodeKind::#name, length, index);
                    #name(node)
                }
            }
            NodeKind::MixedArity { fields, tail } => {
                let fnames: Vec<_> = fields.iter().map(|field| ident(field.name)).collect();
                let tname = ident(tail.name);
                quote! {
                    let Self { #(#fnames,)* #tname } = self;
                    #(let #fnames = #fnames.map(PackedNode::into_packed);)*
                    let index = ast.append(&[#(#fnames),*]);

                    let length = #tname.len();
                    if length > u24::MAX.get() as usize {
                        panic!("length is out of bounds for u24");
                    }
                    let length = u24::new(length as u32);
                    let _ = ast.append_packed(#tname);
                    let node = Packed::mixed_arity(NodeKind::#name, length, index);
                    #name(node)
                }
            }
            NodeKind::InlineValue { inline } => {
                let iname = ident(inline.name);
                quote! {
                    let _ = ast;
                    let Self { #iname } = self;
                    let #iname: u56 = #iname.into_u56();
                    let node = Packed::inline(NodeKind::#name, #iname);
                    #name(node)
                }
            }
        };

        push_item(
            out,
            quote! {
                impl #generics Pack for spanned::#name #generics {
                    type Node = #name;

                    #[inline]
                    fn pack(self, ast: &mut Ast) -> Self::Node {
                        #body
                    }
                }
            },
        );
    }
}

fn emit_field_getters(nodes: &Nodes<'_>, out: &mut Vec<String>) {
    for node in nodes.in_order() {
        if matches!(node.kind, NodeKind::Empty) {
            continue;
        }
        let name = pascal_ident(node.name);
        let mut methods = Vec::new();

        match &node.kind {
            NodeKind::Empty => {}
            NodeKind::FixedArity { fields, inline } => {
                for (i, field) in fields.iter().enumerate() {
                    let fname = ident(field.name);
                    let fty = field.resolved_ty(false);
                    let offset = Literal::usize_unsuffixed(i);
                    push_item(
                        &mut methods,
                        quote! {
                            #[inline(always)]
                            pub fn #fname(&self) -> Node<'a, #fty> {
                                const OFFSET: usize = #offset;
                                let index = self.node.0.index();
                                let node = self.ast.nodes[index + OFFSET];
                                Node {
                                    ast: self.ast,
                                    node: <#fty>::from_packed(node),
                                }
                            }
                        },
                    );
                }

                if let Some(inline) = inline {
                    let iname = ident(inline.name);
                    let ity = inline.resolved_ty(false);
                    push_item(
                        &mut methods,
                        quote! {
                            #[inline(always)]
                            pub fn #iname(&self) -> ValueNode<'a, #ity> {
                                ValueNode {
                                    ast: self.ast,
                                    value: <#ity>::from_u24(self.node.0.u24()),
                                }
                            }
                        },
                    );
                }
            }
            NodeKind::VariableArity { tail } => {
                let tname = ident(tail.name);
                let tty = pascal_ident(tail.ty);
                push_item(
                    &mut methods,
                    quote! {
                        #[inline]
                        pub fn #tname(&self) -> NodeList<'a, #tty> {
                            NodeList {
                                ast: self.ast,
                                first_node_index: self.node.0.index(),
                                len: self.node.0.u24().get() as usize,
                                _type: PhantomData,
                            }
                        }
                    },
                );
            }
            NodeKind::MixedArity { fields, tail } => {
                for (i, field) in fields.iter().enumerate() {
                    let fname = ident(field.name);
                    let fty = field.resolved_ty(false);
                    let offset = Literal::usize_unsuffixed(i);
                    push_item(
                        &mut methods,
                        quote! {
                            #[inline(always)]
                            pub fn #fname(&self) -> Node<'a, #fty> {
                                const OFFSET: usize = #offset;
                                let index = self.node.0.index();
                                let node = self.ast.nodes[index + OFFSET];
                                Node {
                                    ast: self.ast,
                                    node: <#fty>::from_packed(node),
                                }
                            }
                        },
                    );
                }

                let tname = ident(tail.name);
                let tty = pascal_ident(tail.ty);
                let offset = Literal::usize_unsuffixed(fields.len());
                push_item(
                    &mut methods,
                    quote! {
                        #[inline]
                        pub fn #tname(&self) -> NodeList<'a, #tty> {
                            const OFFSET: usize = #offset;
                            NodeList {
                                ast: self.ast,
                                first_node_index: self.node.0.index() + OFFSET,
                                len: self.node.0.u24().get() as usize,
                                _type: PhantomData,
                            }
                        }
                    },
                );
            }
            NodeKind::InlineValue { inline } => {
                let iname = ident(inline.name);
                let ity = inline.resolved_ty(false);
                push_item(
                    &mut methods,
                    quote! {
                        #[inline(always)]
                        pub fn #iname(&self) -> ValueNode<'a, #ity> {
                            ValueNode {
                                ast: self.ast,
                                value: <#ity>::from_u56(self.node.0.u56()),
                            }
                        }
                    },
                );
            }
        }

        out.push(format!(
            "impl<'a> Node<'a, {name}> {{\n{}\n}}",
            methods.join("\n\n")
        ));
    }
}

fn emit_span_getters(nodes: &Nodes<'_>, out: &mut Vec<String>) {
    for node in nodes.in_order() {
        // these have no internal spans, so early-out
        if matches!(node.kind, NodeKind::Empty | NodeKind::InlineValue { .. }) {
            continue;
        }

        let name = pascal_ident(node.name);
        let mut methods = Vec::new();

        match &node.kind {
            NodeKind::Empty | NodeKind::InlineValue { .. } => {}
            NodeKind::FixedArity { fields, .. } => {
                for (i, field) in fields.iter().enumerate() {
                    let span_fn = format_ident!("{}_span", field.name.trim_end_matches('_'));
                    let offset = Literal::usize_unsuffixed(i);
                    push_item(
                        &mut methods,
                        quote! {
                            #[inline]
                            pub fn #span_fn(&self) -> Span {
                                let index = self.0.index();
                                self.ast.spans[index + #offset]
                            }
                        },
                    );
                }
            }
            NodeKind::VariableArity { tail } => {
                let spans_fn = format_ident!("{}_spans", tail.name.trim_end_matches('_'));
                push_item(
                    &mut methods,
                    quote! {
                        #[inline]
                        pub fn #spans_fn(&self) -> &'a [Span] {
                            let index = self.0.index();
                            let length = self.0.u24().get() as usize;
                            &self.ast.spans[index..index + length]
                        }
                    },
                );
            }
            NodeKind::MixedArity { fields, tail } => {
                for (i, field) in fields.iter().enumerate() {
                    let span_fn = format_ident!("{}_span", field.name.trim_end_matches('_'));
                    let offset = Literal::usize_unsuffixed(i);
                    push_item(
                        &mut methods,
                        quote! {
                            #[inline]
                            pub fn #span_fn(&self) -> Span {
                                let index = self.0.index();
                                self.ast.spans[index + #offset]
                            }
                        },
                    );
                }

                let spans_fn = format_ident!("{}_spans", tail.name.trim_end_matches('_'));
                let tail_start = Literal::usize_unsuffixed(fields.len());
                push_item(
                    &mut methods,
                    quote! {
                        #[inline]
                        pub fn #spans_fn(&self) -> &'a [Span] {
                            let index = #tail_start + self.0.index();
                            let tail_length = self.0.u24().get() as usize;
                            &self.ast.spans[index..index + tail_length]
                        }
                    },
                );
            }
        }

        out.push(format!(
            "impl<'a> Node<'a, {name}> {{\n{}\n}}",
            methods.join("\n\n")
        ));
    }
}

fn emit_debug_impls(nodes: &Nodes<'_>, out: &mut Vec<String>) {
    for (category, members) in [("stmt", &nodes.stmts), ("expr", &nodes.exprs)] {
        let category_pascal = pascal_ident(category);
        let kind_enum = format_ident!("{category_pascal}Kind");
        let arms = members.iter().map(|&id| {
            let name_pascal = pascal_ident(nodes.flat[id.0].name);
            quote! { #kind_enum::#name_pascal(node) => std::fmt::Debug::fmt(&node, f) }
        });
        push_item(
            out,
            quote! {
                impl<'a> std::fmt::Debug for Node<'a, #category_pascal> {
                    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
                        match self.kind() {
                            #(#arms,)*
                        }
                    }
                }
            },
        );
    }

    for node in nodes.in_order() {
        let name_pascal = pascal_ident(node.name);
        let name_str = name_pascal.to_string();

        let body = match &node.kind {
            NodeKind::Empty => quote! { write!(f, #name_str) },
            NodeKind::FixedArity { fields, inline } => {
                let inline_field = inline.map(|inline| {
                    let iname = ident(inline.name);
                    quote! { .field(&self.#iname()) }
                });
                let fixed_fields = fields.iter().map(|field| {
                    let fname = ident(field.name);
                    if field.opt {
                        quote! { .field(&self.#fname().as_option()) }
                    } else {
                        quote! { .field(&self.#fname()) }
                    }
                });
                quote! {
                    f.debug_tuple(#name_str)
                        #inline_field
                        #(#fixed_fields)*
                        .finish()
                }
            }
            NodeKind::VariableArity { tail } => {
                let tname = ident(tail.name);
                quote! {
                    f.debug_tuple(#name_str)
                        .field(&DebugIter(self.#tname().iter()))
                        .finish()
                }
            }
            NodeKind::MixedArity { fields, tail } => {
                let fixed_fields = fields.iter().map(|field| {
                    let fname = ident(field.name);
                    if field.opt {
                        quote! { .field(&self.#fname().as_option()) }
                    } else {
                        quote! { .field(&self.#fname()) }
                    }
                });
                let tname = ident(tail.name);
                quote! {
                    f.debug_tuple(#name_str)
                        #(#fixed_fields)*
                        .field(&DebugIter(self.#tname().iter()))
                        .finish()
                }
            }
            NodeKind::InlineValue { inline } => {
                let iname = ident(inline.name);
                quote! {
                    f.debug_tuple(#name_str)
                        .field(&self.#iname())
                        .finish()
                }
            }
        };

        push_item(
            out,
            quote! {
                impl<'a> std::fmt::Debug for Node<'a, #name_pascal> {
                    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
                        #body
                    }
                }
            },
        );
    }
}
