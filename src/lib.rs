#![cfg_attr(feature = "tco", allow(incomplete_features))]
#![cfg_attr(feature = "tco", feature(explicit_tail_calls, rust_preserve_none_cc))]
#![allow(dead_code, unused_variables)] // TEMP
#![allow(private_bounds)] // intentional
#![allow(unsafe_op_in_unsafe_fn)] // this largely doesn't help

// NOTE: spaces between `mod` ensure ordering

pub mod span;

pub mod error;
pub use error::{Error, Result};

#[macro_use]
mod intern;

pub mod module;

#[macro_use]
pub mod token;

pub mod ast;

pub mod parser;

#[macro_use]
pub mod codegen;

mod vm;
pub use vm::{gc, value};

pub mod disasm;

pub mod core;

pub mod prelude {
    pub use crate::{
        codegen::EmitOptions,
        error::{Result as HebiResult, error},
        module::{
            Extern, Module, NativeFunction, NativeModule, TryFromHebiValue, TryIntoHebiValue,
            Value, f,
        },
        vm::{
            Hebi, Stdio, StdioWrite,
            gc::{
                self, AnyLocal, AnyRef, AnyRoot, DebugValue, EscapeSlot, HandleScope, Heap, Local,
                LocalSlot, Managed, Root, Scope, ValueRef, ValueRoot, ValueSlot,
            },
            value::{self, ExternAny, List, Str, Table, extern_data, host_function::Context},
        },
    };
}

pub fn parse(code: &str) -> Result<ast::Ast> {
    let tokens = token::tokenize(code);
    parser::parse(&tokens)
}

const _: () = assert!(
    cfg!(target_endian = "little"),
    "only little-endian architectures are supported"
);

#[cfg(test)]
pub(crate) fn panic_message(payload: Box<dyn std::any::Any + Send>) -> String {
    if let Some(msg) = payload.downcast_ref::<&str>() {
        (*msg).to_string()
    } else if let Some(msg) = payload.downcast_ref::<String>() {
        msg.clone()
    } else {
        "<non-string panic payload>".to_string()
    }
}
