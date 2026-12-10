//! Runtime representation of internal-language function definitions
//!
//! A `FuncTypeDef` is what a function name resolves to in a function environment:
//! a function parameter of a defining clause, or a declared function.

use crate::lang::il::ast::{MetaFuncDef, Param, TParam, Typ};

/// Runtime representation of a function definition.
#[derive(Clone, Debug, PartialEq)]
pub enum FuncTypeDef {
    /// A function parameter, `def $g(nat) : nat`, bound by a clause head.
    Parameter(Vec<TParam>, Vec<Param>, Typ),
    /// A declared function.
    Declared(MetaFuncDef),
}
