//! Environments used by elaboration
//!
//! Elaboration tracks types, variable dimensions, and meta-variable types,
//! plus relations, their input hints, and functions.

use crate::lang::{
    common::ds::map::{IdMap, NameMap},
    hints::input::InputHint,
};

use crate::lang::il::{ast, stage::Source};

use crate::runtime::{dim::Dim, typdef::TypeDef};

/// Type names to their definitions.
pub type TDEnv<P = Source> = NameMap<TypeDef<P>>;
/// Variables to their bound dimension.
pub type VEnv = IdMap<Dim>;
/// Meta-variables, global or local, to their types.
pub type MEnv = NameMap<ast::Typ>;
/// Relations, always global, to their definitions.
pub type REnv = NameMap<ast::RelDef>;
/// Relations to their input hints.
pub type IHEnv = IdMap<InputHint>;
/// Functions, global or function parameters, to their definitions.
pub type FEnv = NameMap<ast::MetaFuncDef>;
