//! Environments used by elaboration
//!
//! Elaboration tracks types, variable dimensions, and meta-variable types,
//! plus relations, their input hints, and functions.

use crate::lang::{
    common::ds::map::{IdMap, QRefMap, VarMap},
    hints::input::InputHint,
};

use crate::lang::il::{ast, stage::Source};

use crate::runtime::{dim::Dim, typdef::TypeDef};

/// Type names to their definitions.
pub type TDEnv<P = Source> = QRefMap<TypeDef<P>>;
/// Variables to their bound dimension.
pub type VEnv = VarMap<Dim>;
/// Meta-variables, global or local, to their types.
pub type MEnv = QRefMap<ast::Typ>;
/// Relations, always global, to their definitions.
pub type REnv = QRefMap<ast::RelDef>;
/// Relations to their input hints.
pub type IHEnv = IdMap<InputHint>;
/// Functions, global or function parameters, to their definitions.
pub type FEnv = QRefMap<ast::MetaFuncDef>;
