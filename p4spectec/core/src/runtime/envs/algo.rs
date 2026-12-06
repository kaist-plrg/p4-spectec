//! Environments used by algorithmic conversion
//!
//! Binding analysis tracks types, variable dimensions, and meta-variable types.

use crate::lang::common::ds::map::{QRefMap, VarMap};

use crate::lang::il::{ast, stage::Source};

use crate::runtime::{dim::Dim, typdef::TypeDef};

/// Type names to their definitions.
pub type TDEnv<P = Source> = QRefMap<TypeDef<P>>;
/// Variables to their bound dimension.
pub type VEnv = VarMap<Dim>;
/// Meta-variables to their types: primitives are local, the rest qualified.
pub type MEnv = QRefMap<ast::Typ>;
