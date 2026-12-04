//! Shared execution environments
//!
//! `caches` memoize calls.
//! `host` holds the host's definitions of extern types.

pub mod caches;
mod host;

pub use host::HTDEnv;

use crate::lang::common::ds::map::{FrozenQIdMap, MicroIdMap};

use crate::lang::il::stage::Prepared;

use crate::runtime::typdef;

/// A type definition, prepared by default for execution.
pub type TypeDef<P = Prepared> = typdef::TypeDef<P>;

/// Qualified type names to their definitions, fixed once loading ends.
pub type FrozenTDEnv = FrozenQIdMap<TypeDef>;

/// Type parameters to their definitions, for one or two bindings shared when a context is cloned.
pub type MicroTDEnv = MicroIdMap<TypeDef>;
