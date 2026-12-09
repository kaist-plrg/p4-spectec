//! Module resolution of EL before elaboration
//!
//! `convert` checks every `use` line and qualified name against
//! the declared modules: the module must exist, must not be the
//! referring module itself, and must not close a dependency cycle.
//!
//! For example, `mod A` with `use B` fails when `B` uses `A`.
//! The files are then ordered so each module follows its dependencies.

mod context;
mod dep;
mod error;
mod namespace;
mod resolve;

use crate::lang::el;

pub use error::ResolveError;

// == Entry point

/// Checks module references of an EL specification,
/// ordering its files by module dependency.
pub fn convert(spec_el: &mut el::ast::Spec) -> Result<(), ResolveError> {
    resolve::resolve_spec(spec_el)
}
