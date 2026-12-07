//! Module resolution of EL before elaboration
//!
//! `convert` checks every `use` line and qualified name against
//! the declared modules: the module must exist, must not be the
//! referring module itself, and must not close a dependency cycle.
//!
//! For example, `mod A` with `use B` fails when `B` uses `A`.

mod dep;
mod error;
mod transform;

use crate::lang::el;

pub use error::ResolveError;

// == Entry point

/// Checks module references of an EL specification.
pub fn convert(spec_el: el::ast::Spec) -> Result<el::ast::Spec, ResolveError> {
    transform::resolve_spec(spec_el)
}
