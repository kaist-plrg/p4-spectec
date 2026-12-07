//! Name resolution over EL
//!
//! `resolve_spec` checks module dependencies and returns the specification.

use crate::lang::el::ast as el;

use super::{ResolveError, dep};

// - Entry point

/// Checks module dependencies, returning the specification unchanged.
pub(super) fn resolve_spec(spec_el: el::Spec) -> Result<el::Spec, ResolveError> {
    let modids_sorted = dep::check_dep(&spec_el)?;
    Ok(spec_el)
}
