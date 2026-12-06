//! Names in scope while lifting calls

use crate::lang::common::{VarRef, ds::set::VarSet};

use crate::runtime::envs::algo::MEnv;

/// Identifiers in use and meta-variables for naming lifted calls.
#[derive(Clone, Debug)]
pub(super) struct Context<'a> {
    /// Identifiers in use, which fresh names avoid.
    pub(super) frees: VarSet,
    /// Meta-variable types.
    pub(super) menv: &'a MEnv,
}

impl<'a> Context<'a> {
    // - Constructor

    pub(super) fn new(menv: &'a MEnv, frees: VarSet) -> Self {
        Self { frees, menv }
    }

    // - Adders

    pub(super) fn add_free(&mut self, id: VarRef) {
        self.frees.insert(id);
    }

    pub(super) fn add_frees(&mut self, ids: &VarSet) {
        for id in ids.iter().cloned() {
            self.add_free(id);
        }
    }
}
