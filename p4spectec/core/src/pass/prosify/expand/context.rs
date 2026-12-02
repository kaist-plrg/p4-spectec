//! Names in scope while lifting calls

use crate::lang::common::{Id, ds::set::IdSet};

use crate::runtime::envs::algo::MEnv;

/// Identifiers in use and meta-variables for naming lifted calls.
#[derive(Clone, Debug)]
pub(super) struct Context<'a> {
    /// Identifiers in use, which fresh names avoid.
    pub(super) frees: IdSet,
    /// Meta-variable types.
    pub(super) menv: &'a MEnv,
}

impl<'a> Context<'a> {
    // - Constructor

    pub(super) fn new(menv: &'a MEnv, frees: IdSet) -> Self {
        Self { frees, menv }
    }

    // - Adders

    pub(super) fn add_free(&mut self, id: Id) {
        self.frees.insert(id);
    }

    pub(super) fn add_frees(&mut self, ids: &IdSet) {
        for id in ids.iter().cloned() {
            self.add_free(id);
        }
    }
}
