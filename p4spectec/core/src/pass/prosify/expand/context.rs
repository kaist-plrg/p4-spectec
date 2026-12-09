//! Names in scope while lifting calls

use crate::lang::common::{Name, ds::set::NameSet};

use crate::runtime::envs::algo::MEnv;

/// Identifiers in use and meta-variables for naming lifted calls.
#[derive(Clone, Debug)]
pub(super) struct Context<'a> {
    /// Identifiers in use, which fresh names avoid.
    pub(super) frees: NameSet,
    /// Meta-variable types.
    pub(super) menv: &'a MEnv,
}

impl<'a> Context<'a> {
    // - Constructor

    pub(super) fn new(menv: &'a MEnv, frees: NameSet) -> Self {
        Self { frees, menv }
    }

    // - Adders

    pub(super) fn add_free(&mut self, name: Name) {
        self.frees.insert(name);
    }

    pub(super) fn add_frees(&mut self, names: &NameSet) {
        for name in names.iter().cloned() {
            self.add_free(name);
        }
    }
}
