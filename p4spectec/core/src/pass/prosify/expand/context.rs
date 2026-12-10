//! Names in scope while lifting calls

use crate::lang::{
    common::{Name, ds::set::NameSet},
    sl::ast::VarDecl,
};

use crate::runtime::envs::algo::MEnv;

/// Identifiers in use and meta-variables for naming lifted calls.
#[derive(Clone, Debug)]
pub(super) struct Context<'a> {
    /// Identifiers in use, which fresh names avoid.
    pub(super) frees: NameSet,
    /// Meta-variable types, global to the spec.
    pub(super) menv_global: &'a MEnv,
    /// Meta-variable types local to the group or function under expansion.
    pub(super) menv_local: MEnv,
}

impl<'a> Context<'a> {
    // - Constructor

    pub(super) fn new(menv_global: &'a MEnv, frees: NameSet) -> Self {
        Self { frees, menv_global, menv_local: MEnv::new() }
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

    /// Adds the meta-variables a group or function declares.
    pub(super) fn add_metavars_local(&mut self, vars_local: &[VarDecl]) {
        for var_decl in vars_local {
            self.menv_local
                .insert(Name::Bare(var_decl.id.clone()), var_decl.typ.clone());
        }
    }
}
