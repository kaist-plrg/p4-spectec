//! Walks over the definitions of one file
//!
//! A definition head may only extend a declaration of the file's module:
//! `rule R/g`, `def $f`, and `table $f` name their declaration,
//! and `syntax t = ...` completes a forward `syntax t` of its own module only.

use crate::lang::{
    common::{Id, ModId, source::Span},
    el::ast as el,
};

use super::{
    error::{self, ResolveError},
    scope::{Decls, Namespace, TypState},
};

/// The definitions of one file, in the scope of its module and uses.
pub(super) struct Walk<'a> {
    pub(super) decls: &'a Decls,
    pub(super) module: ModId,
    pub(super) uses: &'a [(ModId, Span)],
}

impl Walk<'_> {
    pub(super) fn file(&self, file_el: &el::File) -> Result<(), ResolveError> {
        file_el.defs.iter().try_for_each(|def_el| self.def(def_el))
    }

    fn def(&self, def: &el::Def) -> Result<(), ResolveError> {
        match &def.node {
            // A type body completes its own module's forward declaration
            el::DefKind::Typ(def) => self.check_typ_def(&def.id),
            // Rules, table rows, and clauses extend their own module's declaration
            el::DefKind::RuleGroup(def) => self.check_owner(Namespace::Rel, &def.relid),
            el::DefKind::TableDef(el::TableDef { id, .. })
            | el::DefKind::FuncDef(el::FuncDef { id, .. }) => self.check_owner(Namespace::Func, id),
            // Declarations and separators have no head to check
            _ => Ok(()),
        }
    }

    /// Checks that a definition head names a declaration of the current module.
    ///
    /// An undeclared name passes; elaboration reports it.
    fn check_owner(&self, namespace: Namespace, id: &Id) -> Result<(), ResolveError> {
        let owners = self.decls.owners(namespace, id);
        if owners.is_empty() || owners.iter().any(|owner| owner.module == self.module) {
            return Ok(());
        }
        let owner = &owners[0];
        Err(error::definition_outside_module(id, owner.module, &owner.span))
    }

    /// Checks that a type body does not complete another module's forward declaration.
    ///
    /// Without a forward `syntax t` of its own module,
    /// `syntax t = ...` declares a new type unless a used module leaves `t` without a body.
    fn check_typ_def(&self, id: &Id) -> Result<(), ResolveError> {
        // A forward declaration of the current module is completed here
        if let Some(TypState::Completed) = self.decls.typ_state(self.module, id) {
            return Ok(());
        }
        // A used module's type without a body cannot be completed here
        for (module, _) in self.uses {
            if let Some(TypState::Forward(span)) = self.decls.typ_state(*module, id) {
                return Err(error::definition_outside_module(id, *module, &span));
            }
        }
        Ok(())
    }
}
