//! Scopes of files and the declarations they see
//!
//! `Decls::collect` records every declared name with the modules declaring it,
//! before any file is resolved, so a name's owners never depend on file order.
//! A type also records whether its module gives it a body:
//! `syntax t` alone leaves `t` forward-declared, `syntax t = nat` completes it.
//!
//! `FileScope::resolve_bare` holds the one ordering rule of bare names:
//! the current module, then each use of the file in order.

use std::{collections::BTreeMap, rc::Rc};

use crate::lang::{
    common::{Id, ModId, QId, source::Span},
    el::ast as el,
};

use super::error::{self, ResolveError};

/// The namespaces whose names belong to modules.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub enum Namespace {
    Typ,
    Metavar,
    Rel,
    Func,
}

/// The module that declares a name, and where.
#[derive(Clone, Debug)]
pub(super) struct Owner {
    pub(super) module: ModId,
    pub(super) span: Span,
}

/// Each namespaced name to its owners, one per module, in declaration order.
type Owners = BTreeMap<(Namespace, Rc<str>), Vec<Owner>>;

/// Whether a module gives a type its body.
#[derive(Clone, Copy, Debug)]
pub(super) enum TypState {
    /// Forward-declared at the span, with no body in the module.
    Forward(Span),
    /// Forward-declared and given its body in the module.
    Completed,
    /// Given its body without a forward declaration.
    Defined,
}

/// Every declared name of a specification.
#[derive(Debug, Default)]
pub(super) struct Decls {
    owners: Owners,
    /// The state of each type a module forward-declares or defines.
    typs: BTreeMap<(ModId, Rc<str>), TypState>,
}

impl Decls {
    /// Collects the declarations of every file.
    pub(super) fn collect(spec_el: &el::Spec) -> Self {
        let mut decls = Self::default();
        for file_el in spec_el {
            let module = ModId::from_name(&file_el.module);
            for def_el in &file_el.defs {
                decls.collect_def(module, &def_el.node);
            }
        }
        decls
    }

    fn collect_def(&mut self, module: ModId, def_kind: &el::DefKind) {
        match def_kind {
            // An extern type also names a meta-variable
            el::DefKind::ExternSyntax(def) => {
                self.declare(module, Namespace::Typ, &def.id);
                self.declare(module, Namespace::Metavar, &def.id);
            }
            // A type without parameters also names a meta-variable
            el::DefKind::Syntax(def) => {
                for entry in &def.entries {
                    self.declare_typ(module, &entry.id, &entry.tparams);
                    self.forward(module, &entry.id);
                }
            }
            el::DefKind::Typ(def) => {
                self.declare_typ(module, &def.id, &def.tparams);
                self.complete(module, &def.id);
            }
            el::DefKind::Var(def) => self.declare(module, Namespace::Metavar, &def.id),
            // Relations
            el::DefKind::ExternRel(el::ExternRelDef { id, .. })
            | el::DefKind::Rel(el::RelDef { id, .. }) => self.declare(module, Namespace::Rel, id),
            // Functions
            el::DefKind::ExternDec(el::ExternDecDef { id, .. })
            | el::DefKind::BuiltinDec(el::BuiltinDecDef { id, .. })
            | el::DefKind::TableDec(el::TableDecDef { id, .. })
            | el::DefKind::FuncDec(el::FuncDecDef { id, .. }) => {
                self.declare(module, Namespace::Func, id)
            }
            // Bodies and separators declare nothing
            el::DefKind::RuleGroup(_)
            | el::DefKind::TableDef(_)
            | el::DefKind::FuncDef(_)
            | el::DefKind::Sep => {}
        }
    }

    /// Records `module` as an owner of a name, once per module.
    fn declare(&mut self, module: ModId, namespace: Namespace, id: &Id) {
        let owners = self
            .owners
            .entry((namespace, Rc::clone(&id.node)))
            .or_default();
        if !owners.iter().any(|owner| owner.module == module) {
            owners.push(Owner { module, span: id.span });
        }
    }

    fn declare_typ(&mut self, module: ModId, id: &Id, tparams: &[el::TParam]) {
        self.declare(module, Namespace::Typ, id);
        if tparams.is_empty() {
            self.declare(module, Namespace::Metavar, id);
        }
    }

    /// Marks a type forward-declared by `syntax t`.
    fn forward(&mut self, module: ModId, id: &Id) {
        let key = (module, Rc::clone(&id.node));
        let typ_state = match self.typs.get(&key) {
            None => TypState::Forward(id.span),
            Some(TypState::Defined) => TypState::Completed,
            Some(typ_state) => *typ_state,
        };
        self.typs.insert(key, typ_state);
    }

    /// Marks a type given its body by `syntax t = ...`.
    fn complete(&mut self, module: ModId, id: &Id) {
        let key = (module, Rc::clone(&id.node));
        let typ_state = match self.typs.get(&key) {
            None => TypState::Defined,
            Some(TypState::Forward(_)) => TypState::Completed,
            Some(typ_state) => *typ_state,
        };
        self.typs.insert(key, typ_state);
    }

    /// Returns the owners of a name, in declaration order.
    pub(super) fn owners(&self, namespace: Namespace, id: &Id) -> &[Owner] {
        self.owners
            .get(&(namespace, Rc::clone(&id.node)))
            .map_or(&[], Vec::as_slice)
    }

    pub(super) fn typ_state(&self, module: ModId, id: &Id) -> Option<TypState> {
        self.typs.get(&(module, Rc::clone(&id.node))).copied()
    }
}

// == File scopes

/// The module of one file, the modules it uses, and every module's declarations.
#[derive(Debug, Default)]
pub struct FileScope {
    /// The module the file's header declares.
    pub module: ModId,
    /// Each used module with the span of its `use` line.
    pub(super) uses: Vec<(ModId, Span)>,
    pub(super) decls: Rc<Decls>,
}

impl FileScope {
    /// Finds the module a bare name belongs to: the current one, then each use in order.
    ///
    /// A name declared only in modules out of sight is not visible;
    /// a name declared nowhere stays in the current module,
    /// where elaboration reports it undefined.
    pub fn resolve_bare(&self, namespace: Namespace, id: &Id) -> Result<QId, ResolveError> {
        let owners = self.decls.owners(namespace, id);
        let Some(owner) = owners.first() else {
            return Ok(QId::new(self.module, id.clone()));
        };
        // Search the current module, then the uses
        let module_opt = std::iter::once(self.module)
            .chain(self.uses.iter().map(|(used, _)| *used))
            .find(|module| owners.iter().any(|owner| owner.module == *module));
        match module_opt {
            Some(module) => Ok(QId::new(module, id.clone())),
            None => Err(error::name_not_visible(namespace, id, owner.module, &owner.span)),
        }
    }
}
