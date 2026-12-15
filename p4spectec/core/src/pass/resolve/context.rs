//! Module namespaces and the file under resolution
//!
//! `Context` holds the names each module declares,
//! plus the module and `use` lines of one file.

use crate::lang::common::{
    Id, ModId, QId,
    ds::{map::IdMap, set::IdSet},
};

use crate::lang::el::ast as el;

use super::{ResolveError, error, namespace::Namespace};

/// Namespaces of all modules, keyed by module name.
pub(super) type ModEnv = IdMap<Namespace>;

/// Where a bare name was found.
pub(super) enum Scope {
    /// Owned by no module: a primitive or a local binder,
    /// e.g. `nat` or a type parameter.
    Local,
    /// Declared by the module of the file.
    Itself(ModId),
    /// Declared by a module the file uses.
    Use(ModId),
}

/// Namespaces of all modules and the scope of one file.
#[derive(Clone, Debug)]
pub(super) struct Context {
    /// Module of the file.
    modid_current: ModId,
    /// Modules the file opens, in reverse `use` order.
    modids_use: Vec<ModId>,
    /// Names each module declares.
    modenv: ModEnv,
    /// Names bound inside the definition under resolution.
    namespace_local: Namespace,
}

impl Context {
    // == Constructors

    /// Creates the context of `file` over the collected namespaces.
    pub(super) fn new(modenv: ModEnv, file: &el::File) -> Self {
        let modid_current = file.module.clone();
        let modids_use = file
            .uses
            .iter()
            .rev()
            .map(|r#use| r#use.module.clone())
            .collect();
        // Primitive meta-variables belong to no module
        let namespace_local = Namespace::prelude();
        Self { modid_current, modids_use, modenv, namespace_local }
    }

    // == Local scope

    /// Returns a copy with `tparams` bound as types and meta-variables.
    pub(super) fn add_tparams(&self, tparams: &[el::TParam]) -> Result<Self, ResolveError> {
        let mut ctx = self.clone();
        for tparam in tparams {
            ctx.namespace_local.add_type(tparam.clone(), &[])?;
        }
        Ok(ctx)
    }

    /// Returns a copy with function parameter `id` bound as a function,
    /// as `def $g` binds `$g` in a clause head.
    pub(super) fn add_func_param(&self, id: Id) -> Result<Self, ResolveError> {
        let mut ctx = self.clone();
        ctx.namespace_local.add_func(id)?;
        Ok(ctx)
    }

    /// Returns a copy with variable premise `id` bound as a meta-variable,
    /// as `-- var x : t` binds `x` for the later premises.
    pub(super) fn add_var_prem(&self, id: Id) -> Result<Self, ResolveError> {
        // A premise variable must not reuse a type of its module
        let namespace_current = self.modenv.get(&self.modid_current).unwrap();
        if let Some(id_previous) = namespace_current.types.get(&id) {
            return Err(error::var_repeated(&id, id_previous));
        }
        let mut ctx = self.clone();
        ctx.namespace_local.add_var(id)?;
        Ok(ctx)
    }

    // == Resolution

    /// Finds the module declaring type `id`.
    pub(super) fn resolve_type(&self, id: &Id) -> Result<Scope, ResolveError> {
        self.resolve(id, |namespace| &namespace.types, error::type_undefined)
    }

    /// Finds the module declaring meta-variable `id`.
    pub(super) fn resolve_var(&self, id: &Id) -> Result<Scope, ResolveError> {
        // A suffixed variable `x_1` is governed by meta-variable `x`
        let id = &id.strip_suffix();
        self.resolve(id, |namespace| &namespace.vars, error::var_undefined)
    }

    /// Finds the module declaring relation `id`.
    pub(super) fn resolve_rel(&self, id: &Id) -> Result<Scope, ResolveError> {
        self.resolve(id, |namespace| &namespace.rels, error::rel_undefined)
    }

    /// Finds the module declaring function `id`.
    pub(super) fn resolve_func(&self, id: &Id) -> Result<Scope, ResolveError> {
        self.resolve(id, |namespace| &namespace.funcs, error::func_undefined)
    }

    /// Looks in the local scope, the current module,
    /// then the used modules, latest first.
    fn resolve(
        &self,
        id: &Id,
        names: fn(&Namespace) -> &IdSet,
        undefined: fn(&Id, Option<&ModId>) -> ResolveError,
    ) -> Result<Scope, ResolveError> {
        if names(&self.namespace_local).contains(id) {
            return Ok(Scope::Local);
        }
        let namespace_current = self.modenv.get(&self.modid_current).unwrap();
        if names(namespace_current).contains(id) {
            return Ok(Scope::Itself(self.modid_current.clone()));
        }
        for modid_use in self.modids_use.iter() {
            let namespace_use = self.modenv.get(modid_use).unwrap();
            if names(namespace_use).contains(id) {
                return Ok(Scope::Use(modid_use.clone()));
            }
        }
        Err(undefined(id, None))
    }

    // == Checks

    /// Checks that the module of `qid` declares it as a type.
    pub(super) fn check_type(&self, qid: &QId) -> Result<(), ResolveError> {
        self.check(qid, |namespace| &namespace.types, error::type_undefined)
    }

    /// Checks that the module of `qid` declares it as a meta-variable.
    pub(super) fn check_var(&self, qid: &QId) -> Result<(), ResolveError> {
        // A suffixed variable `A#x_1` is governed by meta-variable `A#x`
        let qid = &QId::new(qid.module.clone(), qid.id.strip_suffix());
        self.check(qid, |namespace| &namespace.vars, error::var_undefined)
    }

    /// Checks that the module of `qid` declares it as a relation.
    pub(super) fn check_rel(&self, qid: &QId) -> Result<(), ResolveError> {
        self.check(qid, |namespace| &namespace.rels, error::rel_undefined)
    }

    /// Checks that the module of `qid` declares it as a function.
    pub(super) fn check_func(&self, qid: &QId) -> Result<(), ResolveError> {
        self.check(qid, |namespace| &namespace.funcs, error::func_undefined)
    }

    /// Checks that the current module declares relation `id`,
    /// since rules extend only a relation of their own module.
    pub(super) fn check_extension_rel(&self, id: &Id) -> Result<(), ResolveError> {
        self.check_extension(id, |namespace| &namespace.rels, error::rel_extension_undeclared)
    }

    /// Checks that the current module declares function `id`,
    /// since clauses and rows extend only a function of their own module.
    pub(super) fn check_extension_func(&self, id: &Id) -> Result<(), ResolveError> {
        self.check_extension(id, |namespace| &namespace.funcs, error::func_extension_undeclared)
    }

    /// Looks only in the module `qid` names.
    fn check(
        &self,
        qid: &QId,
        names: fn(&Namespace) -> &IdSet,
        undefined: fn(&Id, Option<&ModId>) -> ResolveError,
    ) -> Result<(), ResolveError> {
        // Dependency checking already rejected unknown modules
        let namespace = self.modenv.get(&qid.module).unwrap();
        if names(namespace).contains(&qid.id) {
            return Ok(());
        }
        Err(undefined(&qid.id, Some(&qid.module)))
    }

    /// Looks only in the current module.
    fn check_extension(
        &self,
        id: &Id,
        names: fn(&Namespace) -> &IdSet,
        undeclared: fn(&Id, &ModId) -> ResolveError,
    ) -> Result<(), ResolveError> {
        let namespace_current = self.modenv.get(&self.modid_current).unwrap();
        if names(namespace_current).contains(id) {
            return Ok(());
        }
        Err(undeclared(id, &self.modid_current))
    }
}
