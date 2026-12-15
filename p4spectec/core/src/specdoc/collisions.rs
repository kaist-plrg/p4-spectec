//! Type and meta-variable names declared in two or more modules
//!
//! With `var x` in both `A` and `B`, `A#x_1` shows as `A#x_1`;
//! with `syntax typeIR` only in `IR`, `IR#typeIR_a` shows as `typeIR_a`.
//! Functions and relations always show their module.
//! Inside a rule, clause, group, or function declaring `-- var m : nat`,
//! a global `A#m` keeps its module so it reads apart from the local `m`.

use std::{
    collections::{BTreeMap, BTreeSet},
    rc::Rc,
};

use crate::lang::{
    common::{Id, ModId, Name},
    el::ast as el,
    pl::ast as pl,
};

/// Names that `syntax` or `var` declares in more than one module.
#[derive(Clone, Debug, Default)]
pub struct Collisions {
    /// Ids declared in more than one module, `x` for `A#x` and `B#x`.
    ids_global: BTreeSet<Rc<str>>,
    /// Ids declared locally in the scope being rendered, `m` for `-- var m : nat`.
    ids_local: BTreeSet<Rc<str>>,
}

impl Collisions {
    /// Collects the colliding names of an EL spec.
    pub fn of_el(spec_el: &el::Spec) -> Self {
        let decls = spec_el.iter().flat_map(|file_el| {
            file_el.defs.iter().filter_map(|def| {
                let id = match &def.node {
                    el::DefKind::ExternSyntax(def) => &def.id,
                    el::DefKind::Syntax(def) => &def.id,
                    el::DefKind::Var(def) => &def.id,
                    _ => return None,
                };
                Some((&file_el.module, id))
            })
        });
        Self::of_decls(decls)
    }

    /// Collects the colliding names of a PL spec.
    pub fn of_pl(spec_pl: &pl::Spec) -> Self {
        let decls = spec_pl.iter().flat_map(|module_pl| {
            module_pl.defs.iter().filter_map(|def| {
                let qid = match &def.node.node {
                    pl::DefKind::Typ(pl::TypDef::Extern(typ)) => &typ.qid,
                    pl::DefKind::Typ(pl::TypDef::Defined(typ)) => &typ.qid,
                    pl::DefKind::Var(var) => &var.qid,
                    _ => return None,
                };
                Some((&qid.module, &qid.id))
            })
        });
        Self::of_decls(decls)
    }

    /// Keeps the names whose declarations span two or more modules.
    fn of_decls<'a>(decls: impl Iterator<Item = (&'a ModId, &'a Id)>) -> Self {
        let mut modules: BTreeMap<Rc<str>, BTreeSet<Rc<str>>> = BTreeMap::new();
        for (module, id) in decls {
            modules
                .entry(id.node.clone())
                .or_default()
                .insert(module.node.clone());
        }
        let ids_global = modules
            .into_iter()
            .filter(|(_, modules)| modules.len() > 1)
            .map(|(id, _)| id)
            .collect();
        Self { ids_global, ids_local: BTreeSet::new() }
    }

    /// Copies the names for an EL rule or clause, its variable premises local.
    pub fn scoped_el(&self, prems: &[el::Prem]) -> Self {
        let ids_local = prems.iter().filter_map(|prem| match &prem.node {
            el::PremKind::Var(el::VarPrem { id, .. }) => Some(id),
            _ => None,
        });
        self.scoped(ids_local)
    }

    /// Copies the names for a PL group or function, its declarations local.
    pub fn scoped_pl(&self, vars_local: &[pl::VarDecl]) -> Self {
        self.scoped(vars_local.iter().map(|var_decl| &var_decl.id))
    }

    /// Copies the names for a scope that declares `ids_local`.
    fn scoped<'a>(&self, ids_local: impl Iterator<Item = &'a Id>) -> Self {
        let ids_local = ids_local.map(|id| id.node.clone()).collect();
        Self { ids_global: self.ids_global.clone(), ids_local }
    }

    /// Shows a type name bare unless it collides, `IR#typeIR` as `typeIR`.
    pub fn typ(&self, name_typ: &Name) -> Name {
        self.show(name_typ, name_typ.id())
    }

    /// Shows a meta-variable bare unless its declaration collides,
    /// `A#x_1` by `x`, or a local declaration shadows it.
    pub fn var(&self, name_var: &Name) -> Name {
        let id_decl = name_var.id().strip_suffix();
        match name_var {
            // A global shadowed by a local keeps its module
            Name::Qualified(_) if self.ids_local.contains(&id_decl.node) => name_var.clone(),
            _ => self.show(name_var, &id_decl),
        }
    }

    /// Drops the module of a name whose declared id does not collide.
    fn show(&self, name: &Name, id_decl: &Id) -> Name {
        if self.ids_global.contains(&id_decl.node) {
            name.clone()
        } else {
            Name::Bare(name.id().clone())
        }
    }
}
