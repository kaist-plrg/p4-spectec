//! Type and meta-variable names declared in two or more modules
//!
//! With `var x` in both `A` and `B`, `A#x_1` shows as `A#x_1`;
//! with `syntax typeIR` only in `IR`, `IR#typeIR_a` shows as `typeIR_a`.
//! Functions and relations always show their module.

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
    ids: BTreeSet<Rc<str>>,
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
        let ids = modules
            .into_iter()
            .filter(|(_, modules)| modules.len() > 1)
            .map(|(id, _)| id)
            .collect();
        Self { ids }
    }

    /// Shows a type name bare unless it collides, `IR#typeIR` as `typeIR`.
    pub fn typ(&self, name_typ: &Name) -> Name {
        self.show(name_typ, name_typ.id())
    }

    /// Shows a meta-variable bare unless its declaration collides,
    /// `A#x_1` by `x`.
    pub fn var(&self, name_var: &Name) -> Name {
        self.show(name_var, &name_var.id().strip_suffix())
    }

    /// Drops the module of a name whose declared id does not collide.
    fn show(&self, name: &Name, id_decl: &Id) -> Name {
        if self.ids.contains(&id_decl.node) { name.clone() } else { Name::Bare(name.id().clone()) }
    }
}
