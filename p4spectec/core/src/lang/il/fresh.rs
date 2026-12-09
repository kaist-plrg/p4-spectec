//! Fresh internal-language variables and expressions
//!
//! A fresh variable is named after its type (`nat`, `expr*`, `set` for `set<typeId>`),
//! or after a meta-variable that aliases the type when exactly one does,
//! then primed until it clashes with nothing in scope.

use crate::lang::{
    common::{
        ds::{map::NameMap, set::NameSet},
        source::Span,
    },
    traits::eq::SyntaxEq,
};

use super::ast::*;

/// Primes `name` until it differs from every same-based name in `names`.
pub(crate) fn name(names: &NameSet, name: &Name) -> Name {
    // Only names sharing the module and base can clash
    let name_base = name.strip_suffix();
    let names = names
        .iter()
        .filter(|name_other| name_other.strip_suffix().syntax_eq(&name_base))
        .cloned()
        .collect::<NameSet>();
    let mut name_fresh = name.clone();
    // Add primes until free
    while names.contains(&name_fresh) {
        let id_fresh = name_fresh.id_mut();
        id_fresh.node = format!("{}'", id_fresh.node).into();
    }
    name_fresh
}

/// The unique meta-variable aliasing `typ`, if there is exactly one.
fn find_alias(menv: &NameMap<Typ>, span: &Span, typ: &Typ) -> Option<Var> {
    let typ_name = crate::lang::data::typ::to_string_bare(typ);
    // An alias must have the type and not just be named after it
    let mut matching = menv.iter().filter(|(name_alias, typ_alias)| {
        typ.syntax_eq(typ_alias) && typ_name.as_str() != name_alias.id().node.as_ref()
    });
    let (name_alias, typ_alias) = matching.next()?;
    // Two aliases would make the name ambiguous
    if matching.next().is_some() {
        return None;
    }
    let mut name = name_alias.clone();
    name.id_mut().span = *span;
    Some(Var { name, typ: typ_alias.clone(), iters: vec![] })
}

/// Names a variable for `typ`: an alias if any, else the type's name or own text,
/// peeling off iterations.
fn var_from_typ_inner(menv: &NameMap<Typ>, span: &Span, typ: &Typ) -> Var {
    // An alias names the whole type, iterations included
    if let Some(alias) = find_alias(menv, span, typ) {
        return alias;
    }
    match &typ.node {
        // An iterated type names its element and records the iteration
        TypKind::Iter(inner, iter) => {
            let mut var = var_from_typ_inner(menv, span, inner);
            var.iters.push(*iter);
            var
        }
        // A named type is named by its head: `A#set<typeId>` names `A#set`
        TypKind::Var(name_head, _) => {
            let mut name = name_head.clone();
            name.id_mut().span = *span;
            Var { name, typ: typ.clone(), iters: vec![] }
        }
        // Otherwise the printed type is the name
        _ => Var {
            name: Name::Bare(crate::phrase! {
                node: crate::lang::data::typ::to_string_bare(typ).into(),
                span: *span,
            }),
            typ: typ.clone(),
            iters: vec![],
        },
    }
}

/// Constructs a fresh variable for `typ`.
pub fn var_from_typ(menv: &NameMap<Typ>, names: &NameSet, span: Span, typ: &Typ) -> Var {
    let mut var = var_from_typ_inner(menv, &span, typ);
    var.name = name(names, &var.name);
    var
}

/// Constructs a fresh wildcard variable for `typ`.
pub fn var_from_typ_wildcard(menv: &NameMap<Typ>, names: &NameSet, span: Span, typ: &Typ) -> Var {
    let mut var = var_from_typ_inner(menv, &span, typ);
    // Wildcards are marked with a leading underscore
    let id_var = var.name.id_mut();
    id_var.node = format!("_{}", id_var.node).into();
    var.name = name(names, &var.name);
    var
}
