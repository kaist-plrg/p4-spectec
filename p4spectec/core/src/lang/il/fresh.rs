//! Fresh internal-language variables and expressions
//!
//! A fresh variable is named after its type (`nat`, `expr*`, `set` for `set<typeId>`),
//! or after a meta-variable that aliases the type when exactly one does,
//! then primed until it clashes with nothing in scope.

use crate::lang::{
    common::{
        ds::{map::PhraseMap, set::VarSet},
        source::Span,
    },
    traits::{
        eq::SyntaxEq,
        print::{Names, Print},
    },
};

use super::ast::*;

/// Meta-variables in scope.
type Metavars = PhraseMap<VarRef, Typ>;

/// Primes `id` until it differs from every same-based variable in `ids`.
pub(crate) fn id(ids: &VarSet, id: &VarRef) -> VarRef {
    // Only variables sharing the meta-variable can clash
    let base = id.strip_suffix();
    let ids = ids
        .iter()
        .filter(|id_other| id_other.strip_suffix().syntax_eq(&base))
        .cloned()
        .collect::<VarSet>();
    let mut fresh = id.clone();
    // Add primes until free
    while ids.contains(&fresh) {
        let id_fresh = fresh.id_mut();
        id_fresh.node = format!("{}'", id_fresh.node).into();
    }
    fresh
}

/// The unique meta-variable aliasing `typ`, if there is exactly one.
fn find_alias(metavars: &Metavars, span: &Span, typ: &Typ) -> Option<Var> {
    let typ_name = typ.to_string_as(Names::Bare);
    // An alias must have the type and not just be named after it
    let mut matching = metavars.iter().filter(|(key_alias, typ_alias)| {
        typ.syntax_eq(typ_alias) && typ_name.as_str() != key_alias.id().node.as_ref()
    });
    let (key_alias, typ_alias) = matching.next()?;
    // Two aliases would make the name ambiguous
    if matching.next().is_some() {
        return None;
    }
    let mut id = key_alias.clone();
    id.id_mut().span = *span;
    Some(Var { id, typ: typ_alias.clone(), iters: vec![] })
}

/// Names a variable for `typ`: an alias if any, else the type's head or own text,
/// peeling off iterations.
fn var_from_typ_inner(metavars: &Metavars, span: &Span, typ: &Typ) -> Var {
    // An alias names the whole type, iterations included
    if let Some(alias) = find_alias(metavars, span, typ) {
        return alias;
    }
    match &typ.node {
        // An iterated type names its element and records the iteration
        TypKind::Iter(inner, iter) => {
            let mut var = var_from_typ_inner(metavars, span, inner);
            var.iters.push(*iter);
            var
        }
        // A named type is its own meta-variable: `set<typeId>` names `set`
        TypKind::Var(id_head, _) => {
            let mut id = id_head.clone();
            id.id_mut().span = *span;
            Var { id, typ: typ.clone(), iters: vec![] }
        }
        // Otherwise the printed type is a local name
        _ => Var {
            id: VarRef::Local(crate::phrase! {
                node: typ.to_string_as(Names::Bare).into(),
                span: *span,
            }),
            typ: typ.clone(),
            iters: vec![],
        },
    }
}

/// Constructs a fresh variable for `typ`.
pub fn var_from_typ(metavars: &Metavars, ids: &VarSet, span: Span, typ: &Typ) -> Var {
    let mut var = var_from_typ_inner(metavars, &span, typ);
    var.id = id(ids, &var.id);
    var
}

/// Constructs a fresh wildcard variable for `typ`.
pub fn var_from_typ_wildcard(metavars: &Metavars, ids: &VarSet, span: Span, typ: &Typ) -> Var {
    let mut var = var_from_typ_inner(metavars, &span, typ);
    // Wildcards are marked with a leading underscore
    let id_wild = var.id.id_mut();
    id_wild.node = format!("_{}", id_wild.node).into();
    var.id = id(ids, &var.id);
    var
}
