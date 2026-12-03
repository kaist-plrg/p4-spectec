//! Fresh internal-language variables and expressions
//!
//! A fresh variable is named after its type (`nat`, `expr*`, `set` for `set<typeId>`),
//! or after a meta-variable that aliases the type when exactly one does,
//! then primed until it clashes with nothing in scope.

use crate::lang::{
    common::{
        ds::{map::PhraseMap, set::IdSet},
        source::Span,
    },
    traits::{
        cmp::SyntaxCmp,
        eq::SyntaxEq,
        print::{Names, Print},
    },
};

use super::ast::*;

/// Meta-variables in scope, keyed by anything that names them by an id.
type Metavars<K> = PhraseMap<K, Typ>;

/// Primes `id` until it differs from every same-based identifier in `ids`.
pub(crate) fn id(ids: &IdSet, id: &Id) -> Id {
    // Only identifiers sharing the base name can clash
    let base = id.strip_suffix().node;
    let ids = ids
        .iter()
        .filter(|id_other| id_other.strip_suffix().node == base)
        .cloned()
        .collect::<IdSet>();
    let mut fresh = id.clone();
    // Add primes until free
    while ids.contains(&fresh) {
        fresh.node = format!("{}'", fresh.node).into();
    }
    fresh
}

/// The unique meta-variable aliasing `typ`, if there is exactly one.
fn find_alias<K: SyntaxCmp + AsRef<Id>>(
    metavars: &Metavars<K>,
    span: &Span,
    typ: &Typ,
) -> Option<Var> {
    let typ_name = typ.to_string_as(Names::Bare);
    // An alias must have the type and not just be named after it
    let mut matching = metavars.iter().filter(|(key_alias, typ_alias)| {
        typ.syntax_eq(typ_alias) && typ_name.as_str() != key_alias.as_ref().node.as_ref()
    });
    let (key_alias, typ_alias) = matching.next()?;
    let id_alias = key_alias.as_ref();
    // Two aliases would make the name ambiguous
    if matching.next().is_some() {
        return None;
    }
    Some(Var {
        id: crate::phrase! {
            node: id_alias.node.clone(),
            span: *span,
        },
        typ: typ_alias.clone(),
        iters: vec![],
    })
}

/// Names a variable for `typ`: an alias if any, else the type's head or own text,
/// peeling off iterations.
fn var_from_typ_inner<K: SyntaxCmp + AsRef<Id>>(
    metavars: &Metavars<K>,
    span: &Span,
    typ: &Typ,
) -> Var {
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
        // A type application is named by its head: `set<typeId>` names `set`
        TypKind::Var(id_head, targs) if !targs.is_empty() => Var {
            id: crate::phrase! {
                node: id_head.id().node.clone(),
                span: *span,
            },
            typ: typ.clone(),
            iters: vec![],
        },
        // Otherwise the printed type is the name
        _ => Var {
            id: crate::phrase! {
                node: typ.to_string_as(Names::Bare).into(),
                span: *span,
            },
            typ: typ.clone(),
            iters: vec![],
        },
    }
}

/// Constructs a fresh variable for `typ`.
pub fn var_from_typ<K: SyntaxCmp + AsRef<Id>>(
    metavars: &Metavars<K>,
    ids: &IdSet,
    span: Span,
    typ: &Typ,
) -> Var {
    let mut var = var_from_typ_inner(metavars, &span, typ);
    var.id = id(ids, &var.id);
    var
}

/// Constructs a fresh wildcard variable for `typ`.
pub fn var_from_typ_wildcard<K: SyntaxCmp + AsRef<Id>>(
    metavars: &Metavars<K>,
    ids: &IdSet,
    span: Span,
    typ: &Typ,
) -> Var {
    let mut var = var_from_typ_inner(metavars, &span, typ);
    // Wildcards are marked with a leading underscore
    var.id.node = format!("_{}", var.id.node).into();
    var.id = id(ids, &var.id);
    var
}
