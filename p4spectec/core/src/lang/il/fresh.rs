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
    traits::{cmp::SyntaxCmp, eq::SyntaxEq},
};

use super::ast::*;

/// Meta-variables in scope, by id or by name.
type Metavars<K> = PhraseMap<K, Typ>;

/// A meta-variable key, read by its id: `x` and `A#x` both name `x`.
pub trait MetavarKey: SyntaxCmp {
    /// The id a fresh variable takes after the meta-variable.
    fn id_metavar(&self) -> &Id;
}

impl MetavarKey for Id {
    fn id_metavar(&self) -> &Id {
        self
    }
}

impl MetavarKey for Name {
    fn id_metavar(&self) -> &Id {
        self.id()
    }
}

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
fn find_alias<K: MetavarKey>(metavars: &Metavars<K>, span: &Span, typ: &Typ) -> Option<Var> {
    let typ_name = crate::lang::data::typ::to_string_bare(typ);
    // An alias must have the type and not just be named after it
    let mut matching = metavars.iter().filter(|(id_alias, typ_alias)| {
        typ.syntax_eq(typ_alias) && typ_name.as_str() != id_alias.id_metavar().node.as_ref()
    });
    let (id_alias, typ_alias) = matching.next()?;
    // Two aliases would make the name ambiguous
    if matching.next().is_some() {
        return None;
    }
    Some(Var {
        id: crate::phrase! {
            node: id_alias.id_metavar().node.clone(),
            span: *span,
        },
        typ: typ_alias.clone(),
        iters: vec![],
    })
}

/// Names a variable for `typ`: an alias if any, else the type's head or own text,
/// peeling off iterations.
fn var_from_typ_inner<K: MetavarKey>(metavars: &Metavars<K>, span: &Span, typ: &Typ) -> Var {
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
        TypKind::Var(name_head, targs) if !targs.is_empty() => Var {
            id: crate::phrase! {
                node: name_head.id().node.clone(),
                span: *span,
            },
            typ: typ.clone(),
            iters: vec![],
        },
        // Otherwise the printed type is the name
        _ => Var {
            id: crate::phrase! {
                node: crate::lang::data::typ::to_string_bare(typ).into(),
                span: *span,
            },
            typ: typ.clone(),
            iters: vec![],
        },
    }
}

/// Constructs a fresh variable for `typ`.
pub fn var_from_typ<K: MetavarKey>(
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
pub fn var_from_typ_wildcard<K: MetavarKey>(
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
