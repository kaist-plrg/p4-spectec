//! Fresh algorithmic-language expressions
//!
//! With a single alias `flag : bool`,
//! `bool` becomes `flag` (or `flag'` if `flag` is already used),
//! and `bool?` adds an optional iteration around it.
//! The name is then primed until it clashes with nothing in scope.

use crate::lang::{
    common::{ds::set::NameSet, source::Span},
    traits::eq::SyntaxEq,
};

use crate::lang::il;

use crate::runtime::envs::algo::MEnv;

use super::{ast::*, var};

// == Expressions

/// Constructs a fresh variable expression for `typ`.
pub fn exp_from_typ(menv: &MEnv, is_dim: bool, names: &NameSet, typ: &Typ) -> (NameSet, Exp) {
    // Name from an alias or the type, then make it unique
    let mut var = var_from_typ(menv, &typ.span, typ);
    var.name = il::fresh::name(names, &var.name);
    // The caller continues with the new name taken
    let mut names_fresh = names.clone();
    names_fresh.insert(var.name.clone());
    let exp = var::as_exp(is_dim, &var);
    (names_fresh, exp)
}

// == Variables

/// Names a variable for `typ`: its unique alias if any, else its own text.
fn var_from_typ(menv: &MEnv, span: &Span, typ: &Typ) -> Var {
    let typ_name = crate::lang::data::typ::to_string_bare(typ);
    // An alias must have the type and not just be named after it
    let mut vars_alias = menv.iter().filter(|(name_alias, typ_alias)| {
        typ.syntax_eq(typ_alias) && typ_name.as_str() != name_alias.id().node.as_ref()
    });
    // Exactly one alias names the whole type
    if let (Some((name_alias, typ_alias)), None) = (vars_alias.next(), vars_alias.next()) {
        let mut name = name_alias.clone();
        name.id_mut().span = *span;
        return Var { name, typ: typ_alias.clone(), iters: vec![] };
    }

    match &typ.node {
        // An iterated type names its element and records the iteration
        TypKind::Iter(typ_inner, iter) => {
            let mut var = var_from_typ(menv, span, typ_inner);
            var.iters.push(*iter);
            var
        }
        // A plain named type names itself, keeping its module: `A#expr`
        TypKind::Var(name_typ, targs) if targs.is_empty() => {
            let mut name = name_typ.clone();
            name.id_mut().span = *span;
            Var { name, typ: typ.clone(), iters: vec![] }
        }
        // Otherwise the printed type, with bare names, is the name
        _ => Var {
            name: Name::Bare(crate::phrase! {
                node: typ_name.into(),
                span: *span,
            }),
            typ: typ.clone(),
            iters: vec![],
        },
    }
}
