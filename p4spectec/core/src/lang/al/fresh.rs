//! Fresh algorithmic-language expressions
//!
//! Variables are IL variables, so the naming is IL's:
//! with a single alias `flag : bool`, `bool` becomes `flag`,
//! and `set<typeId>` becomes `set` (or `set'` if `set` is already used).

use crate::lang::common::ds::{map::NameMap, set::NameSet};

use crate::lang::il;

use super::{ast::*, var};

// == Expressions

/// Constructs a fresh variable expression for `typ`.
pub fn exp_from_typ(
    menv_global: &NameMap<Typ>,
    menv_local: &NameMap<Typ>,
    is_dim: bool,
    names: &NameSet,
    typ: &Typ,
) -> (NameSet, Exp) {
    let var = il::fresh::var_from_typ(menv_global, menv_local, names, typ.span, typ);
    // The caller continues with the new name taken
    let mut names_fresh = names.clone();
    names_fresh.insert(var.name.clone());
    let exp = var::as_exp(is_dim, &var);
    (names_fresh, exp)
}
