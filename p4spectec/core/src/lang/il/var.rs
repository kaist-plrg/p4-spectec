//! Variable-to-expression conversion and variable premise merging
//!
//! A variable `x` with iterations `*?` denotes the expression `(x*)?`;
//! `as_exp` builds that expression with the right type at every level.
//! `merge` unions the variable premises of rules or clauses sharing a scope.

use crate::lang::traits::eq::SyntaxEq;

use super::ast::*;
/// Converts `var` to an expression with the same type and iteration structure.
///
/// Starts with a variable reference
/// and wraps it once for each iterator in `var.iters`,
/// from innermost to outermost.
/// When `is_dim` is true,
/// each iteration carries a binder describing that dimension;
/// otherwise its binder list is empty.
pub fn as_exp(is_dim: bool, var: &Var) -> Exp {
    // Start from the bare variable at its base type
    let mut exp: Exp = crate::note_phrase!(node: ExpKind::Name(var.name.clone()), note: var.typ.node.clone(), span: var.name.id().span);
    let mut iters_prior = Vec::new();
    // Wrap one iteration at a time, lifting the type each time
    for iter in &var.iters {
        let typ_iter = crate::phrase! {
            node: TypKind::Iter(
                Box::new(crate::phrase! {
                    node: exp.note.as_ref().clone(),
                    span: exp.span,
                }),
                *iter,
            ),
            span: var.typ.span,
        };
        // Keep the element type separate from the dimensions below this binder
        let var_binder =
            Var { name: var.name.clone(), typ: var.typ.clone(), iters: iters_prior.clone() };
        let span = exp.span;
        exp = crate::note_phrase! {
            node: ExpKind::Iter(
                Box::new(exp),
                ExpIter { iter: *iter, vars: if is_dim { vec![var_binder] } else { vec![] } },
            ),
            note: typ_iter.node.clone(),
            span: span,
        };
        iters_prior.push(*iter);
    }
    exp
}

/// Unions variable premises by id, as one id must keep one type.
///
/// An id declared with two types returns the later premise and the earlier one.
pub fn merge(
    vars_local: impl IntoIterator<Item = VarPrem>,
) -> Result<Vec<VarPrem>, Box<(VarPrem, VarPrem)>> {
    let mut vars_merged: Vec<VarPrem> = Vec::new();
    for var_prem in vars_local {
        let var_merged_opt = vars_merged
            .iter()
            .find(|var_merged| var_merged.id.syntax_eq(&var_prem.id));
        match var_merged_opt {
            // A new id joins the union
            None => vars_merged.push(var_prem),
            // The same id with the same type is one declaration
            Some(var_merged) if var_merged.typ.syntax_eq(&var_prem.typ) => {}
            // The same id with another type conflicts
            Some(var_merged) => return Err(Box::new((var_prem, var_merged.clone()))),
        }
    }
    Ok(vars_merged)
}
