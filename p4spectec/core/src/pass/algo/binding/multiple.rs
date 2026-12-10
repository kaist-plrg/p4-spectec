//! Rewriting of repeated binding occurrences
//!
//! The leftmost occurrence keeps its identifier.
//! Each later occurrence is renamed,
//! and a side condition requires every renamed occurrence
//! to equal the leftmost one.
//!
//! -- let (int, int, int) = ...
//!
//! becomes
//!
//! -- let (int, int', int'') = ...,
//! -- if int = int' && int = int''

use crate::lang::{
    common::{Name, ds::map::NameMap, prim},
    traits::free::FreeNames,
};

use crate::lang::il::{self, ast};

use crate::lang::al;

use crate::runtime::{
    dim::Dim,
    envs::algo::VEnv,
    ops::typ::{Cardinality, cardinality},
};

use crate::{note_phrase, phrase};

use super::super::{AlgoError, error};

use super::{
    bind::{BEnv, Binding},
    context::Context,
    iteration::{ICtx, Iteration},
};

// == Rename environment

/// Ordered renamed occurrences for each repeated source name.
#[derive(Clone, Debug)]
pub struct RenameEnv {
    renames: NameMap<Vec<Name>>,
    dimensions: NameMap<Dim>,
}

impl RenameEnv {
    /// Starts an empty rename list for every `Multiple` binding.
    pub fn from_bindings(benv: &BEnv) -> Self {
        let mut renames = NameMap::new();
        let mut dimensions = NameMap::new();
        for (name, binding) in benv.iter() {
            let Binding::Multiple(dim) = binding else {
                continue;
            };
            renames.insert(name.clone(), Vec::new());
            dimensions.insert(name.clone(), dim.clone());
        }
        Self { renames, dimensions }
    }

    pub fn iter(&self) -> impl Iterator<Item = (&Name, &Vec<Name>)> {
        self.renames.iter()
    }

    fn get(&self, name: &Name) -> Option<&Vec<Name>> {
        self.renames.get(name)
    }

    fn get_mut(&mut self, name: &Name) -> Option<&mut Vec<Name>> {
        self.renames.get_mut(name)
    }

    fn dimension(&self, name: &Name) -> Option<&Dim> {
        self.dimensions.get(name)
    }
}

// == Binding renaming

/// Keeps the first occurrence of a repeated name, renaming later ones.
fn rename_name_exp(
    ctx: &mut Context,
    renv: &mut RenameEnv,
    exp: &ast::Exp,
    name: &Name,
) -> ast::Exp {
    let Some(names_rename) = renv.get_mut(name) else {
        return exp.clone();
    };
    // The first occurrence keeps its name, later ones get a fresh prime
    let name_rename =
        if names_rename.is_empty() { name.clone() } else { il::fresh::name(&ctx.frees, name) };
    ctx.add_free(name_rename.clone());
    names_rename.push(name_rename.clone());
    note_phrase!(node: ast::ExpKind::Name(name_rename), note: exp.note.clone(), span: exp.span)
}

/// Renames repeated binders inside an invertible expression.
pub fn rename_exp(ctx: &mut Context, renv: &mut RenameEnv, exp: &ast::Exp) -> ast::Exp {
    let kind = match &exp.node {
        // A repeated name gets its rename
        ast::ExpKind::Name(name) => return rename_name_exp(ctx, renv, exp, name),
        // Upcast: rename inside
        ast::ExpKind::UpCast(typ, exp_inner) => {
            let exp_inner = rename_exp(ctx, renv, exp_inner);
            ast::ExpKind::UpCast(typ.clone(), Box::new(exp_inner))
        }
        // Tuple: rename every component
        ast::ExpKind::Tuple(exps) => ast::ExpKind::Tuple(rename_exps(ctx, renv, exps)),
        // Case: rename the arguments
        ast::ExpKind::Case(not_exp) => {
            let not_exp = not_exp.map(|exp| rename_exp(ctx, renv, exp));
            ast::ExpKind::Case(Box::new(not_exp))
        }
        // Struct: rename the fields
        ast::ExpKind::Str(fields) => {
            let fields = fields
                .iter()
                .map(|ast::ExpField { atom, exp }| ast::ExpField {
                    atom: atom.clone(),
                    exp: rename_exp(ctx, renv, exp),
                })
                .collect();
            ast::ExpKind::Str(fields)
        }
        // Option: rename the payload
        ast::ExpKind::Opt(Some(exp_inner)) => {
            let exp_inner = rename_exp(ctx, renv, exp_inner);
            ast::ExpKind::Opt(Some(Box::new(exp_inner)))
        }
        // Empty option has nothing to rename
        ast::ExpKind::Opt(None) => return exp.clone(),
        // List: rename every element
        ast::ExpKind::List(exps) => ast::ExpKind::List(rename_exps(ctx, renv, exps)),
        // Cons: rename head and tail
        ast::ExpKind::Cons(exp_head, exp_tail) => {
            let exp_head = rename_exp(ctx, renv, exp_head);
            let exp_tail = rename_exp(ctx, renv, exp_tail);
            ast::ExpKind::Cons(Box::new(exp_head), Box::new(exp_tail))
        }
        // Iteration: rename inside, then its variables
        ast::ExpKind::Iter(exp_inner, ast::ExpIter { iter, vars }) => {
            let exp_inner = rename_exp(ctx, renv, exp_inner);
            // Iteration variables follow renamed occurrences still used inside
            let frees = exp_inner.free_names();
            let mut vars_renamed = Vec::new();
            for var in vars {
                match renv.get(&var.name) {
                    None => vars_renamed.push(var.clone()),
                    Some(names_rename) if names_rename.is_empty() => vars_renamed.push(var.clone()),
                    Some(names_rename) => {
                        vars_renamed.extend(
                            names_rename
                                .iter()
                                .filter(|name_rename| frees.contains(name_rename))
                                .map(|name_rename| ast::Var {
                                    name: name_rename.clone(),
                                    typ: var.typ.clone(),
                                    iters: var.iters.clone(),
                                }),
                        );
                    }
                }
            }
            ast::ExpKind::Iter(
                Box::new(exp_inner),
                ast::ExpIter { iter: *iter, vars: vars_renamed },
            )
        }
        // Non-invertible nodes hold no binders
        _ => return exp.clone(),
    };
    note_phrase!(node: kind, note: exp.note.clone(), span: exp.span)
}

pub fn rename_exps(ctx: &mut Context, renv: &mut RenameEnv, exps: &[ast::Exp]) -> Vec<ast::Exp> {
    exps.iter().map(|exp| rename_exp(ctx, renv, exp)).collect()
}

pub fn rename_arg(ctx: &mut Context, renv: &mut RenameEnv, arg: &ast::Arg) -> ast::Arg {
    let ast::ArgKind::Exp(exp) = &arg.node else {
        return arg.clone();
    };
    let exp = rename_exp(ctx, renv, exp);
    phrase!(node: ast::ArgKind::Exp(Box::new(exp)), span: arg.span)
}

pub fn rename_args(ctx: &mut Context, renv: &mut RenameEnv, args: &[ast::Arg]) -> Vec<ast::Arg> {
    args.iter().map(|arg| rename_arg(ctx, renv, arg)).collect()
}

// == Side-condition generation

/// Source names involved in a repeated binding.
pub struct Origin {
    pub name_bound: Name,
    pub name_repeated: Name,
}

/// A multibind check and the names that caused it.
pub struct AnalyzedPrem {
    pub prem_al: al::ast::Prem,
    pub origin: Origin,
}

/// Builds `name = name_rename`.
fn gen_exp_equality(name: &Name, name_rename: &Name, typ: &ast::Typ) -> ast::Exp {
    let span = name.id().span;
    let exp_l =
        note_phrase!(node: ast::ExpKind::Name(name.clone()), note: typ.node.clone(), span: span);
    let exp_r = note_phrase!(node: ast::ExpKind::Name(name_rename.clone()), note: typ.node.clone(), span: span);
    note_phrase! {
        node: ast::ExpKind::Cmp(
            ast::CmpOp::Bool(prim::bool::CmpOp::Eq),
            ast::OpTyp::Bool,
            Box::new(exp_l),
            Box::new(exp_r),
        ),
        note: ast::TypKind::Bool,
        span: span,
    }
}

/// Builds `x = x' /\ x = x''` for one repeated name under its iterations.
///
/// Returns `None` when the name occurred only once.
fn generate_side_condition(
    iter_ctx: &ICtx,
    dim: &Dim,
    name: &Name,
    names_rename: &[Name],
) -> Option<AnalyzedPrem> {
    let mut names_repeated = names_rename.iter().skip(1);
    let name_rename = names_repeated.next()?;
    let name_bound = names_rename.first()?.clone();
    // Locate the condition at the last occurrence
    let mut name_repeated = name.clone();
    name_repeated.id_mut().span = names_rename.last()?.id().span;
    let span = name_repeated.id().span;
    let mut exp = gen_exp_equality(&name_repeated, name_rename, &dim.typ);
    // Conjoin one equality per renamed occurrence
    for name_rename in names_repeated {
        let exp_r = gen_exp_equality(&name_repeated, name_rename, &dim.typ);
        exp = note_phrase! {
            node: ast::ExpKind::Bin(
                ast::BinOp::Bool(prim::bool::BinOp::And),
                ast::OpTyp::Bool,
                Box::new(exp),
                Box::new(exp_r),
            ),
            note: ast::TypKind::Bool,
            span: span,
        };
    }
    let prem = phrase! {
        node: al::ast::PremKind::If(al::ast::IfPrem { exp }),
        span: span,
    };

    // Iterate over the name's own dimension and the enclosing iterations
    let mut iterations = dim.iters.clone();
    iterations.extend(iter_ctx.iters());
    let mut iter_ctx_side = ICtx::from_iterations(
        iterations
            .into_iter()
            .map(|iter| Iteration { iter, vars_bound: vec![], vars_bind: vec![] })
            .collect(),
    );
    let venv = std::iter::once(&name_repeated)
        .chain(names_rename)
        .map(|name| (name.clone(), Dim::new(dim.typ.clone(), vec![])))
        .collect::<VEnv>();
    iter_ctx_side.add_vars_bound(venv);
    Some(AnalyzedPrem {
        prem_al: iter_ctx_side.iterate_prem(prem),
        origin: Origin { name_bound, name_repeated },
    })
}

/// Builds equality checks for repeated binders.
///
/// With `syntax unit = UNIT` and `x : unit`,
/// `(x, x)` becomes `(x, x')` without an `if x = x'` check.
/// With `x : nat`, the same renaming still requires the equality.
/// Bindings with their own or enclosing iterations retain their checks.
pub fn generate_side_conditions(
    ctx: &Context,
    iter_ctx: &ICtx,
    renv: &RenameEnv,
) -> Result<Vec<AnalyzedPrem>, AlgoError> {
    let mut prems_analyzed = Vec::new();
    // A single occurrence needs no equality or cardinality query
    for (name, names_rename) in renv.iter() {
        if names_rename.len() < 2 {
            continue;
        }
        let Some(dim) = renv.dimension(name) else {
            continue;
        };
        // Equalities of singleton values are tautological outside iterations
        if dim.iters.is_empty()
            && iter_ctx.as_slice().is_empty()
            && cardinality(&ctx.tdenv, &dim.typ).map_err(error::typ::type_operation_invalid)?
                == Cardinality::One
        {
            continue;
        }
        // Preserve the equality and its provenance for all other bindings
        if let Some(prem_analyzed) = generate_side_condition(iter_ctx, dim, name, names_rename) {
            prems_analyzed.push(prem_analyzed);
        }
    }
    Ok(prems_analyzed)
}
