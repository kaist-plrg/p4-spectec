//! Resolve IL syntax to slots and interned mixops
//!
//! The `Prepare` implementations rebuild source nodes as prepared syntax.
//! Iterations register the outer variable `x*` for every iterated `x`,
//! so evaluation can find its slot,
//! and choose how they run by what the expression is prepared for:
//! `(a, b)*` joins when evaluated and splits when assigned.
//! Type definitions prepare their mixops without allocating frame slots.
//! Subtype tests compute their runtime checks here,
//! against source type definitions.

use crate::lang::{
    common::Name,
    data::{
        frame::FrameLayout,
        notation::{self, MixopArena, flat, tree},
        var::{NameSlot, Var, VarSlot},
    },
};

use crate::lang::il::{ast as source, prepared::*};

use crate::runtime::{envs::elab::TDEnv, ops::typ::optimize_sub_typ};

use crate::interp::shared::util::find_slot_of_exp;

use super::{Prepare, mixop, zipper};

// - Preparation context

/// Records IL slots and interned mixops.
pub struct PrepareContext<'a> {
    /// The specification's notation arena.
    pub arena_mixop: &'a mut MixopArena,
    /// Source type definitions, with the callable's type parameters.
    pub tdenv: &'a TDEnv,
    /// The callable's frame layout.
    pub layout: &'a mut FrameLayout,
    /// What the iterations of the expression being prepared run for.
    pub exp_iter_for: ExpIterFor,
}

/// Which interpreter function a prepared `ExpIter` runs for.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ExpIterFor {
    /// `eval_exp`: `f((a, b)*)` joins `a*` and `b*`.
    Eval,
    /// `assign_exp`: `let (a, b)* = xs` splits `xs`.
    Assign,
}

impl PrepareContext<'_> {
    /// Prepares the outer variable of every iterated variable and records it there.
    fn prepare_outer_vars(&mut self, vars: &mut [VarSlot], iter: Iter) {
        for var in vars {
            let mut var_outer = var.var.as_ref().clone();
            var_outer.iters.push(iter);
            var.set_outer(self.layout.resolve_var(var_outer));
        }
    }
}

// - Names

impl Prepare<PrepareContext<'_>> for Name {
    type Output = NameSlot;

    fn prepare(self, ctx: &mut PrepareContext<'_>) -> Self::Output {
        ctx.layout.resolve_var_name(self)
    }
}

impl Prepare<PrepareContext<'_>> for Var {
    type Output = VarSlot;

    fn prepare(self, ctx: &mut PrepareContext<'_>) -> Self::Output {
        ctx.layout.resolve_var(self)
    }
}

// - Type definitions

impl Prepare<mixop::PrepareContext> for source::DefTypKind {
    type Output = DefTypKind;

    fn prepare(self, arena_mixop: &mut mixop::PrepareContext) -> Self::Output {
        match self {
            source::DefTypKind::Plain(typ) => DefTypKind::Plain(typ),
            source::DefTypKind::Struct(typ_fields) => DefTypKind::Struct(typ_fields),
            source::DefTypKind::Variant(typ_cases) => {
                DefTypKind::Variant(typ_cases.prepare(arena_mixop))
            }
        }
    }
}

impl Prepare<mixop::PrepareContext> for source::TypCase {
    type Output = TypCase;

    fn prepare(self, arena_mixop: &mut mixop::PrepareContext) -> Self::Output {
        let source::TypCase { not_typ, typ_origin, hints } = self;
        let (mixop, typs) = not_typ.node.into_parts();
        let mixop = mixop.prepare(arena_mixop);
        let not_typ_kind = notation::flat::Mixfix::new(arena_mixop, mixop, typs)
            .expect("a notation type fills every position");
        TypCase {
            not_typ: crate::phrase!(node: not_typ_kind, span: not_typ.span),
            typ_origin,
            hints,
        }
    }
}

// - Patterns and subtype checks

impl Prepare<PrepareContext<'_>> for source::Pattern {
    type Output = Pattern;

    fn prepare(self, ctx: &mut PrepareContext<'_>) -> Self::Output {
        match self {
            source::Pattern::Case(mixop) => Pattern::Case(mixop.prepare(ctx.arena_mixop)),
            source::Pattern::List(pattern) => Pattern::List(pattern),
            source::Pattern::Opt(pattern) => Pattern::Opt(pattern),
        }
    }
}

impl Subcheck {
    /// Computes the runtime check that a `typ_source` value has `typ_target`.
    pub(crate) fn prepare(
        ctx: &mut PrepareContext<'_>,
        typ_source: &Typ,
        typ_target: &Typ,
    ) -> Self {
        optimize_sub_typ(ctx.arena_mixop, ctx.tdenv, typ_source, typ_target)
            .expect("elaboration accepted the subtype test")
    }
}

// - Expressions

impl Prepare<PrepareContext<'_>> for source::ExpKind {
    type Output = ExpKind;

    fn prepare(self, ctx: &mut PrepareContext<'_>) -> Self::Output {
        match self {
            source::ExpKind::Bool(value_inner) => ExpKind::Bool(value_inner),
            source::ExpKind::Num(num_inner) => ExpKind::Num(num_inner),
            source::ExpKind::Text(text_inner) => ExpKind::Text(text_inner),
            source::ExpKind::Name(name_inner) => ExpKind::Name(name_inner.prepare(ctx)),
            source::ExpKind::Un(op_inner, typ_op_inner, exp_inner) => {
                ExpKind::Un(op_inner, typ_op_inner, exp_inner.prepare(ctx))
            }
            source::ExpKind::Bin(op, typ_op, exp_l, exp_r) => {
                ExpKind::Bin(op, typ_op, exp_l.prepare(ctx), exp_r.prepare(ctx))
            }
            source::ExpKind::Cmp(op, typ_op, exp_l, exp_r) => {
                ExpKind::Cmp(op, typ_op, exp_l.prepare(ctx), exp_r.prepare(ctx))
            }
            source::ExpKind::UpCast(typ_inner, exp_inner) => {
                ExpKind::UpCast(typ_inner, exp_inner.prepare(ctx))
            }
            source::ExpKind::DownCast(typ_inner, exp_inner) => {
                ExpKind::DownCast(typ_inner, exp_inner.prepare(ctx))
            }
            source::ExpKind::Sub(exp_inner, typ_inner) => {
                // The check starts from the tested expression's type
                let typ_source =
                    crate::phrase!(node: exp_inner.note.as_ref().clone(), span: exp_inner.span);
                let subcheck = Subcheck::prepare(ctx, &typ_source, &typ_inner);
                ExpKind::Sub(exp_inner.prepare(ctx), Box::new(subcheck))
            }
            source::ExpKind::Match(exp_inner, pattern_inner) => {
                ExpKind::Match(exp_inner.prepare(ctx), pattern_inner.prepare(ctx))
            }
            source::ExpKind::Tuple(exps_inner) => ExpKind::Tuple(exps_inner.prepare(ctx)),
            source::ExpKind::Case(not_exp_inner) => ExpKind::Case(not_exp_inner.prepare(ctx)),
            source::ExpKind::Str(exp_fields_inner) => ExpKind::Str(exp_fields_inner.prepare(ctx)),
            source::ExpKind::Opt(exp_opt_inner) => ExpKind::Opt(exp_opt_inner.prepare(ctx)),
            source::ExpKind::List(exps_inner) => ExpKind::List(exps_inner.prepare(ctx)),
            source::ExpKind::Cons(exp_head, exp_tail) => {
                ExpKind::Cons(exp_head.prepare(ctx), exp_tail.prepare(ctx))
            }
            source::ExpKind::Cat(exp_l, exp_r) => {
                ExpKind::Cat(exp_l.prepare(ctx), exp_r.prepare(ctx))
            }
            source::ExpKind::Mem(exp_elem, exp_list) => {
                ExpKind::Mem(exp_elem.prepare(ctx), exp_list.prepare(ctx))
            }
            source::ExpKind::Len(exp_inner) => ExpKind::Len(exp_inner.prepare(ctx)),
            source::ExpKind::Dot(exp_inner, atom_inner) => {
                ExpKind::Dot(exp_inner.prepare(ctx), atom_inner)
            }
            source::ExpKind::Idx(exp_base, exp_idx) => {
                ExpKind::Idx(exp_base.prepare(ctx), exp_idx.prepare(ctx))
            }
            source::ExpKind::Slice(exp_base, exp_idx, exp_len) => {
                ExpKind::Slice(exp_base.prepare(ctx), exp_idx.prepare(ctx), exp_len.prepare(ctx))
            }
            source::ExpKind::Upd(exp_base, path_inner, exp_new) => {
                ExpKind::Upd(exp_base.prepare(ctx), path_inner.prepare(ctx), exp_new.prepare(ctx))
            }
            source::ExpKind::Call(id_inner, targs_inner, args_inner) => {
                ExpKind::Call(id_inner, targs_inner, args_inner.prepare(ctx))
            }
            source::ExpKind::Iter(exp_inner, exp_iter_inner) => {
                let exp_inner = exp_inner.prepare(ctx);
                let exp_iter = ExpIter::prepare(ctx, &exp_inner, exp_iter_inner);
                ExpKind::Iter(exp_inner, exp_iter)
            }
        }
    }
}

impl Prepare<PrepareContext<'_>> for source::ExpField {
    type Output = ExpField;

    fn prepare(self, ctx: &mut PrepareContext<'_>) -> Self::Output {
        ExpField { atom: self.atom, exp: self.exp.prepare(ctx) }
    }
}

impl Prepare<PrepareContext<'_>> for source::ExpIter {
    type Output = source::ExpIter<VarSlot>;

    fn prepare(self, ctx: &mut PrepareContext<'_>) -> Self::Output {
        let source::ExpIter { iter, vars } = self;
        // Prepare `x*` for every iterated `x`
        let mut vars = vars.prepare(ctx);
        ctx.prepare_outer_vars(&mut vars, iter);
        source::ExpIter { iter, vars }
    }
}

impl ExpIter {
    /// Prepares an iteration and chooses how it runs from its prepared body.
    ///
    /// ```text
    /// x*, x**    whole: the body is the iterated variable itself
    /// (b, a)*    join when evaluated, split when assigned
    /// (a + b)*   each: the body computes per element
    /// ```
    pub(crate) fn prepare(
        ctx: &mut PrepareContext<'_>,
        exp_inner: &Exp,
        exp_iter: source::ExpIter,
    ) -> Self {
        let source::ExpIter { iter, vars } = exp_iter.prepare(ctx);
        // The body is the one iterated variable
        if let [var] = vars.as_slice()
            && find_slot_of_exp(exp_inner) == Some(var.slot)
        {
            let var = var.clone();
            return ExpIter::Whole { iter, var };
        }
        match ctx.exp_iter_for {
            // An evaluated constructor over its variables joins them
            ExpIterFor::Eval => match zipper::compose(exp_inner, iter, &vars) {
                Some(comp) => ExpIter::ListJoin { comp, vars },
                None => ExpIter::Each { iter, vars },
            },
            // An assigned pattern that only selects children splits the list
            ExpIterFor::Assign => match zipper::decompose(exp_inner, iter, &vars) {
                Some(decomp) => ExpIter::ListSplit { decomp, vars },
                None => ExpIter::Each { iter, vars },
            },
        }
    }
}

// - Paths

impl Prepare<PrepareContext<'_>> for source::PathKind {
    type Output = PathKind;

    fn prepare(self, ctx: &mut PrepareContext<'_>) -> Self::Output {
        match self {
            source::PathKind::Root => PathKind::Root,
            source::PathKind::Idx(path_base, exp_idx) => {
                PathKind::Idx(path_base.prepare(ctx), exp_idx.prepare(ctx))
            }
            source::PathKind::Slice(path_base, exp_idx, exp_len) => {
                PathKind::Slice(path_base.prepare(ctx), exp_idx.prepare(ctx), exp_len.prepare(ctx))
            }
            source::PathKind::Dot(path_inner, atom_inner) => {
                PathKind::Dot(path_inner.prepare(ctx), atom_inner)
            }
        }
    }
}

// - Arguments

impl Prepare<PrepareContext<'_>> for source::ArgKind {
    type Output = ArgKind;

    fn prepare(self, ctx: &mut PrepareContext<'_>) -> Self::Output {
        match self {
            source::ArgKind::Exp(exp_inner) => ArgKind::Exp(exp_inner.prepare(ctx)),
            source::ArgKind::Def(id_inner) => ArgKind::Def(id_inner),
        }
    }
}

// - Premises

impl Prepare<PrepareContext<'_>> for source::PremIter {
    type Output = PremIter;

    fn prepare(self, ctx: &mut PrepareContext<'_>) -> Self::Output {
        // Prepare the outer variables of the bound and binding variables
        let mut vars_bound = self.vars_bound.prepare(ctx);
        let mut vars_bind = self.vars_bind.prepare(ctx);
        ctx.prepare_outer_vars(&mut vars_bound, self.iter);
        ctx.prepare_outer_vars(&mut vars_bind, self.iter);
        PremIter { iter: self.iter, vars_bound, vars_bind }
    }
}

// - Notation

impl<'a, T: Prepare<PrepareContext<'a>>> Prepare<PrepareContext<'a>> for tree::Mixfix<T> {
    type Output = flat::Mixfix<T::Output>;

    fn prepare(self, ctx: &mut PrepareContext<'a>) -> Self::Output {
        let (mixop, args) = self.into_parts();
        let mixop = mixop.prepare(ctx.arena_mixop);
        let args = args.prepare(ctx);
        notation::flat::Mixfix::new(ctx.arena_mixop, mixop, args)
            .expect("a mixfix fills every position")
    }
}

// - Conclusions

impl FuncReturn {
    /// Prepares a returned expression; in tail position, a call becomes a tail call.
    pub fn prepare(exp: source::Exp, ctx: &mut PrepareContext<'_>, tail: bool) -> Self {
        let exp = exp.prepare(ctx);
        match exp.node {
            // Only a call can be made in place of the function
            ExpKind::Call(name, targs, args) if tail => {
                FuncReturn::Tail(TailFunc { name, targs, args })
            }
            // Any other expression, or one not in tail position, is returned as its value
            node => FuncReturn::Value(Exp { node, ..exp }),
        }
    }
}
