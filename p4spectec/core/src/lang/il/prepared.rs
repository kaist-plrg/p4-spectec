//! IL syntax with resolved slots and interned mixops
//!
//! These aliases instantiate the shared AST with the prepared stage;
//! subtype checks exist only here.
//! AL, SL, and PL reuse these expressions and supporting syntax;
//! preparation operations live under `interp/shared/prepare`.

use crate::lang::data::value::flat::zipper::{Comp, Decomp};

use super::{ast as source, stage::Stage};

pub use super::ast::{
    Atom, BinOp, CmpOp, DefinedTyp, ExternTyp, FuncRef, FuncTyp, Hint, Id, Iter, ListPattern, Num,
    NumOp, OpTyp, OptPattern, Param, ParamKind, QId, TParam, Targ, TargKind, Text, Typ, TypDef,
    TypField, TypKind, TypOrigin, TypOriginKind, TypRef, UnOp, Value, ValueCase, ValueField,
    ValueKind, VarDef,
};
pub use super::stage::Prepared;

// - Variables

/// A variable with its frame slot.
pub type Var = <Prepared as Stage>::Var;

// - Notation

/// An interned notation shape.
pub type Mixop = <Prepared as Stage>::Mixop;

// - Expressions

/// An expression over slot-resolved identifiers.
///
/// Rendering uses `view(arena_mixop)` to obtain [`super::print::ExpRef`].
pub type Exp = source::Exp<Prepared>;
pub type ExpField = source::ExpField<Prepared>;
pub type ExpKind = source::ExpKind<Prepared>;
pub type NotExp = source::NotExp<Prepared>;

// - Iterations

/// The iterations a condition runs under:
/// `-- if (x > 0)*` checks `x > 0` for each element of `x*`.
pub type CondIter = source::ExpIter<Var>;

/// An expression's iteration, and how the interpreter runs it.
#[derive(Clone, Debug, PartialEq)]
pub enum ExpIter {
    /// Evaluates the body or assigns the pattern per element.
    Each { iter: Iter, vars: Vec<Var> },
    /// Reads or binds an iterated variable whole: `x*`, `x**`.
    Whole { iter: Iter, var: Var },
    /// Splits each element of a list into its variables: `(a, b)* <- xs`.
    ListSplit { decomp: Decomp, vars: Vec<Var> },
    /// Joins the variables into each element of a list: `(b, a)*`.
    ListJoin { comp: Comp, vars: Vec<Var> },
}

// - Paths

/// A path over slot-resolved identifiers.
pub type Path = source::Path<Prepared>;
pub type PathKind = source::PathKind<Prepared>;

// - Arguments

/// An argument over slot-resolved identifiers.
pub type Arg = source::Arg<Prepared>;
pub type ArgKind = source::ArgKind<Prepared>;

// - Conclusions

/// How a function concludes: with a value, or with a call made in its place.
#[derive(Clone, Debug, PartialEq)]
pub enum FuncReturn {
    /// Evaluates the expression and returns its value.
    Value(Exp),
    /// Makes the call in place of the current function, under `tco`.
    Tail(TailFunc),
}

/// How a relation concludes: with its output values, or with a call made in its place.
#[derive(Clone, Debug, PartialEq)]
pub enum RelResult {
    /// Evaluates the expressions and concludes with their values.
    Values(Vec<Exp>),
    /// Makes the call in place of the current relation, under `tco`.
    Tail(TailRel),
}

/// A function call made in place of the function that concludes with it.
#[derive(Clone, Debug, PartialEq)]
pub struct TailFunc {
    pub id: FuncRef,
    pub targs: Vec<Targ>,
    pub args: Vec<Arg>,
}

/// A relation call made in place of the relation that concludes with its outputs.
#[derive(Clone, Debug, PartialEq)]
pub struct TailRel {
    pub id: QId,
    pub exps_input: Vec<Exp>,
}

// - Type definitions

/// A notation type over a prepared shape.
pub type NotTyp = source::NotTyp<Prepared>;
pub type NotTypKind = source::NotTypKind<Prepared>;
/// A type definition body whose case notations are shapes.
pub type DefTyp = source::DefTyp<Prepared>;
pub type DefTypKind = source::DefTypKind<Prepared>;
pub type TypCase = source::TypCase<Prepared>;

// - Patterns and subtype checks

/// A pattern over prepared mixops.
pub type Pattern = source::Pattern<Prepared>;

/// The runtime part of a subtype check, after static subtyping is decided.
#[derive(Clone, Debug, PartialEq)]
pub enum Subcheck {
    /// Statically a subtype: nothing to check.
    Skip,
    /// A variant value: its case must be one of these.
    Mixop(Vec<Mixop>),
    /// A tuple: check each component.
    Tuple(Vec<Subcheck>),
    /// An option or list: check each element.
    Iter(Iter, Box<Subcheck>),
    /// Fall back to full membership in this type.
    Recurse(Typ),
}

/// A binding subtype test: the type it casts to, and its runtime check.
#[derive(Clone, Debug, PartialEq)]
pub struct SubBind {
    pub typ: Typ,
    pub subcheck: Subcheck,
}

// - Premises

/// A premise iterator over slot-resolved variables.
pub type PremIter = source::PremIter<Var>;
