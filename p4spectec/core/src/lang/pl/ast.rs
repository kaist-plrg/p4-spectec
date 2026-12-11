//! Prose language model
//!
//! Types, values, operators, and patterns are re-exported from SL.
//! Expressions, instructions, and definitions carry prose hints.
//! Instructions that evaluate expressions, and case arms,
//! carry an optional `Fallthrough` field
//! saying where control goes when a call in them has no result.
//! Instructions are generic over a `Tier`, the instruction kind it alone has:
//! `DispatchInstr` selects a rule group, `GroupInstr` runs its body.
//! The stage parameter `P` (`stage::Stage`) resolves identifiers,
//! variables, and mixops for the interpreter, and selects the expressions:
//! PL expressions with prose hints in source syntax,
//! IL's prepared expressions in prepared syntax.

use std::rc::Rc;

use crate::lang::{
    common::source::{NotePhrase, Phrase},
    data::notation::Mixfix,
};

use crate::lang::{il, sl};

use crate::lang::pl::annot;

pub use super::stage::{Source, Stage};

// Numbers

pub type Num = sl::ast::Num;

// Texts

pub type Text = sl::ast::Text;

// Identifiers

pub type ModId = sl::ast::ModId;
pub type Id = sl::ast::Id;
pub type QId = sl::ast::QId;
pub type Name = sl::ast::Name;

// Atoms

pub type Atom = sl::ast::Atom;

// Mixfix operators

pub type Mixop = sl::ast::Mixop;

// Iterators

pub type Iter = sl::ast::Iter;

// Variables

pub type Var = sl::ast::Var;
pub type VarDecl = sl::ast::VarDecl;

// Types

pub type Typ = sl::ast::Typ;
pub type TypKind = sl::ast::TypKind;
pub type NotTyp = sl::ast::NotTyp;
pub type NotTypKind = sl::ast::NotTypKind;
pub type DefTyp = sl::ast::DefTyp;
pub type DefTypKind = sl::ast::DefTypKind;
pub type TypField = sl::ast::TypField;
pub type TypCase = sl::ast::TypCase;

// Values

pub type Value = sl::ast::Value;

// Operators

pub type UnOp = sl::ast::UnOp;
pub type BinOp = sl::ast::BinOp;
pub type CmpOp = sl::ast::CmpOp;
pub type OpTyp = sl::ast::OpTyp;

// Expressions

/// A typed expression before annotation, sharing its SL type.
pub type ExpNode = NotePhrase<ExpKind, Rc<TypKind>>;
/// A typed expression with prose hints.
pub type Exp = annot::Annotated<ExpNode>;
#[derive(Clone, Debug, PartialEq)]
/// The forms of an expression, as in SL.
pub enum ExpKind {
    Bool(bool),
    Num(Num),
    Text(Text),
    Name(Name),
    Un(UnOp, OpTyp, Box<Exp>),
    Bin(BinOp, OpTyp, Box<Exp>, Box<Exp>),
    Cmp(CmpOp, OpTyp, Box<Exp>, Box<Exp>),
    UpCast(Typ, Box<Exp>),
    DownCast(Typ, Box<Exp>),
    Sub(Box<Exp>, Typ),
    Match(Box<Exp>, Pattern),
    Tuple(Vec<Exp>),
    Case(Box<NotExp>),
    Str(Vec<(Atom, Exp)>),
    Opt(Option<Box<Exp>>),
    List(Vec<Exp>),
    Cons(Box<Exp>, Box<Exp>),
    Cat(Box<Exp>, Box<Exp>),
    Mem(Box<Exp>, Box<Exp>),
    Len(Box<Exp>),
    Dot(Box<Exp>, Atom),
    Idx(Box<Exp>, Box<Exp>),
    Slice(Box<Exp>, Box<Exp>, Box<Exp>),
    Upd(Box<Exp>, Box<Path>, Box<Exp>),
    Call(Name, Vec<Targ>, Vec<Arg>),
    Iter(Box<Exp>, ExpIter),
}
/// A notation expression: a mixfix skeleton with expressions as arguments.
pub type NotExp<P = Source> = Mixfix<<P as il::stage::Stage>::Mixop, <P as Stage>::Exp>;
pub type ExpIter<V = Var> = sl::ast::ExpIter<V>;

// Patterns

pub type Pattern<P = Source> = sl::ast::Pattern<P>;

// Path

/// A typed path into a value, for updates, sharing its SL type.
pub type Path = NotePhrase<PathKind, Rc<TypKind>>;
#[derive(Clone, Debug, PartialEq)]
/// The steps of a path, from the root outward.
pub enum PathKind {
    Root,
    Idx(Box<Path>, Box<Exp>),
    Slice(Box<Path>, Box<Exp>, Box<Exp>),
    Dot(Box<Path>, Atom),
}

// Type parameters

pub type TParam = sl::ast::TParam;

// Parameters

/// A function parameter with its span.
pub type Param<P = Source> = Phrase<ParamKind<P>>;
#[derive(Clone, Debug, PartialEq)]
/// A parameter: a typed pattern, or a function with its own signature.
pub enum ParamKind<P: Stage = Source> {
    Exp(Typ, Box<P::Exp>),
    Def(Id, Vec<TParam>, Vec<Param<P>>, Typ),
}

// Type arguments

pub type Targ = sl::ast::Targ;

// Arguments

/// A call argument with its span.
pub type Arg = Phrase<ArgKind>;
#[derive(Clone, Debug, PartialEq)]
/// An argument: a value expression or a function name.
pub enum ArgKind {
    Exp(Box<Exp>),
    Def(Name),
}

// Dangling

pub type Dangle = sl::ast::Dangle;

// Falling through

#[derive(Clone, Debug, PartialEq)]
/// Where control goes when an instruction fails and no following instruction recovers.
pub enum Fallthrough {
    /// To the named rule group.
    Group(Id),
    /// To the next alternative.
    Next,
    /// To the otherwise block.
    Else,
    /// Nowhere: evaluation fails.
    Fail,
}

// Holding conditions

#[derive(Clone, Debug, PartialEq)]
/// Which branches a hold instruction has: both, or one that may dangle.
pub enum HoldCase<Tier, P: Stage = Source> {
    /// The holds branch, then the does-not-hold branch.
    Both(Block<Tier, P>, Block<Tier, P>),
    /// Only the holds branch.
    Hold(Block<Tier, P>, Dangle),
    /// Only the does-not-hold branch.
    NotHold(Block<Tier, P>, Dangle),
}

// Case analysis

pub type Totality = sl::ast::Totality;

#[derive(Clone, Debug, PartialEq)]
/// One arm of a case analysis: a guard and its block.
pub struct Case<Tier, P: Stage = Source> {
    pub guard: Guard<P>,
    pub block: Block<Tier, P>,
    /// Where control goes when testing this arm fails.
    pub fallthrough: Option<Fallthrough>,
}

#[derive(Clone, Debug, PartialEq)]
/// A case test with an optional binding encoded by its guard kind.
pub enum Guard<P: Stage = Source> {
    /// The scrutinee is this boolean.
    Bool(bool),
    /// The scrutinee compares so with the expression.
    Cmp(CmpOp, OpTyp, P::Exp),
    /// The scrutinee has the type.
    Sub(P::SubTarget),
    /// The scrutinee has the type and binds the expression.
    LetSub(P::SubBind, P::Exp),
    /// The scrutinee matches the pattern.
    Match(Pattern<P>),
    /// The scrutinee matches the pattern and binds the expression.
    LetMatch(Pattern<P>, P::Exp),
    /// The scrutinee is an element of the list.
    Mem(P::Exp),
}

// Instructions

/// An instruction before annotation.
pub type InstrNode<Tier, P = Source> = NotePhrase<InstrKind<Tier, P>, ()>;
/// An instruction with prose hints.
pub type Instr<Tier, P = Source> = annot::Annotated<InstrNode<Tier, P>>;

#[derive(Clone, Debug, PartialEq)]
/// The control flow shared by both tiers, plus the tier's own instruction.
pub enum InstrKind<Tier, P: Stage = Source> {
    /// Run the block if a condition holds.
    If(IfInstr<Tier, P>),
    /// Test a subtype, bind the value, then run the block.
    IfLetSub(IfLetSubInstr<Tier, P>),
    /// Test a pattern, bind the value, then run the block.
    IfLetMatch(IfLetMatchInstr<Tier, P>),
    /// Require a condition when no continuation can recover from its failure.
    Check(CheckInstr<Tier, P>),
    /// Require a pattern, bind the value, then continue with the block.
    CheckLetMatch(CheckLetMatchInstr<Tier, P>),
    /// Run a branch by whether a relation applies.
    Hold(HoldInstr<Tier, P>),
    /// Run the first arm whose guard accepts.
    Case(CaseInstr<Tier, P>),
    /// Bind a pattern.
    Let(LetInstr<P>),
    /// Shorthand: bind a list by mapping one expression over an iteration.
    LetEach(LetEachInstr<P>),
    /// Print an expression.
    Debug(DebugInstr<P>),
    /// Shorthand: bind several fields of one value at once.
    Destruct(DestructInstr<P>),
    /// Shorthand: bind lists by destructuring one value per element of an iteration.
    DestructEach(DestructEachInstr<P>),
    /// The tier's own instruction.
    Tier(TierInstr<Tier>),
}

#[derive(Clone, Debug, PartialEq)]
/// Run the block when the condition holds under its iterations.
pub struct IfInstr<Tier, P: Stage = Source> {
    pub exp: P::Exp,
    pub iter_exps: Vec<ExpIter<P::Var>>,
    pub block: Block<Tier, P>,
    pub dangle: Dangle,
    /// Where control goes when a call in the condition has no result.
    pub fallthrough: Option<Fallthrough>,
}
#[derive(Clone, Debug, PartialEq)]
/// Bind a value with the required subtype and run the block.
pub struct IfLetSubInstr<Tier, P: Stage = Source> {
    pub target: P::SubBind,
    pub exp_l: P::Exp,
    pub exp_r: P::Exp,
    pub block: Block<Tier, P>,
    pub dangle: Dangle,
    /// Where control goes when a call in `exp_r` has no result.
    pub fallthrough: Option<Fallthrough>,
}
#[derive(Clone, Debug, PartialEq)]
/// Bind a value matching the pattern and run the block.
pub struct IfLetMatchInstr<Tier, P: Stage = Source> {
    pub pattern: Pattern<P>,
    pub exp_l: P::Exp,
    pub exp_r: P::Exp,
    pub block: Block<Tier, P>,
    pub dangle: Dangle,
    /// Where control goes when a call in `exp_r` has no result.
    pub fallthrough: Option<Fallthrough>,
}
#[derive(Clone, Debug, PartialEq)]
/// Bind a value required to match the pattern and continue with the block.
pub struct CheckLetMatchInstr<Tier, P: Stage = Source> {
    pub pattern: Pattern<P>,
    pub exp_l: P::Exp,
    pub exp_r: P::Exp,
    pub block: Block<Tier, P>,
    /// Where control goes when a call in `exp_r` has no result.
    pub fallthrough: Option<Fallthrough>,
}
#[derive(Clone, Debug, PartialEq)]
/// A condition required to reach the conclusion, with bindings scoped to its block.
pub struct CheckInstr<Tier, P: Stage = Source> {
    pub exp: P::Exp,
    pub iter_exps: Vec<ExpIter<P::Var>>,
    pub block: Block<Tier, P>,
    /// Where control goes when a call in the condition has no result.
    pub fallthrough: Option<Fallthrough>,
}
#[derive(Clone, Debug, PartialEq)]
/// Run a branch by whether the relation applies under its iterations.
pub struct HoldInstr<Tier, P: Stage = Source> {
    pub qid: QId,
    pub not_exp: NotExp<P>,
    pub iter_exps: Vec<ExpIter<P::Var>>,
    pub hold_case: HoldCase<Tier, P>,
    /// Where control goes when a call in the relation's arguments has no result.
    pub fallthrough: Option<Fallthrough>,
}
#[derive(Clone, Debug, PartialEq)]
/// Case analysis on an expression.
pub struct CaseInstr<Tier, P: Stage = Source> {
    pub exp: P::Exp,
    pub cases: Vec<Case<Tier, P>>,
    pub dangle: Dangle,
    pub totality: Totality,
    /// Where control goes when a call in the scrutinee has no result.
    pub fallthrough: Option<Fallthrough>,
}
#[derive(Clone, Debug, PartialEq)]
/// Bind `exp_l` to `exp_r` under the iterations.
pub struct LetInstr<P: Stage = Source> {
    pub exp_l: P::Exp,
    pub exp_r: P::Exp,
    pub iter_instrs: Vec<InstrIter<P::Var>>,
    /// Where control goes when a call in `exp_r` has no result.
    pub fallthrough: Option<Fallthrough>,
}
#[derive(Clone, Debug, PartialEq)]
/// Bind `var` to `exp_r` once per element, collecting `var` one dimension up.
pub struct LetEachInstr<P: Stage = Source> {
    pub var: P::Var,
    pub exp_r: P::Exp,
    pub iter: EachIter<P::Var>,
    /// Where control goes when a call in `exp_r` has no result.
    pub fallthrough: Option<Fallthrough>,
}
#[derive(Clone, Debug, PartialEq)]
/// Print the expression.
pub struct DebugInstr<P: Stage = Source> {
    pub exp: P::Exp,
    /// Where control goes when a call in `exp` has no result.
    pub fallthrough: Option<Fallthrough>,
}
#[derive(Clone, Debug, PartialEq)]
/// Bind each field expression, named when shown, from `exp`.
pub struct DestructInstr<P: Stage = Source> {
    pub bindings: Vec<(Option<String>, P::Exp)>,
    pub exp: P::Exp,
    /// Where control goes when a call in `exp` has no result.
    pub fallthrough: Option<Fallthrough>,
}
#[derive(Clone, Debug, PartialEq)]
/// Bind each field variable, named when shown, from `exp` once per element,
/// collecting the variables one dimension up.
pub struct DestructEachInstr<P: Stage = Source> {
    pub fields: Vec<(Option<String>, P::Var)>,
    pub exp: P::Exp,
    pub iter: EachIter<P::Var>,
    /// Where control goes when a call in `exp` has no result.
    pub fallthrough: Option<Fallthrough>,
}
#[derive(Clone, Debug, PartialEq)]
/// The tier-specific instruction.
pub struct TierInstr<Tier> {
    pub tier: Tier,
}

/// Instructions run in order.
#[derive(Clone, Debug, PartialEq)]
pub struct Block<Tier, P: Stage = Source> {
    pub instrs: Vec<Instr<Tier, P>>,
}
pub type InstrIter<V = Var> = sl::ast::InstrIter<V>;
#[derive(Clone, Debug, PartialEq)]
/// An iteration reading `vars_bound` once per element; its instruction names the outputs.
pub struct EachIter<V = Var> {
    pub iter: Iter,
    pub vars_bound: Vec<V>,
}

// Relations

pub type RelSignature = sl::ast::RelSignature;

// Group-body tier

#[derive(Clone, Debug, PartialEq)]
/// Instructions of a rule group's body.
pub enum GroupInstr<P: Stage = Source> {
    /// Conclude the relation with outputs.
    Result(P::ResultInstr),
    /// Conclude the function with a value.
    Return(P::ReturnInstr),
    /// Call a relation and bind its outputs.
    Rule(P::RuleInstr),
    /// Try the arms in order until one concludes.
    Backtrack(BacktrackInstr<P>),
}

#[derive(Clone, Debug, PartialEq)]
/// The relation's outputs.
pub struct ResultInstr<P: Stage = Source> {
    pub rel_signature: RelSignature,
    pub exps_output: Vec<P::Exp>,
    /// Where control goes when a call in the outputs has no result.
    pub fallthrough: Option<Fallthrough>,
}
#[derive(Clone, Debug, PartialEq)]
/// The function's result.
pub struct ReturnInstr<P: Stage = Source> {
    pub exp: P::Exp,
    /// Where control goes when a call in `exp` has no result.
    pub fallthrough: Option<Fallthrough>,
}
#[derive(Clone, Debug, PartialEq)]
/// A relation call under its iterations; the hint marks the input arguments.
pub struct RuleInstr<P: Stage = Source> {
    pub qid: QId,
    pub not_exp: NotExp<P>,
    pub input_hint: crate::lang::hints::input::InputHint,
    pub iter_instrs: Vec<InstrIter<P::Var>>,
    /// Where control goes when the relation does not apply.
    pub fallthrough: Option<Fallthrough>,
}
#[derive(Clone, Debug, PartialEq)]
/// Alternative blocks; the first that concludes wins.
pub struct BacktrackInstr<P: Stage = Source> {
    pub blocks: Vec<GroupBlock<P>>,
}

/// A block of the group-body tier.
pub type GroupBlock<P = Source> = Block<GroupInstr<P>, P>;

// Dispatch tier

#[derive(Clone, Debug, PartialEq)]
#[allow(clippy::large_enum_variant)]
/// Instructions of a relation's dispatch: which group runs.
pub enum DispatchInstr<P: Stage = Source> {
    /// Match the inputs against a rule group and run its body.
    Group(RuleGroupInstr<P>),
    /// Try alternative dispatch blocks in order.
    Route(RouteInstr<P>),
}

#[derive(Clone, Debug, PartialEq)]
/// One rule group: its relation, name, input patterns, and body.
pub struct RuleGroupInstr<P: Stage = Source> {
    pub qid_rel: QId,
    pub id_group: Id,
    pub rel_signature: RelSignature,
    pub exps_input: Vec<P::Exp>,
    pub block: GroupBlock<P>,
}
#[derive(Clone, Debug, PartialEq)]
/// Alternative dispatch blocks; the first that concludes wins.
pub struct RouteInstr<P: Stage = Source> {
    pub blocks: Vec<DispatchBlock<P>>,
}

/// A block of the dispatch tier.
pub type DispatchBlock<P = Source> = Block<DispatchInstr<P>, P>;

// Type definitions

#[derive(Clone, Debug, PartialEq)]
/// A type definition: extern or defined.
pub enum TypDef {
    /// `extern syntax id hint*`
    Extern(ExternTyp),
    /// `syntax id <` list(tparam, `,`) `> : typ hint*`
    Defined(Box<DefinedTyp>),
}

#[derive(Clone, Debug, PartialEq)]
/// A type defined outside the specification.
pub struct ExternTyp {
    pub qid: QId,
}

#[derive(Clone, Debug, PartialEq)]
/// A type with parameters and a body.
pub struct DefinedTyp {
    pub qid: QId,
    pub tparams: Vec<TParam>,
    pub def_typ: DefTyp,
}

// Meta-variables

#[derive(Clone, Debug, PartialEq)]
/// A meta-variable naming a type.
pub struct VarDef {
    pub qid: QId,
    pub typ: Typ,
}

// Relations

#[derive(Clone, Debug, PartialEq)]
/// A relation definition: extern or defined.
pub enum RelDef<P: Stage = Source> {
    /// `extern relation id : not_typ hint(input %int*) hint*`
    Extern(ExternRel<P>),
    /// `relation id : not_typ hint(input %int*) rulegroup* hint*`
    Defined(P::Framed<DefinedRel<P>>),
}

#[derive(Clone, Debug, PartialEq)]
/// A relation provided by the host.
pub struct ExternRel<P: Stage = Source> {
    pub qid: QId,
    pub rel_signature: RelSignature,
    pub exps_input: Vec<P::Exp>,
}

#[derive(Clone, Debug, PartialEq)]
/// A relation as a dispatch block with an optional otherwise block.
pub struct DefinedRel<P: Stage = Source> {
    pub qid: QId,
    pub rel_signature: RelSignature,
    pub exps_input: Vec<P::Exp>,
    /// Variables the relation's rules declare.
    pub vars_local: Vec<VarDecl>,
    pub block: DispatchBlock<P>,
    pub block_else_opt: Option<DispatchBlock<P>>,
}

// Meta-functions

#[derive(Clone, Debug, PartialEq)]
/// A function definition: extern, builtin, table, or defined.
pub enum MetaFuncDef<P: Stage = Source> {
    /// `extern dec id <` list(tparam, `,`) `> list(param, `,`) : typ hint*`
    Extern(ExternFunc<P>),
    /// `builtin dec id <` list(tparam, `,`) `> list(param, `,`) : typ hint*`
    Builtin(BuiltinFunc<P>),
    /// `table dec id list(param, `,`) : typ hint*`
    Table(P::Framed<TableFunc<P>>),
    /// `dec id <` list(tparam, `,`) `> list(param, `,`) : typ clause* hint*`
    Defined(P::Framed<DefinedFunc<P>>),
}

#[derive(Clone, Debug, PartialEq)]
/// A function provided by the host.
pub struct ExternFunc<P: Stage = Source> {
    pub qid: QId,
    pub tparams: Vec<TParam>,
    pub params: Vec<Param<P>>,
    pub typ: Typ,
}

#[derive(Clone, Debug, PartialEq)]
/// A function provided by the interpreter.
pub struct BuiltinFunc<P: Stage = Source> {
    pub qid: QId,
    pub tparams: Vec<TParam>,
    pub params: Vec<Param<P>>,
    pub typ: Typ,
}

#[derive(Clone, Debug, PartialEq)]
/// One row: input patterns, the matched expression, and a group-body block.
pub struct TableRow<P: Stage = Source> {
    pub exps_input: Vec<P::Exp>,
    pub exp: P::Exp,
    pub block: GroupBlock<P>,
}

#[derive(Clone, Debug, PartialEq)]
/// A function defined by table rows.
pub struct TableFunc<P: Stage = Source> {
    pub qid: QId,
    pub params: Vec<Param<P>>,
    pub typ: Typ,
    pub rows: Vec<TableRow<P>>,
}

#[derive(Clone, Debug, PartialEq)]
/// A function as a group-body block with an optional otherwise block.
pub struct DefinedFunc<P: Stage = Source> {
    pub qid: QId,
    pub tparams: Vec<TParam>,
    pub params: Vec<Param<P>>,
    pub typ: Typ,
    /// Variables the function's clauses declare.
    pub vars_local: Vec<VarDecl>,
    pub block: GroupBlock<P>,
    pub block_else_opt: Option<GroupBlock<P>>,
}

// Definitions

/// A definition before annotation.
pub type DefNode<P = Source> = Phrase<DefKind<P>>;
/// A definition with prose hints.
pub type Def<P = Source> = annot::Annotated<DefNode<P>>;

#[derive(Clone, Debug, PartialEq)]
/// The forms of a definition.
pub enum DefKind<P: Stage = Source> {
    Typ(TypDef),
    Var(VarDef),
    Rel(RelDef<P>),
    MetaFunc(MetaFuncDef<P>),
}

// Module

/// One module: `mod A` with the definitions of every file declaring it.
#[derive(Clone, Debug, PartialEq)]
pub struct Module<P: Stage = Source> {
    pub modid: ModId,
    pub defs: Vec<Def<P>>,
}

// Spec<P>

/// A whole specification: its modules, each after the modules it refers to.
pub type Spec<P = Source> = Vec<Module<P>>;
