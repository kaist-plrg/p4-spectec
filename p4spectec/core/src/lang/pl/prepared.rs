//! PL syntax instantiated with execution slots
//!
//! Instructions keep their prose hints and fallible flags,
//! while expressions are IL's prepared expressions,
//! so the shared evaluator runs them as it runs AL and SL ones.

pub use crate::lang::il::prepared::*;

use super::ast as source;

pub use source::{End, RelSignature, TierInstr};

// == Prepared syntax

// - Parameters

pub type Param = source::Param<Prepared>;
pub type ParamKind = source::ParamKind<Prepared>;

// - Holding conditions

pub type HoldCase<Tier> = source::HoldCase<Tier, Prepared>;

// - Case analysis

pub type Guard = source::Guard<Prepared>;
pub type Case<Tier> = source::Case<Tier, Prepared>;

// - Instructions

pub type Instr<Tier> = source::Instr<Tier, Prepared>;
pub type InstrKind<Tier> = source::InstrKind<Tier, Prepared>;
pub type IfInstr<Tier> = source::IfInstr<Tier, Prepared>;
pub type IfLetSubInstr<Tier> = source::IfLetSubInstr<Tier, Prepared>;
pub type IfLetMatchInstr<Tier> = source::IfLetMatchInstr<Tier, Prepared>;
pub type CheckLetMatchInstr<Tier> = source::CheckLetMatchInstr<Tier, Prepared>;
pub type CheckInstr<Tier> = source::CheckInstr<Tier, Prepared>;
pub type HoldInstr<Tier> = source::HoldInstr<Tier, Prepared>;
pub type CaseInstr<Tier> = source::CaseInstr<Tier, Prepared>;
pub type LetInstr = source::LetInstr<Prepared>;
pub type LetEachInstr = source::LetEachInstr<Prepared>;
pub type DebugInstr = source::DebugInstr<Prepared>;
pub type DestructInstr = source::DestructInstr<Prepared>;
pub type DestructEachInstr = source::DestructEachInstr<Prepared>;
pub type InstrIter = PremIter;
pub type EachIter = source::EachIter<Var>;

// - Blocks

pub type Block<Tier> = source::Block<Tier, Prepared>;
pub type GroupBlock = source::GroupBlock<Prepared>;
pub type DispatchBlock = source::DispatchBlock<Prepared>;

// - Group-body tier

pub type GroupInstr = source::GroupInstr<Prepared>;

/// A relation call with input and output positions resolved during preparation.
#[derive(Clone, Debug, PartialEq)]
pub struct RuleInstr {
    pub qid: QId,
    pub exps_input: Vec<Exp>,
    pub exps_output: Vec<Exp>,
    pub iter_instrs: Vec<InstrIter>,
}

// - Conclusions

/// A prepared result and whether a call in it may have no result.
#[derive(Clone, Debug, PartialEq)]
pub struct ResultInstr {
    /// The relation's values, or a call made in its place.
    pub conclusion: RelResult,
    pub fallible: bool,
}

/// A prepared return and whether a call in it may have no result.
#[derive(Clone, Debug, PartialEq)]
pub struct ReturnInstr {
    /// The function's value, or a call made in its place.
    pub conclusion: FuncReturn,
    pub fallible: bool,
}

pub type BacktrackInstr = source::BacktrackInstr<Prepared>;

// - Dispatch tier

pub type DispatchInstr = source::DispatchInstr<Prepared>;
pub type RuleGroupInstr = source::RuleGroupInstr<Prepared>;
pub type RouteInstr = source::RouteInstr<Prepared>;

// - Table rows

pub type TableRow = source::TableRow<Prepared>;

// - Relation definitions

pub type RelDef = source::RelDef<Prepared>;
pub type ExternRel = source::ExternRel<Prepared>;
pub type DefinedRel = source::DefinedRel<Prepared>;

// - Meta-function definitions

pub type MetaFuncDef = source::MetaFuncDef<Prepared>;
pub type ExternFunc = source::ExternFunc<Prepared>;
pub type BuiltinFunc = source::BuiltinFunc<Prepared>;
pub type TableFunc = source::TableFunc<Prepared>;
pub type DefinedFunc = source::DefinedFunc<Prepared>;
