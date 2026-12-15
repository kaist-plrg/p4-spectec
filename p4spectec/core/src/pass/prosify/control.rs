//! Normalize singleton cases, classify conditions, and mark fallible steps
//!
//! `classify_spec` turns singleton cases into conditions
//! and tracks what runs when a list ends without concluding
//!
//! For a definition body without an otherwise clause:
//!
//! ```text
//! Try { If p { Return a } }
//! Then, try { If q { Return $f(b) } }
//! ```
//!
//! becomes
//!
//! ```text
//! Try { If p { Return a } }
//! Then, try { Check q { Return ? $f(b) } }
//! ```
//!
//! The condition in the first arm can fail into the next arm
//! The last condition must hold because nothing runs after it
//! Later arms and otherwise clauses also run after a list
//! Other arms of a selected `Case` do not
//!
//! A step whose expression calls a function is marked `fallible`:
//! the call may have no result, which skips the rest of the step's block
//! Each rule-group, relation, and function body
//! ends with an `End` step saying what follows when no step concludes:
//! the next route arm's first group, the otherwise block, or no result
//! A body that always concludes gets no `End` step
//! Table matching blocks are left unchanged

use crate::lang::{
    common::{prim, source::Span},
    pl::ast as pl,
    pl::rule_group,
    traits::has_call::HasCall,
};

// == Continuations

/// What runs when a list ends without concluding.
///
/// Only the last step of a list may nest a block,
/// so a failure inside it reaches the end of the enclosing list too.
#[derive(Clone)]
enum Continuation {
    /// Nothing: the definition has no result.
    Unmatch,
    /// The definition's otherwise block.
    Otherwise,
    /// The next arm of a try.
    TryArm,
    /// The next route arm, which tries this rule group first.
    Group(pl::Id),
}

impl Continuation {
    /// Follows a definition body: its otherwise block, or no result.
    fn after_body(has_else: bool) -> Self {
        if has_else { Continuation::Otherwise } else { Continuation::Unmatch }
    }

    /// Reports whether anything runs after the list.
    fn recovers(&self) -> bool {
        !matches!(self, Continuation::Unmatch)
    }

    /// Says what follows a body whose steps conclude nothing.
    ///
    /// Only definition and rule-group bodies end with an end step,
    /// and an arm after a rule group starts with its own group.
    fn end(&self) -> pl::End {
        match self {
            Continuation::Unmatch => pl::End::Unmatch,
            Continuation::Otherwise => pl::End::Otherwise,
            Continuation::Group(id_group) => pl::End::Group(id_group.clone()),
            Continuation::TryArm => unreachable!("a try arm's body has no end step"),
        }
    }
}

// == Fallible steps

/// Reports whether evaluating syntax may mismatch through a function call.
///
/// Every call counts as partial: a function whose clauses all fail mismatches,
/// and the mismatch abandons the caller's alternative.
/// Only calls mismatch in the PL interpreter,
/// so a step without a call always continues or concludes.
fn may_mismatch<T: HasCall + ?Sized>(syntax: &T) -> bool {
    syntax.has_call()
}

// == Guards

/// Converts a nonbinding guard into a boolean predicate.
fn exp_of_guard(exp_scrut: pl::Exp, guard: pl::Guard) -> pl::Exp {
    let span = exp_scrut.node.span;
    let kind = match guard {
        pl::Guard::Bool(true) => return exp_scrut,
        pl::Guard::Bool(false) => {
            let exp_false = crate::annotated_note_phrase! {
                node: pl::ExpKind::Bool(false), note: pl::TypKind::Bool, span: span,
            };
            pl::ExpKind::Cmp(
                pl::CmpOp::Bool(prim::bool::CmpOp::Eq),
                pl::OpTyp::Bool,
                Box::new(exp_scrut),
                Box::new(exp_false),
            )
        }
        pl::Guard::Cmp(op, op_typ, exp_r) => {
            pl::ExpKind::Cmp(op, op_typ, Box::new(exp_scrut), Box::new(exp_r))
        }
        pl::Guard::Sub(typ) => pl::ExpKind::Sub(Box::new(exp_scrut), typ),
        pl::Guard::Match(pattern) => pl::ExpKind::Match(Box::new(exp_scrut), pattern),
        pl::Guard::LetSub(..) | pl::Guard::LetMatch(..) => {
            unreachable!("conditional bindings are introduced after classification")
        }
        pl::Guard::Mem(exp_list) => pl::ExpKind::Mem(Box::new(exp_scrut), Box::new(exp_list)),
    };
    crate::annotated_note_phrase! { node: kind, note: pl::TypKind::Bool, span: span }
}

// == Instructions

/// Classifies a tier step, marks it fallible,
/// and checks that it ends its block if it nests one.
type ClassifyTier<Tier> = fn(&Continuation, Tier, bool) -> Tier;

fn classify_instr<Tier>(
    cont: &Continuation,
    classify_tier: ClassifyTier<Tier>,
    is_last: bool,
    mut instr: pl::Instr<Tier>,
) -> pl::Instr<Tier> {
    instr.node.node = classify_instr_kind(cont, classify_tier, is_last, instr.node.node);
    instr
}

fn classify_instr_kind<Tier>(
    cont: &Continuation,
    classify_tier: ClassifyTier<Tier>,
    is_last: bool,
    instr_kind: pl::InstrKind<Tier>,
) -> pl::InstrKind<Tier> {
    match instr_kind {
        pl::InstrKind::IfLetSub(_)
        | pl::InstrKind::IfLetMatch(_)
        | pl::InstrKind::CheckLetMatch(_) => {
            unreachable!("conditional bindings are introduced after classification")
        }
        pl::InstrKind::If(instr) => classify_if_instr(cont, classify_tier, instr),
        pl::InstrKind::Check(instr) => classify_check_instr(cont, classify_tier, instr),
        pl::InstrKind::Hold(instr) => classify_hold_instr(cont, classify_tier, instr),
        pl::InstrKind::Case(instr) => classify_case_instr(cont, classify_tier, instr),
        pl::InstrKind::Let(instr) => classify_let_instr(instr),
        pl::InstrKind::LetEach(instr) => classify_let_each_instr(instr),
        pl::InstrKind::Debug(instr) => classify_debug_instr(instr),
        pl::InstrKind::Destruct(instr) => classify_destruct_instr(instr),
        pl::InstrKind::DestructEach(instr) => classify_destruct_each_instr(instr),
        pl::InstrKind::End(_) => unreachable!("end steps are appended after classification"),
        pl::InstrKind::Tier(instr) => classify_tier_instr(cont, classify_tier, is_last, instr),
    }
}

// - If instruction

/// Classifies the body and requires the condition when no continuation remains.
///
/// Only a call in the condition is marked:
/// a failed `If` falls through by the block structure,
/// and a required condition fails the definition, as its keyword says.
fn classify_if_instr<Tier>(
    cont: &Continuation,
    classify_tier: ClassifyTier<Tier>,
    mut instr_if: pl::IfInstr<Tier>,
) -> pl::InstrKind<Tier> {
    instr_if.block = classify_block(cont, classify_tier, instr_if.block);
    instr_if.fallible = may_mismatch(&instr_if.exp);
    // A failed condition continues when anything recovers
    if cont.recovers() {
        return pl::InstrKind::If(instr_if);
    }
    // Otherwise the condition is required and fails the definition
    let pl::IfInstr { exp, iter_exps, block, fallible, .. } = instr_if;
    pl::InstrKind::Check(pl::CheckInstr { exp, iter_exps, block, fallible })
}

// - Check instruction

fn classify_check_instr<Tier>(
    cont: &Continuation,
    classify_tier: ClassifyTier<Tier>,
    mut instr_check: pl::CheckInstr<Tier>,
) -> pl::InstrKind<Tier> {
    instr_check.block = classify_block(cont, classify_tier, instr_check.block);
    instr_check.fallible = may_mismatch(&instr_check.exp);
    pl::InstrKind::Check(instr_check)
}

// - Hold instruction

/// Classifies the branches; a one-sided hold falls through like a condition.
fn classify_hold_instr<Tier>(
    cont: &Continuation,
    classify_tier: ClassifyTier<Tier>,
    mut instr_hold: pl::HoldInstr<Tier>,
) -> pl::InstrKind<Tier> {
    instr_hold.hold_case = classify_hold_case(cont, classify_tier, instr_hold.hold_case);
    // The relation's outcome selects a branch, so only its arguments may mismatch
    instr_hold.fallible = may_mismatch(instr_hold.not_exp.args());
    pl::InstrKind::Hold(instr_hold)
}

fn classify_hold_case<Tier>(
    cont: &Continuation,
    classify_tier: ClassifyTier<Tier>,
    hold_case: pl::HoldCase<Tier>,
) -> pl::HoldCase<Tier> {
    match hold_case {
        pl::HoldCase::Both(block_hold, block_not_hold) => pl::HoldCase::Both(
            classify_block(cont, classify_tier, block_hold),
            classify_block(cont, classify_tier, block_not_hold),
        ),
        pl::HoldCase::Hold(block, dangle) => {
            pl::HoldCase::Hold(classify_block(cont, classify_tier, block), dangle)
        }
        pl::HoldCase::NotHold(block, dangle) => {
            pl::HoldCase::NotHold(classify_block(cont, classify_tier, block), dangle)
        }
    }
}

// - Case instruction

/// Normalizes singleton guards and classifies each selected case body.
///
/// The instruction's flag covers its scrutinee;
/// each arm's flag covers its guard.
/// A partial case whose guards all fail falls through by the block structure.
fn classify_case_instr<Tier>(
    cont: &Continuation,
    classify_tier: ClassifyTier<Tier>,
    mut instr_case: pl::CaseInstr<Tier>,
) -> pl::InstrKind<Tier> {
    // Normalize singleton guards before classifying their body once
    if instr_case.cases.len() == 1 {
        let case = instr_case.cases.pop().expect("singleton case");
        let instr_if = pl::IfInstr {
            exp: exp_of_guard(instr_case.exp, case.guard),
            iter_exps: vec![],
            block: case.block,
            dangle: instr_case.dangle,
            fallible: false,
        };
        return classify_if_instr(cont, classify_tier, instr_if);
    }
    // Case selection commits to its first matching guard
    instr_case.cases = instr_case
        .cases
        .into_iter()
        .map(|case| classify_case(cont, classify_tier, case))
        .collect();
    instr_case.fallible = may_mismatch(&instr_case.exp);
    pl::InstrKind::Case(instr_case)
}

/// Classifies an arm body and marks a call in its guard.
fn classify_case<Tier>(
    cont: &Continuation,
    classify_tier: ClassifyTier<Tier>,
    mut case: pl::Case<Tier>,
) -> pl::Case<Tier> {
    case.block = classify_block(cont, classify_tier, case.block);
    case.fallible = may_mismatch(&case.guard);
    case
}

// - Let instruction

fn classify_let_instr<Tier>(mut instr_let: pl::LetInstr) -> pl::InstrKind<Tier> {
    instr_let.fallible = may_mismatch(&instr_let.exp_r);
    pl::InstrKind::Let(instr_let)
}

// - Let-each instruction

fn classify_let_each_instr<Tier>(mut instr_let_each: pl::LetEachInstr) -> pl::InstrKind<Tier> {
    instr_let_each.fallible = may_mismatch(&instr_let_each.exp_r);
    pl::InstrKind::LetEach(instr_let_each)
}

// - Debug instruction

fn classify_debug_instr<Tier>(mut instr_debug: pl::DebugInstr) -> pl::InstrKind<Tier> {
    instr_debug.fallible = may_mismatch(&instr_debug.exp);
    pl::InstrKind::Debug(instr_debug)
}

// - Destruct instruction

fn classify_destruct_instr<Tier>(mut instr_destruct: pl::DestructInstr) -> pl::InstrKind<Tier> {
    instr_destruct.fallible = may_mismatch(&instr_destruct.exp);
    pl::InstrKind::Destruct(instr_destruct)
}

// - Destruct-each instruction

fn classify_destruct_each_instr<Tier>(
    mut instr_destruct_each: pl::DestructEachInstr,
) -> pl::InstrKind<Tier> {
    instr_destruct_each.fallible = may_mismatch(&instr_destruct_each.exp);
    pl::InstrKind::DestructEach(instr_destruct_each)
}

// - Tier instruction

fn classify_tier_instr<Tier>(
    cont: &Continuation,
    classify_tier: ClassifyTier<Tier>,
    is_last: bool,
    instr_tier: pl::TierInstr<Tier>,
) -> pl::InstrKind<Tier> {
    let tier = classify_tier(cont, instr_tier.tier, is_last);
    pl::InstrKind::Tier(pl::TierInstr { tier })
}

// == Group instructions

fn classify_group_tier(cont: &Continuation, tier: pl::GroupInstr, is_last: bool) -> pl::GroupInstr {
    match tier {
        pl::GroupInstr::Backtrack(instr) => {
            assert!(is_last, "only the last step of a block may nest a block");
            classify_backtrack_instr(cont, instr)
        }
        // A relation premise may not apply, so it is always fallible
        pl::GroupInstr::Rule(instr) => pl::GroupInstr::Rule(instr),
        pl::GroupInstr::Result(mut instr) => {
            instr.fallible = may_mismatch(instr.exps_output.as_slice());
            pl::GroupInstr::Result(instr)
        }
        pl::GroupInstr::Return(mut instr) => {
            instr.fallible = may_mismatch(&instr.exp);
            pl::GroupInstr::Return(instr)
        }
    }
}

// - Backtrack instruction

fn classify_backtrack_instr(
    cont: &Continuation,
    mut instr_backtrack: pl::BacktrackInstr,
) -> pl::GroupInstr {
    // Each arm is followed by the next arm, and the last by `cont`
    let conts_after = instr_backtrack
        .blocks
        .iter()
        .skip(1)
        .map(|_| Continuation::TryArm)
        .chain([cont.clone()])
        .collect();
    instr_backtrack.blocks =
        classify_arms(classify_group_tier, conts_after, instr_backtrack.blocks);
    pl::GroupInstr::Backtrack(instr_backtrack)
}

// == Dispatch instructions

fn classify_dispatch_tier(
    cont: &Continuation,
    tier: pl::DispatchInstr,
    is_last: bool,
) -> pl::DispatchInstr {
    assert!(is_last, "only the last step of a block may nest a block");
    match tier {
        pl::DispatchInstr::Group(instr) => classify_rule_group_instr(cont, instr),
        pl::DispatchInstr::Route(instr) => classify_route_instr(cont, instr),
    }
}

// - Rule group instruction

fn classify_rule_group_instr(
    cont: &Continuation,
    mut instr_group: pl::RuleGroupInstr,
) -> pl::DispatchInstr {
    instr_group.block = classify_group_block(cont, instr_group.block);
    push_end(&mut instr_group.block, cont.end(), may_not_conclude_group);
    pl::DispatchInstr::Group(instr_group)
}

// - Route instruction

fn classify_route_instr(cont: &Continuation, mut instr_route: pl::RouteInstr) -> pl::DispatchInstr {
    // Each arm is followed by the next arm, and the last by `cont`
    let conts_after = instr_route
        .blocks
        .iter()
        .skip(1)
        .map(cont_route_arm)
        .chain([cont.clone()])
        .collect();
    instr_route.blocks = classify_arms(classify_dispatch_tier, conts_after, instr_route.blocks);
    pl::DispatchInstr::Route(instr_route)
}

/// Names a route arm by the rule group it tries first,
/// for the arm before it to continue with.
fn cont_route_arm(block: &pl::DispatchBlock) -> Continuation {
    match rule_group::collect_rule_groups(block).first() {
        Some(rule_group) => Continuation::Group(rule_group.id_group.clone()),
        None => Continuation::TryArm,
    }
}

// == Blocks

fn classify_group_block(cont: &Continuation, block: pl::GroupBlock) -> pl::GroupBlock {
    classify_block(cont, classify_group_tier, block)
}

fn classify_dispatch_block(cont: &Continuation, block: pl::DispatchBlock) -> pl::DispatchBlock {
    classify_block(cont, classify_dispatch_tier, block)
}

/// Classifies each step of a block under the block's continuation.
fn classify_block<Tier>(
    cont: &Continuation,
    classify_tier: ClassifyTier<Tier>,
    block: pl::Block<Tier>,
) -> pl::Block<Tier> {
    let num_instrs = block.instrs.len();
    let instrs = block
        .instrs
        .into_iter()
        .enumerate()
        .map(|(idx, instr)| {
            let is_last = idx + 1 == num_instrs;
            // Skipping to the end of the list after a failed `?` relies on this
            assert!(
                is_last || !has_block(&instr.node.node),
                "only the last step of a block may nest a block"
            );
            classify_instr(cont, classify_tier, is_last, instr)
        })
        .collect();
    pl::Block { instrs }
}

/// Reports whether a shared step nests a block.
///
/// Tier steps are checked by their own classifiers.
fn has_block<Tier>(instr_kind: &pl::InstrKind<Tier>) -> bool {
    match instr_kind {
        pl::InstrKind::If(_)
        | pl::InstrKind::IfLetSub(_)
        | pl::InstrKind::IfLetMatch(_)
        | pl::InstrKind::Check(_)
        | pl::InstrKind::CheckLetMatch(_)
        | pl::InstrKind::Hold(_)
        | pl::InstrKind::Case(_) => true,
        pl::InstrKind::Let(_)
        | pl::InstrKind::LetEach(_)
        | pl::InstrKind::Debug(_)
        | pl::InstrKind::Destruct(_)
        | pl::InstrKind::DestructEach(_)
        | pl::InstrKind::End(_)
        | pl::InstrKind::Tier(_) => false,
    }
}

/// Classifies each arm under what runs after it.
fn classify_arms<Tier>(
    classify_tier: ClassifyTier<Tier>,
    conts_after: Vec<Continuation>,
    blocks: Vec<pl::Block<Tier>>,
) -> Vec<pl::Block<Tier>> {
    blocks
        .into_iter()
        .zip(conts_after)
        .map(|(block, cont_after)| classify_block(&cont_after, classify_tier, block))
        .collect()
}

// == End steps
//
//   Let x be $g(y); Return x       -> always concludes: no end step
//   Let x be ? $f(y); Return x     -> the call may have no result: End
//   If p { Return a }              -> p may not hold: End

/// Appends the end step that says what follows when no step concludes,
/// if running the body can reach it.
fn push_end<Tier>(
    block: &mut pl::Block<Tier>,
    end: pl::End,
    may_not_conclude_tier: fn(&Tier) -> bool,
) {
    if !may_reach_end(block, may_not_conclude_tier) {
        return;
    }
    let instr = crate::annotated_note_phrase! {
        node: pl::InstrKind::End(end), note: (), span: Span::default(),
    };
    block.instrs.push(instr);
}

/// Reports whether running the block may reach its end without concluding.
fn may_reach_end<Tier>(block: &pl::Block<Tier>, may_not_conclude_tier: fn(&Tier) -> bool) -> bool {
    let Some((instr_last, instrs)) = block.instrs.split_last() else {
        return true;
    };
    instrs.iter().any(may_skip_rest) || may_not_conclude(instr_last, may_not_conclude_tier)
}

/// Reports whether a step before the last may skip the rest of its block.
fn may_skip_rest<Tier>(instr: &pl::Instr<Tier>) -> bool {
    match &instr.node.node {
        pl::InstrKind::Let(pl::LetInstr { fallible, .. })
        | pl::InstrKind::LetEach(pl::LetEachInstr { fallible, .. })
        | pl::InstrKind::Debug(pl::DebugInstr { fallible, .. })
        | pl::InstrKind::Destruct(pl::DestructInstr { fallible, .. })
        | pl::InstrKind::DestructEach(pl::DestructEachInstr { fallible, .. }) => *fallible,
        // Conditions may not hold, and relation calls may not apply
        _ => true,
    }
}

/// Reports whether a last step may finish without concluding.
///
/// Only a step that always enters one of its blocks needs a look inside:
/// a condition that does not hold already finishes without concluding.
fn may_not_conclude<Tier>(
    instr: &pl::Instr<Tier>,
    may_not_conclude_tier: fn(&Tier) -> bool,
) -> bool {
    match &instr.node.node {
        // Either branch may finish without concluding
        pl::InstrKind::Hold(pl::HoldInstr {
            hold_case: pl::HoldCase::Both(block_hold, block_not_hold),
            fallible: false,
            ..
        }) => {
            may_reach_end(block_hold, may_not_conclude_tier)
                || may_reach_end(block_not_hold, may_not_conclude_tier)
        }
        // No case may accept, or an accepted case may finish without concluding
        pl::InstrKind::Case(pl::CaseInstr { cases, totality, fallible: false, .. }) => {
            *totality != pl::Totality::Total
                || cases
                    .iter()
                    .any(|case| case.fallible || may_reach_end(&case.block, may_not_conclude_tier))
        }
        pl::InstrKind::Tier(pl::TierInstr { tier }) => may_not_conclude_tier(tier),
        // Other steps can fall through or fail
        _ => true,
    }
}

// - Tier steps

fn may_not_conclude_group(tier: &pl::GroupInstr) -> bool {
    match tier {
        pl::GroupInstr::Result(pl::ResultInstr { fallible, .. })
        | pl::GroupInstr::Return(pl::ReturnInstr { fallible, .. }) => *fallible,
        // A relation call may not apply, and every arm of a try may fail
        pl::GroupInstr::Rule(_) | pl::GroupInstr::Backtrack(_) => true,
    }
}

fn may_not_conclude_dispatch(tier: &pl::DispatchInstr) -> bool {
    match tier {
        pl::DispatchInstr::Group(pl::RuleGroupInstr { block, .. }) => {
            may_reach_end(block, may_not_conclude_group)
        }
        // Every arm may fail
        pl::DispatchInstr::Route(_) => true,
    }
}

// == Relation definitions

fn classify_rel_def(def_rel: pl::RelDef) -> pl::RelDef {
    match def_rel {
        pl::RelDef::Defined(def_rel) => pl::RelDef::Defined(classify_defined_rel_def(def_rel)),
        pl::RelDef::Extern(def_rel) => pl::RelDef::Extern(def_rel),
    }
}

fn classify_defined_rel_def(mut def_rel: pl::DefinedRel) -> pl::DefinedRel {
    let cont = Continuation::after_body(def_rel.block_else_opt.is_some());
    def_rel.block = classify_dispatch_block(&cont, def_rel.block);
    push_end(&mut def_rel.block, cont.end(), may_not_conclude_dispatch);
    def_rel.block_else_opt = def_rel
        .block_else_opt
        .map(|block| classify_dispatch_block(&Continuation::after_body(false), block));
    def_rel
}

// == Meta-function definitions

fn classify_func_def(def_func: pl::MetaFuncDef) -> pl::MetaFuncDef {
    match def_func {
        pl::MetaFuncDef::Defined(def_func) => {
            pl::MetaFuncDef::Defined(classify_defined_func_def(def_func))
        }
        def_func @ (pl::MetaFuncDef::Extern(_)
        | pl::MetaFuncDef::Builtin(_)
        | pl::MetaFuncDef::Table(_)) => def_func,
    }
}

fn classify_defined_func_def(mut def_func: pl::DefinedFunc) -> pl::DefinedFunc {
    let cont = Continuation::after_body(def_func.block_else_opt.is_some());
    def_func.block = classify_group_block(&cont, def_func.block);
    push_end(&mut def_func.block, cont.end(), may_not_conclude_group);
    def_func.block_else_opt = def_func
        .block_else_opt
        .map(|block| classify_group_block(&Continuation::after_body(false), block));
    def_func
}

// == Definitions

fn classify_def(mut def: pl::Def) -> pl::Def {
    def.node.node = classify_def_kind(def.node.node);
    def
}

fn classify_def_kind(def_kind: pl::DefKind) -> pl::DefKind {
    match def_kind {
        pl::DefKind::Rel(def_rel) => pl::DefKind::Rel(classify_rel_def(def_rel)),
        pl::DefKind::MetaFunc(def_func) => pl::DefKind::MetaFunc(classify_func_def(def_func)),
        def_kind @ (pl::DefKind::Typ(_) | pl::DefKind::Var(_)) => def_kind,
    }
}

// == Modules

/// Classifies every definition of one module.
fn classify_module(mut module: pl::Module) -> pl::Module {
    module.defs = module.defs.into_iter().map(classify_def).collect();
    module
}

// == Entry point

/// Classifies canonical definitions before rendering or extracting rule groups.
pub(super) fn classify_spec(spec: pl::Spec) -> pl::Spec {
    spec.into_iter().map(classify_module).collect()
}
