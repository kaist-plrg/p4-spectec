//! Normalize singleton cases, classify conditions, and mark fallible steps
//!
//! `classify_spec` turns singleton cases into conditions
//! and walks alternatives backwards, tracking what runs when a list ends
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
//! Later route arms and otherwise clauses also run after a list
//! Other arms of a selected `Case` do not
//!
//! A step whose expression calls a function is marked `fallible`:
//! the call may have no result, which skips the rest of the step's block
//! Each rule-group body, each relation body,
//! and each function body without an otherwise clause
//! ends with an `End` step saying what follows when no step concludes:
//! the next route arm's first group, the otherwise block, or no result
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
/// A step with a nested block ends its list,
/// so a failure inside it reaches the end of the enclosing list too.
#[derive(Clone)]
enum Continuation {
    /// Nothing: the definition has no result.
    NoResult,
    /// A later try arm, or the otherwise block.
    Later,
    /// The next route arm, which tries this rule group first.
    Group(pl::Id),
}

impl Continuation {
    // - Positions

    /// Starts a definition body, followed by its otherwise clause if any.
    fn for_body(has_else: bool) -> Self {
        if has_else { Continuation::Later } else { Continuation::NoResult }
    }

    /// Continues the alternative before one that tries `id_group_first` first.
    fn for_preceding_alt(&self, id_group_first: Option<pl::Id>) -> Self {
        match (id_group_first, self) {
            (Some(id_group), _) => Continuation::Group(id_group),
            (None, Continuation::Group(id_group)) => Continuation::Group(id_group.clone()),
            (None, _) => Continuation::Later,
        }
    }

    /// Enters a rule-group body, whose end line names what follows it.
    fn for_rule_group(&self) -> Self {
        match self {
            Continuation::Group(_) => Continuation::Later,
            cont => cont.clone(),
        }
    }

    // - Failure destinations

    /// Reports whether anything runs after the list.
    fn recovers(&self) -> bool {
        !matches!(self, Continuation::NoResult)
    }

    /// Says what follows a body whose steps conclude nothing.
    fn end(&self) -> pl::End {
        match self {
            Continuation::NoResult => pl::End::NoResult,
            Continuation::Later => pl::End::Otherwise,
            Continuation::Group(id_group) => pl::End::Group(id_group.clone()),
        }
    }
}

/// Appends the end step that says what follows when no step concludes.
fn push_end<Tier>(block: &mut pl::Block<Tier>, end: pl::End) {
    let instr = crate::annotated_note_phrase! {
        node: pl::InstrKind::End(end), note: (), span: Span::default(),
    };
    block.instrs.push(instr);
}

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

/// Classifies a tier instruction and marks it fallible.
type ClassifyTier<Tier> = fn(&Continuation, Tier) -> Tier;

fn classify_instr<Tier: AltTier>(
    cont: &Continuation,
    classify_tier: ClassifyTier<Tier>,
    mut instr: pl::Instr<Tier>,
) -> pl::Instr<Tier> {
    instr.node.node = classify_instr_kind(cont, classify_tier, instr.node.node);
    instr
}

fn classify_instr_kind<Tier: AltTier>(
    cont: &Continuation,
    classify_tier: ClassifyTier<Tier>,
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
        pl::InstrKind::Tier(instr) => classify_tier_instr(cont, classify_tier, instr),
    }
}

// - If instruction

/// Classifies the body and requires the condition when no continuation remains.
///
/// Only a call in the condition is marked:
/// a failed `If` falls through by the block structure,
/// and a required condition fails the definition, as its keyword says.
fn classify_if_instr<Tier: AltTier>(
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

fn classify_check_instr<Tier: AltTier>(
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
fn classify_hold_instr<Tier: AltTier>(
    cont: &Continuation,
    classify_tier: ClassifyTier<Tier>,
    mut instr_hold: pl::HoldInstr<Tier>,
) -> pl::InstrKind<Tier> {
    instr_hold.hold_case = classify_hold_case(cont, classify_tier, instr_hold.hold_case);
    // The relation's outcome selects a branch, so only its arguments may mismatch
    instr_hold.fallible = may_mismatch(instr_hold.not_exp.args());
    pl::InstrKind::Hold(instr_hold)
}

// - Case instruction

/// Normalizes singleton guards and classifies each selected case body.
///
/// The instruction's flag covers its scrutinee;
/// each arm's flag covers its guard.
/// A partial case whose guards all fail falls through by the block structure.
fn classify_case_instr<Tier: AltTier>(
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

fn classify_tier_instr<Tier: AltTier>(
    cont: &Continuation,
    classify_tier: ClassifyTier<Tier>,
    instr_tier: pl::TierInstr<Tier>,
) -> pl::InstrKind<Tier> {
    let tier = classify_tier(cont, instr_tier.tier);
    pl::InstrKind::Tier(pl::TierInstr { tier })
}

// == Holding conditions

fn classify_hold_case<Tier: AltTier>(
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

// == Cases

/// Classifies an arm body and marks a call in its guard.
fn classify_case<Tier: AltTier>(
    cont: &Continuation,
    classify_tier: ClassifyTier<Tier>,
    mut case: pl::Case<Tier>,
) -> pl::Case<Tier> {
    case.block = classify_block(cont, classify_tier, case.block);
    case.fallible = may_mismatch(&case.guard);
    case
}

// == Group instructions

fn classify_group_tier(cont: &Continuation, tier: pl::GroupInstr) -> pl::GroupInstr {
    match tier {
        pl::GroupInstr::Backtrack(instr) => classify_backtrack_instr(cont, instr),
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
    instr_backtrack.blocks = classify_blocks(cont, classify_group_tier, instr_backtrack.blocks);
    pl::GroupInstr::Backtrack(instr_backtrack)
}

// == Dispatch instructions

fn classify_dispatch_tier(cont: &Continuation, tier: pl::DispatchInstr) -> pl::DispatchInstr {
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
    let cont_group = cont.for_rule_group();
    instr_group.block = classify_group_block(&cont_group, instr_group.block);
    push_end(&mut instr_group.block, cont.end());
    pl::DispatchInstr::Group(instr_group)
}

// - Route instruction

fn classify_route_instr(cont: &Continuation, mut instr_route: pl::RouteInstr) -> pl::DispatchInstr {
    instr_route.blocks = classify_blocks(cont, classify_dispatch_tier, instr_route.blocks);
    pl::DispatchInstr::Route(instr_route)
}

// == Blocks

/// Classifies each step of a block under the block's continuation.
fn classify_block<Tier: AltTier>(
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
            // Skipping to the end of the list after a failed `?` relies on this
            assert!(
                idx + 1 == num_instrs || !has_block(&instr),
                "a step with a nested block ends its block"
            );
            classify_instr(cont, classify_tier, instr)
        })
        .collect();
    pl::Block { instrs }
}

/// Reports whether a step nests a block or alternatives.
fn has_block<Tier: AltTier>(instr: &pl::Instr<Tier>) -> bool {
    match &instr.node.node {
        pl::InstrKind::If(_)
        | pl::InstrKind::IfLetSub(_)
        | pl::InstrKind::IfLetMatch(_)
        | pl::InstrKind::Check(_)
        | pl::InstrKind::CheckLetMatch(_)
        | pl::InstrKind::Hold(_)
        | pl::InstrKind::Case(_) => true,
        pl::InstrKind::Tier(pl::TierInstr { tier }) => tier.has_block(),
        pl::InstrKind::Let(_)
        | pl::InstrKind::LetEach(_)
        | pl::InstrKind::Debug(_)
        | pl::InstrKind::Destruct(_)
        | pl::InstrKind::DestructEach(_)
        | pl::InstrKind::End(_) => false,
    }
}

/// Classifies alternatives with all later blocks included in their continuation.
///
/// Every arm but the last falls through to the next one;
/// a mismatch in the last arm ends the alternatives as a failed condition would.
fn classify_blocks<Tier: AltTier>(
    cont: &Continuation,
    classify_tier: ClassifyTier<Tier>,
    blocks: Vec<pl::Block<Tier>>,
) -> Vec<pl::Block<Tier>> {
    // Propagate the availability of later alternatives backwards
    let mut cont = cont.clone();
    let mut blocks_classified: Vec<pl::Block<Tier>> = Vec::with_capacity(blocks.len());
    for block in blocks.into_iter().rev() {
        let block_classified = classify_block(&cont, classify_tier, block);
        cont = cont.for_preceding_alt(Tier::id_group_first(&block_classified));
        blocks_classified.push(block_classified);
    }
    // Preserve alternative selection order
    blocks_classified.reverse();
    blocks_classified
}

/// A tier whose steps may nest blocks, and whose blocks can be alternatives.
trait AltTier: Sized {
    /// Reports whether the step nests a block or alternatives.
    fn has_block(&self) -> bool;

    /// Names the rule group an alternative block tries first, if any.
    fn id_group_first(block: &pl::Block<Self>) -> Option<pl::Id>;
}

impl AltTier for pl::GroupInstr {
    fn has_block(&self) -> bool {
        match self {
            pl::GroupInstr::Backtrack(_) => true,
            pl::GroupInstr::Result(_) | pl::GroupInstr::Return(_) | pl::GroupInstr::Rule(_) => {
                false
            }
        }
    }

    fn id_group_first(_block: &pl::GroupBlock) -> Option<pl::Id> {
        None
    }
}

impl AltTier for pl::DispatchInstr {
    fn has_block(&self) -> bool {
        match self {
            pl::DispatchInstr::Group(_) | pl::DispatchInstr::Route(_) => true,
        }
    }

    fn id_group_first(block: &pl::DispatchBlock) -> Option<pl::Id> {
        rule_group::collect_rule_groups(block)
            .first()
            .map(|rule_group| rule_group.id_group.clone())
    }
}

fn classify_group_block(cont: &Continuation, block: pl::GroupBlock) -> pl::GroupBlock {
    classify_block(cont, classify_group_tier, block)
}

fn classify_dispatch_block(cont: &Continuation, block: pl::DispatchBlock) -> pl::DispatchBlock {
    classify_block(cont, classify_dispatch_tier, block)
}

// == Relation definitions

fn classify_rel_def(def_rel: pl::RelDef) -> pl::RelDef {
    match def_rel {
        pl::RelDef::Defined(def_rel) => pl::RelDef::Defined(classify_defined_rel_def(def_rel)),
        pl::RelDef::Extern(def_rel) => pl::RelDef::Extern(def_rel),
    }
}

fn classify_defined_rel_def(mut def_rel: pl::DefinedRel) -> pl::DefinedRel {
    let cont = Continuation::for_body(def_rel.block_else_opt.is_some());
    def_rel.block = classify_dispatch_block(&cont, def_rel.block);
    push_end(&mut def_rel.block, cont.end());
    def_rel.block_else_opt = def_rel
        .block_else_opt
        .map(|block| classify_dispatch_block(&Continuation::for_body(false), block));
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
    let cont = Continuation::for_body(def_func.block_else_opt.is_some());
    def_func.block = classify_group_block(&cont, def_func.block);
    // An otherwise clause follows the body directly
    if def_func.block_else_opt.is_none() {
        push_end(&mut def_func.block, cont.end());
    }
    def_func.block_else_opt = def_func
        .block_else_opt
        .map(|block| classify_group_block(&Continuation::for_body(false), block));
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
