//! Remove unused Let instructions
//!
//! `downstream_block({x}, block)` reports uses of x in the supplied block:
//!
//! ```text
//! [return y] -> {}
//! [return x] -> {x}
//! ```
//!
//! `upstream_let_instr` uses that result
//! to drop `let x = 1` around the first body and keep it around the second,
//! then recursively rewrites the body.
//! `let x = f() { return y }` stays because its right-hand side is a call.
//! Rule instructions also stay even when their outputs are unused.

use crate::lang::{
    common::{ds::set::NameSet, source::Span},
    hints::input,
    traits::{free::FreeNames, has_call::HasCall},
};

use crate::pass::structure::ol::ast::*;

// == Downstream uses

/// Reports which of `names_defined` an instruction uses.
///
/// For `names_defined = {x}`, `return (x, y)` contributes `{x}`.
fn downstream_instr(names_defined: &NameSet, instr_ol: &Instr) -> NameSet {
    downstream_instr_kind(names_defined, &instr_ol.node)
}

fn downstream_instr_kind(names_defined: &NameSet, instr_kind_ol: &InstrKind) -> NameSet {
    match instr_kind_ol {
        InstrKind::If(instr_ol) => downstream_if_instr(names_defined, instr_ol),
        InstrKind::Hold(instr_ol) => downstream_hold_instr(names_defined, instr_ol),
        InstrKind::Case(instr_ol) => downstream_case_instr(names_defined, instr_ol),
        InstrKind::Group(instr_ol) => downstream_group_instr(names_defined, instr_ol),
        InstrKind::Let(instr_ol) => downstream_let_instr(names_defined, instr_ol),
        InstrKind::Rule(instr_ol) => downstream_rule_instr(names_defined, instr_ol),
        InstrKind::Result(instr_ol) => instr_ol.exps.free_names().intersection(names_defined),
        InstrKind::Return(instr_ol) => instr_ol.exp.free_names().intersection(names_defined),
        InstrKind::Debug(instr_ol) => downstream_debug_instr(names_defined, instr_ol),
    }
}

/// Reports which of `names_defined` a block uses before rebinding them.
///
/// With `names_defined = {x}`, `[let x = 2 {}; return x]` yields `{}`,
/// but `[let x = 2 { return x }]` yields `{x}`: the body is inspected first.
/// Let bindings and rule outputs are excluded only from later instructions.
fn downstream_block(names_defined: &NameSet, block: &Block) -> NameSet {
    let mut names_defined = names_defined.clone();
    let mut names_used = NameSet::new();
    for instr_ol in block {
        let names_used_instr = downstream_instr(&names_defined, instr_ol);
        names_used.append(names_used_instr);
        // Count this instruction's uses before excluding its new definitions
        names_defined = match &instr_ol.node {
            InstrKind::Let(instr_ol) => {
                let names_bound = instr_ol.exp_l.free_names();
                names_defined.difference(&names_bound)
            }
            InstrKind::Rule(instr_rule) => {
                let exps = instr_rule.not_exp.args().iter().collect();
                // Elaboration validates hints; OL rewrites preserve notation arity
                let (_, exps_output) = input::split(&instr_rule.input_hint, exps)
                    .expect("validated relation hints and argument counts");
                let mut names_output = NameSet::new();
                for exp in exps_output {
                    exp.free_names_into(&mut names_output);
                }
                names_defined.difference(&names_output)
            }
            _ => names_defined,
        };
    }
    names_used
}

// - If instruction

fn downstream_if_instr(names_defined: &NameSet, instr_ol: &IfInstr) -> NameSet {
    let IfInstr { exp, block, .. } = instr_ol;
    let names_used = exp.free_names().intersection(names_defined);
    let names_used_then = downstream_block(names_defined, block);
    names_used.union(names_used_then)
}

// - Hold instruction

fn downstream_hold_instr(names_defined: &NameSet, instr_ol: &HoldInstr) -> NameSet {
    let HoldInstr { not_exp, block_hold, block_not_hold, .. } = instr_ol;
    let names_used = not_exp.free_names().intersection(names_defined);
    let names_used_hold = downstream_block(names_defined, block_hold);
    let names_used_not_hold = downstream_block(names_defined, block_not_hold);
    names_used.union(names_used_hold).union(names_used_not_hold)
}

// - Case instruction

fn downstream_case_instr(names_defined: &NameSet, instr_ol: &CaseInstr) -> NameSet {
    let CaseInstr { exp, cases, .. } = instr_ol;
    let mut names_used = exp.free_names().intersection(names_defined);
    for case in cases {
        let Case { guard, block } = case;
        let names_used_guard = guard.free_names().intersection(names_defined);
        names_used.append(names_used_guard);
        let names_used_block = downstream_block(names_defined, block);
        names_used.append(names_used_block);
    }
    names_used
}

// - Group instruction

fn downstream_group_instr(names_defined: &NameSet, instr_ol: &GroupInstr) -> NameSet {
    let GroupInstr { exps, block, .. } = instr_ol;
    let names_used = exps.free_names().intersection(names_defined);
    let names_used_block = downstream_block(names_defined, block);
    names_used.union(names_used_block)
}

// - Let instruction

fn downstream_let_instr(names_defined: &NameSet, instr_ol: &LetInstr) -> NameSet {
    let LetInstr { exp_r, block, .. } = instr_ol;
    let names_used = exp_r.free_names().intersection(names_defined);
    let names_used_block = downstream_block(names_defined, block);
    names_used.union(names_used_block)
}

// - Rule instruction

fn downstream_rule_instr(names_defined: &NameSet, instr_ol: &RuleInstr) -> NameSet {
    let RuleInstr { not_exp, input_hint, block, .. } = instr_ol;
    let exps = not_exp.args().iter().collect();
    // Elaboration validates hints; OL rewrites preserve notation arity
    let (exps_input, _) =
        input::split(input_hint, exps).expect("validated relation hints and argument counts");
    let mut names_input = NameSet::new();
    for exp in exps_input {
        exp.free_names_into(&mut names_input);
    }
    let names_used = names_input.intersection(names_defined);
    let names_used_block = downstream_block(names_defined, block);
    names_used.union(names_used_block)
}

// - Debug instruction

fn downstream_debug_instr(names_defined: &NameSet, instr_ol: &DebugInstr) -> NameSet {
    let DebugInstr { exp, instr } = instr_ol;
    let names_used = exp.free_names().intersection(names_defined);
    let names_used_instr = downstream_instr(names_defined, instr);
    names_used.union(names_used_instr)
}

// == Upstream binding removal

/// Rewrites an instruction, dropping removable lets whose bindings go unused.
fn upstream_instr(instr_ol: Instr) -> Block {
    upstream_instr_kind(instr_ol.node, instr_ol.span)
}

fn upstream_instr_kind(instr_kind_ol: InstrKind, span: Span) -> Block {
    match instr_kind_ol {
        InstrKind::If(instr_ol) => upstream_if_instr(instr_ol, span),
        InstrKind::Hold(instr_ol) => upstream_hold_instr(instr_ol, span),
        InstrKind::Case(instr_ol) => upstream_case_instr(instr_ol, span),
        InstrKind::Group(instr_ol) => upstream_group_instr(instr_ol, span),
        InstrKind::Let(instr_ol) => upstream_let_instr(instr_ol, span),
        InstrKind::Rule(instr_ol) => upstream_rule_instr(instr_ol, span),
        InstrKind::Result(_) | InstrKind::Return(_) | InstrKind::Debug(_) => {
            let instr = crate::phrase!(node: instr_kind_ol, span: span);
            vec![instr]
        }
    }
}

fn upstream_block(block: Block) -> Block {
    let mut block_rewritten = Vec::new();
    for instr_ol in block {
        let block = upstream_instr(instr_ol);
        block_rewritten.extend(block);
    }
    block_rewritten
}

// - If instruction

fn upstream_if_instr(instr_ol: IfInstr, span: Span) -> Block {
    let IfInstr { exp, iter_exps, block } = instr_ol;
    let block = upstream_block(block);
    let instr = IfInstr { exp, iter_exps, block };
    let instr = crate::phrase!(node: InstrKind::If(instr), span: span);
    vec![instr]
}

// - Hold instruction

fn upstream_hold_instr(instr_ol: HoldInstr, span: Span) -> Block {
    let HoldInstr { qid, not_exp, iter_exps, block_hold, block_not_hold } = instr_ol;
    let block_hold = upstream_block(block_hold);
    let block_not_hold = upstream_block(block_not_hold);
    let instr = HoldInstr { qid, not_exp, iter_exps, block_hold, block_not_hold };
    let instr = crate::phrase!(node: InstrKind::Hold(instr), span: span);
    vec![instr]
}

// - Case instruction

fn upstream_case_instr(instr_ol: CaseInstr, span: Span) -> Block {
    let CaseInstr { exp, cases, totality } = instr_ol;
    let cases = cases
        .into_iter()
        .map(|case| {
            let Case { guard, block } = case;
            let block = upstream_block(block);
            Case { guard, block }
        })
        .collect();
    let instr = CaseInstr { exp, cases, totality };
    let instr = crate::phrase!(node: InstrKind::Case(instr), span: span);
    vec![instr]
}

// - Group instruction

fn upstream_group_instr(instr_ol: GroupInstr, span: Span) -> Block {
    let GroupInstr { id, rel_signature, exps, block } = instr_ol;
    let block = upstream_block(block);
    let instr = GroupInstr { id, rel_signature, exps, block };
    let instr = crate::phrase!(node: InstrKind::Group(instr), span: span);
    vec![instr]
}

// - Let instruction

/// Drops the let when its pattern is unused in the body.
fn upstream_let_instr(instr_ol: LetInstr, span: Span) -> Block {
    let LetInstr { exp_l, exp_r, iter_instrs, block } = instr_ol;
    // Inspect uses before deleting inner Lets: `let x = 1 { let y = (x,) {} }`
    // becomes `let x = 1 {}`; the outer Let is not revisited in this pass
    if !exp_r.has_call() {
        let names_defined = exp_l.free_names();
        let names_used = downstream_block(&names_defined, &block);
        if names_used.is_empty() {
            return upstream_block(block);
        }
    }
    let block = upstream_block(block);
    let instr = LetInstr { exp_l, exp_r, iter_instrs, block };
    let instr = crate::phrase!(node: InstrKind::Let(instr), span: span);
    vec![instr]
}

// - Rule instruction

fn upstream_rule_instr(instr_ol: RuleInstr, span: Span) -> Block {
    let RuleInstr { qid, not_exp, input_hint, iter_instrs, block } = instr_ol;
    let block = upstream_block(block);
    let instr = RuleInstr { qid, not_exp, input_hint, iter_instrs, block };
    let instr = crate::phrase!(node: InstrKind::Rule(instr), span: span);
    vec![instr]
}

// == Entry point

/// Removes dead lets throughout the block.
pub(crate) fn apply(block: Block) -> Block {
    upstream_block(block)
}
