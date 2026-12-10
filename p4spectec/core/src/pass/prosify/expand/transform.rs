//! Traverse SL definitions and expand nested calls in their executable blocks
//!
//! `expand_spec` descends from definitions to instructions. Each instruction
//! first expands its nested blocks, then delegates direct call lifting to
//! `lift::lift_instr` until the generated let instructions are stable.
//!
//! For example, the rule application `R($f($g(x)))` becomes
//! `let a = $g(x); let b = $f(a); R(b)`: one let per call, innermost first,
//! naming each intermediate result before it is used.
//!
//! A lifted let wraps only its own instruction,
//! so sibling case arms reuse names:
//!
//! ```text
//! case x of { A: return $f(y)  B: return $g(z) }
//!
//! becomes
//!
//! case x of { A: let a = $f(y) { return a }  B: let a = $g(z) { return a } }
//! ```
//!
//! A let lifted from an instruction with a block
//! avoids the names in that block:
//! `if $p(x) { return $f(y) }` becomes
//! `let b = $p(x) { if b { let a = $f(y) { return a } } }`.

use crate::lang::{common::ds::set::NameSet, traits::free::FreeNames};

use crate::lang::sl::ast as sl;

use crate::runtime::envs::algo::MEnv;

use super::{context::Context, lift};

// == Instructions

/// Expands nested blocks and calls owned by an instruction.
///
/// Returns the names the instruction reserves, with the instruction;
/// the enclosing instruction's calls must avoid those names.
fn expand_instr(ctx: &Context<'_>, instr_sl: sl::Instr) -> (NameSet, sl::Instr) {
    // Expand existing child blocks before introducing let instructions
    let mut names_nested = NameSet::new();
    let instr_kind_sl = expand_instr_kind(ctx, &mut names_nested, instr_sl.node);
    let instr_sl = crate::phrase! { node: instr_kind_sl, span: instr_sl.span };
    // Avoid the names bound in the child blocks
    let mut ctx_instr = ctx.clone();
    ctx_instr.add_frees(&names_nested);
    let (instr_sl, lifted) = lift::lift_instr(&mut ctx_instr, instr_sl);
    if !lifted {
        return (ctx_instr.frees, instr_sl);
    }
    // Process nested calls exposed inside the generated let instructions
    expand_instr(&ctx_instr, instr_sl)
}

/// Expands the blocks nested in one instruction kind.
fn expand_instr_kind(
    ctx: &Context<'_>,
    names_nested: &mut NameSet,
    instr_kind_sl: sl::InstrKind,
) -> sl::InstrKind {
    match instr_kind_sl {
        sl::InstrKind::Let(instr_sl) => {
            sl::InstrKind::Let(expand_let_instr(ctx, names_nested, instr_sl))
        }
        sl::InstrKind::Rule(instr_sl) => {
            sl::InstrKind::Rule(expand_rule_instr(ctx, names_nested, instr_sl))
        }
        sl::InstrKind::If(instr_sl) => {
            sl::InstrKind::If(expand_if_instr(ctx, names_nested, instr_sl))
        }
        sl::InstrKind::Hold(instr_sl) => {
            sl::InstrKind::Hold(expand_hold_instr(ctx, names_nested, instr_sl))
        }
        sl::InstrKind::Case(instr_sl) => {
            sl::InstrKind::Case(expand_case_instr(ctx, names_nested, instr_sl))
        }
        sl::InstrKind::Group(instr_sl) => {
            sl::InstrKind::Group(expand_group_instr(ctx, names_nested, instr_sl))
        }
        sl::InstrKind::Debug(instr_sl) => {
            sl::InstrKind::Debug(expand_debug_instr(ctx, names_nested, instr_sl))
        }
        sl::InstrKind::Result(instr_sl) => sl::InstrKind::Result(instr_sl),
        sl::InstrKind::Return(instr_sl) => sl::InstrKind::Return(instr_sl),
    }
}

// - Let instruction

/// Expands the body of a let.
fn expand_let_instr(
    ctx: &Context<'_>,
    names_nested: &mut NameSet,
    mut instr_sl: sl::LetInstr,
) -> sl::LetInstr {
    instr_sl.block = expand_block(ctx, names_nested, instr_sl.block);
    instr_sl
}

// - Rule instruction

/// Expands the body of a rule call.
fn expand_rule_instr(
    ctx: &Context<'_>,
    names_nested: &mut NameSet,
    mut instr_sl: sl::RuleInstr,
) -> sl::RuleInstr {
    instr_sl.block = expand_block(ctx, names_nested, instr_sl.block);
    instr_sl
}

// - If instruction

/// Expands the then-block.
fn expand_if_instr(
    ctx: &Context<'_>,
    names_nested: &mut NameSet,
    mut instr_sl: sl::IfInstr,
) -> sl::IfInstr {
    instr_sl.block = expand_block(ctx, names_nested, instr_sl.block);
    instr_sl
}

// - Hold instruction

/// Expands the branches of a hold.
fn expand_hold_instr(
    ctx: &Context<'_>,
    names_nested: &mut NameSet,
    mut instr_sl: sl::HoldInstr,
) -> sl::HoldInstr {
    instr_sl.hold_case = expand_hold_case(ctx, names_nested, instr_sl.hold_case);
    instr_sl
}

/// Expands whichever branches a hold has.
fn expand_hold_case(
    ctx: &Context<'_>,
    names_nested: &mut NameSet,
    hold_case_sl: sl::HoldCase,
) -> sl::HoldCase {
    match hold_case_sl {
        sl::HoldCase::Both(block_hold_sl, block_not_hold_sl) => sl::HoldCase::Both(
            expand_block(ctx, names_nested, block_hold_sl),
            expand_block(ctx, names_nested, block_not_hold_sl),
        ),
        sl::HoldCase::Hold(block_sl, dangle) => {
            sl::HoldCase::Hold(expand_block(ctx, names_nested, block_sl), dangle)
        }
        sl::HoldCase::NotHold(block_sl, dangle) => {
            sl::HoldCase::NotHold(expand_block(ctx, names_nested, block_sl), dangle)
        }
    }
}

// - Case instruction

/// Expands every arm's block.
fn expand_case_instr(
    ctx: &Context<'_>,
    names_nested: &mut NameSet,
    mut instr_sl: sl::CaseInstr,
) -> sl::CaseInstr {
    for case_sl in &mut instr_sl.cases {
        let block_sl = sl::Block { instrs: std::mem::take(&mut case_sl.block.instrs) };
        case_sl.block = expand_block(ctx, names_nested, block_sl);
    }
    instr_sl
}

// - Group instruction

/// Expands a rule group's body.
fn expand_group_instr(
    ctx: &Context<'_>,
    names_nested: &mut NameSet,
    mut instr_sl: sl::GroupInstr,
) -> sl::GroupInstr {
    instr_sl.block = expand_block(ctx, names_nested, instr_sl.block);
    instr_sl
}

// - Debug instruction

/// Expands the instruction a debug wraps.
fn expand_debug_instr(
    ctx: &Context<'_>,
    names_nested: &mut NameSet,
    mut instr_sl: sl::DebugInstr,
) -> sl::DebugInstr {
    let (names_inner, instr_inner_sl) = expand_instr(ctx, *instr_sl.instr);
    names_nested.append(names_inner);
    instr_sl.instr = Box::new(instr_inner_sl);
    instr_sl
}

// - Block

/// Expands each instruction of a block from the same names.
///
/// Collects the names every instruction reserves into `names_nested`.
fn expand_block(ctx: &Context<'_>, names_nested: &mut NameSet, block_sl: sl::Block) -> sl::Block {
    let instrs = block_sl
        .instrs
        .into_iter()
        .map(|instr_sl| {
            let (names_instr, instr_sl) = expand_instr(ctx, instr_sl);
            names_nested.append(names_instr);
            instr_sl
        })
        .collect();
    sl::Block { instrs }
}

// == Relation definitions

/// Expands a relation; extern relations have no blocks.
fn expand_rel_def(menv: &MEnv, def_rel_sl: sl::RelDef) -> sl::RelDef {
    match def_rel_sl {
        sl::RelDef::Extern(def_rel_sl) => sl::RelDef::Extern(def_rel_sl),
        sl::RelDef::Defined(def_rel_sl) => {
            sl::RelDef::Defined(expand_defined_rel_def(menv, def_rel_sl))
        }
    }
}

// - Defined relation definition

/// Expands the main and otherwise blocks of a defined relation.
fn expand_defined_rel_def(menv: &MEnv, mut def_rel_sl: sl::DefinedRel) -> sl::DefinedRel {
    // Reserve every identifier visible to either branch
    let mut names_used = def_rel_sl
        .exps_input
        .free_names()
        .union(def_rel_sl.block.free_names());
    if let Some(block_else_sl) = &def_rel_sl.block_else {
        names_used.append(block_else_sl.free_names());
    }
    // Fresh names inside the relation may alias its declarations
    let mut ctx = Context::new(menv, names_used);
    ctx.add_metavars_local(&def_rel_sl.vars_local);

    // The main and otherwise blocks start from the same names
    def_rel_sl.block = expand_block(&ctx, &mut NameSet::new(), def_rel_sl.block);
    def_rel_sl.block_else = def_rel_sl
        .block_else
        .map(|block_else_sl| expand_block(&ctx, &mut NameSet::new(), block_else_sl));
    def_rel_sl
}

// == Meta-function definitions

/// Expands a function; extern and builtin functions have no blocks.
fn expand_func_def(menv: &MEnv, def_func_sl: sl::MetaFuncDef) -> sl::MetaFuncDef {
    match def_func_sl {
        sl::MetaFuncDef::Extern(def_func_sl) => sl::MetaFuncDef::Extern(def_func_sl),
        sl::MetaFuncDef::Builtin(def_func_sl) => sl::MetaFuncDef::Builtin(def_func_sl),
        sl::MetaFuncDef::Table(def_func_sl) => {
            sl::MetaFuncDef::Table(expand_table_func_def(menv, def_func_sl))
        }
        sl::MetaFuncDef::Defined(def_func_sl) => {
            sl::MetaFuncDef::Defined(expand_defined_func_def(menv, def_func_sl))
        }
    }
}

// - Table function definition

/// Expands every row of a table function.
fn expand_table_func_def(menv: &MEnv, mut def_func_sl: sl::TableFunc) -> sl::TableFunc {
    def_func_sl.table_rows = def_func_sl
        .table_rows
        .into_iter()
        .map(|row_sl| expand_table_row(menv, row_sl))
        .collect();
    def_func_sl
}

/// Expands a row's block, with the row's own names reserved.
fn expand_table_row(menv: &MEnv, mut row_sl: sl::TableRow) -> sl::TableRow {
    let names_used = row_sl
        .exps_input
        .free_names()
        .union(row_sl.exp.free_names())
        .union(row_sl.block.free_names());
    let ctx = Context::new(menv, names_used);
    row_sl.block = expand_block(&ctx, &mut NameSet::new(), row_sl.block);
    row_sl
}

// - Defined function definition

/// Expands the main and otherwise blocks of a defined meta-function.
fn expand_defined_func_def(menv: &MEnv, mut def_func_sl: sl::DefinedFunc) -> sl::DefinedFunc {
    // Reserve every identifier visible to either branch
    let mut names_used = def_func_sl
        .params
        .free_names()
        .union(def_func_sl.block.free_names());
    if let Some(block_else_sl) = &def_func_sl.block_else {
        names_used.append(block_else_sl.free_names());
    }
    // Fresh names inside the function may alias its declarations
    let mut ctx = Context::new(menv, names_used);
    ctx.add_metavars_local(&def_func_sl.vars_local);

    // The main and otherwise blocks start from the same names
    def_func_sl.block = expand_block(&ctx, &mut NameSet::new(), def_func_sl.block);
    def_func_sl.block_else = def_func_sl
        .block_else
        .map(|block_else_sl| expand_block(&ctx, &mut NameSet::new(), block_else_sl));
    def_func_sl
}

// == Definitions

/// Expands one definition, keeping its span.
fn expand_def(menv: &MEnv, def_sl: sl::Def) -> sl::Def {
    let def_kind_sl = expand_def_kind(menv, def_sl.node);
    crate::phrase! { node: def_kind_sl, span: def_sl.span }
}

/// Expands relations and functions; types and variables have no blocks.
fn expand_def_kind(menv: &MEnv, def_kind_sl: sl::DefKind) -> sl::DefKind {
    match def_kind_sl {
        sl::DefKind::Typ(def_typ_sl) => sl::DefKind::Typ(def_typ_sl),
        sl::DefKind::Var(def_var_sl) => sl::DefKind::Var(def_var_sl),
        sl::DefKind::Rel(def_rel_sl) => sl::DefKind::Rel(expand_rel_def(menv, def_rel_sl)),
        sl::DefKind::MetaFunc(def_func_sl) => {
            sl::DefKind::MetaFunc(expand_func_def(menv, def_func_sl))
        }
    }
}

// == Modules

/// Expands every definition of one module.
fn expand_module(menv: &MEnv, mut module_sl: sl::Module) -> sl::Module {
    module_sl.defs = module_sl
        .defs
        .into_iter()
        .map(|def_sl| expand_def(menv, def_sl))
        .collect();
    module_sl
}

// == Entry point

/// Expands nested calls throughout a structured-language specification.
pub(super) fn expand_spec(menv: &MEnv, spec_sl: sl::Spec) -> sl::Spec {
    spec_sl
        .into_iter()
        .map(|module_sl| expand_module(menv, module_sl))
        .collect()
}
