//! Text rendering for prose-language data
//!
//! Prints PL as a numbered outline, one step per instruction,
//! nested blocks indented under their step.
//! The shared control flow prints once, parameterized by a tier printer
//! for the dispatch and group-body instructions.
//! `short` prints a step's heading without its blocks.

use std::{
    fmt::{self, Write},
    rc::Rc,
};

use crate::util::text::escape_text;

use crate::lang::{
    data::notation::{items, tree as notation},
    traits::print::{Print, Printer},
};

use super::super::{ast::*, end::EndOwner};

// == Printing

// - Expressions

impl Print for Exp {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        match &self.node.node {
            ExpKind::Bool(value) => write!(printer, "{value}"),
            ExpKind::Num(value) => value.print(printer),
            ExpKind::Text(text) => write!(printer, "\"{}\"", escape_text(text)),
            ExpKind::Name(name) => name.print(printer),
            ExpKind::Un(op, _, exp) => {
                op.print(printer)?;
                exp.print(printer)
            }
            ExpKind::Bin(op, _, exp_l, exp_r) => {
                printer.write_char('(')?;
                exp_l.print(printer)?;
                printer.write_char(' ')?;
                op.print(printer)?;
                printer.write_char(' ')?;
                exp_r.print(printer)?;
                printer.write_char(')')
            }
            ExpKind::Cmp(op, _, exp_l, exp_r) => {
                printer.write_char('(')?;
                exp_l.print(printer)?;
                printer.write_char(' ')?;
                op.print(printer)?;
                printer.write_char(' ')?;
                exp_r.print(printer)?;
                printer.write_char(')')
            }
            ExpKind::UpCast(typ, exp) | ExpKind::DownCast(typ, exp) => {
                printer.write_char('(')?;
                exp.print(printer)?;
                printer.write_str(" as ")?;
                typ.print(printer)?;
                printer.write_char(')')
            }
            ExpKind::Sub(exp, typ) => {
                printer.write_char('(')?;
                exp.print(printer)?;
                printer.write_str(" has type ")?;
                typ.print(printer)?;
                printer.write_char(')')
            }
            ExpKind::Match(exp, pattern) => {
                printer.write_char('(')?;
                exp.print(printer)?;
                printer.write_str(" matches pattern ")?;
                pattern.print(printer)?;
                printer.write_char(')')
            }
            ExpKind::Tuple(exps) => {
                printer.write_char('(')?;
                printer.separated(exps, ", ")?;
                printer.write_char(')')
            }
            ExpKind::Case(not_exp) => {
                printer.write_char('(')?;
                not_exp.print(printer)?;
                printer.write_char(')')
            }
            ExpKind::Str(fields) => {
                printer.write_char('{')?;
                for (index, (atom, exp)) in fields.iter().enumerate() {
                    if index > 0 {
                        printer.write_str(", ")?;
                    }
                    atom.print(printer)?;
                    printer.write_char(' ')?;
                    exp.print(printer)?;
                }
                printer.write_char('}')
            }
            ExpKind::Opt(Some(exp)) => {
                printer.write_str("?(")?;
                exp.print(printer)?;
                printer.write_char(')')
            }
            ExpKind::Opt(None) => printer.write_str("?()"),
            ExpKind::List(exps) => {
                printer.write_char('[')?;
                printer.separated(exps, ", ")?;
                printer.write_char(']')
            }
            ExpKind::Cons(exp_head, exp_tail) => {
                exp_head.print(printer)?;
                printer.write_str(" :: ")?;
                exp_tail.print(printer)
            }
            ExpKind::Cat(exp_l, exp_r) => {
                exp_l.print(printer)?;
                printer.write_str(" ++ ")?;
                exp_r.print(printer)
            }
            ExpKind::Mem(exp_elem, exp_set) => {
                exp_elem.print(printer)?;
                printer.write_str(" is in ")?;
                exp_set.print(printer)
            }
            ExpKind::Len(exp) => {
                printer.write_char('|')?;
                exp.print(printer)?;
                printer.write_char('|')
            }
            ExpKind::Dot(exp, atom) => {
                exp.print(printer)?;
                printer.write_char('.')?;
                atom.print(printer)
            }
            ExpKind::Idx(exp_base, exp_idx) => {
                exp_base.print(printer)?;
                printer.write_char('[')?;
                exp_idx.print(printer)?;
                printer.write_char(']')
            }
            ExpKind::Slice(exp_base, exp_idx, exp_len) => {
                exp_base.print(printer)?;
                printer.write_char('[')?;
                exp_idx.print(printer)?;
                printer.write_str(" : ")?;
                exp_len.print(printer)?;
                printer.write_char(']')
            }
            ExpKind::Upd(exp_base, path, exp_field) => {
                exp_base.print(printer)?;
                printer.write_char('[')?;
                path.print(printer)?;
                printer.write_str(" = ")?;
                exp_field.print(printer)?;
                printer.write_char(']')
            }
            ExpKind::Call(id, targs, args) => {
                printer.write_char('$')?;
                id.print(printer)?;
                if !targs.is_empty() {
                    printer.write_char('<')?;
                    printer.separated(targs, ", ")?;
                    printer.write_char('>')?;
                }
                args.as_slice().print(printer)
            }
            ExpKind::Iter(exp, iter_exp) => {
                printer.write_char('(')?;
                exp.print(printer)?;
                printer.write_char(')')?;
                std::slice::from_ref(iter_exp).print(printer)
            }
        }
    }
}

impl Print for NotExp {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        self.print_with(printer, |exp| exp)
    }
}

// - Paths

impl Print for Path {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        match &self.node {
            PathKind::Root => Ok(()),
            PathKind::Idx(path, exp_idx) => {
                path.print(printer)?;
                printer.write_char('[')?;
                exp_idx.print(printer)?;
                printer.write_char(']')
            }
            PathKind::Slice(path, exp_idx, exp_len) => {
                path.print(printer)?;
                printer.write_char('[')?;
                exp_idx.print(printer)?;
                printer.write_str(" : ")?;
                exp_len.print(printer)?;
                printer.write_char(']')
            }
            // A field of the root prints bare
            PathKind::Dot(path, atom) if matches!(path.node, PathKind::Root) => atom.print(printer),
            PathKind::Dot(path, atom) => {
                path.print(printer)?;
                printer.write_char('.')?;
                atom.print(printer)
            }
        }
    }
}

// - Parameters

impl Print for Param {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        match &self.node {
            ParamKind::Exp(_, exp) => exp.print(printer),
            ParamKind::Def(id, tparams, params, typ) => {
                printer.write_char('$')?;
                id.print(printer)?;
                if !tparams.is_empty() {
                    printer.write_char('<')?;
                    printer.separated(tparams, ", ")?;
                    printer.write_char('>')?;
                }
                params.as_slice().print(printer)?;
                printer.write_str(" : ")?;
                typ.print(printer)
            }
        }
    }
}

impl Print for [Param] {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        if self.is_empty() {
            return Ok(());
        }
        printer.write_char('(')?;
        for (index, param) in self.iter().enumerate() {
            if index != 0 {
                printer.write_str(", ")?;
            }
            param.print(printer)?;
        }
        printer.write_char(')')
    }
}

// - Arguments

impl Print for Arg {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        match &self.node {
            ArgKind::Exp(exp) => exp.print(printer),
            ArgKind::Def(id) => {
                printer.write_char('$')?;
                id.print(printer)
            }
        }
    }
}

impl Print for [Arg] {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        if self.is_empty() {
            return Ok(());
        }
        printer.write_char('(')?;
        for (index, arg) in self.iter().enumerate() {
            if index != 0 {
                printer.write_str(", ")?;
            }
            arg.print(printer)?;
        }
        printer.write_char(')')
    }
}

// - Fallible steps
//
//   true    -> ? $f(x)
//   false   -> $f(x)

/// Prints `? ` before an expression whose call may have no result.
fn write_fallible(output: &mut Printer<'_>, fallible: bool) -> fmt::Result {
    if fallible { output.write_str("? ") } else { Ok(()) }
}

// - Instructions

// Shared control flow parameterized by the tier

/// Prints a tier instruction given the short flag, indent, and step index.
type TierPrinter<Tier> = fn(&mut Printer<'_>, &Tier, bool, usize, usize) -> fmt::Result;

/// Prints one instruction as a numbered step, then its blocks unless `short`.
fn write_instr_with<Tier>(
    output: &mut Printer<'_>,
    instr: &Instr<Tier>,
    tier_printer: TierPrinter<Tier>,
    short: bool,
    level: usize,
    index: usize,
) -> fmt::Result {
    let order = format!("{}{index}. ", "  ".repeat(level));
    // The step number is omitted in short form
    let write_order = |output: &mut Printer<'_>| {
        if short { Ok(()) } else { output.write_str(&order) }
    };

    match &instr.node.node {
        // `If (cond), then` and the block, marking a dangling else
        InstrKind::If(IfInstr { exp, iter_exps, block, dangle, fallible }) => {
            write_order(output)?;
            output.write_str("If (")?;
            write_fallible(output, *fallible)?;
            exp.print(output)?;
            output.write_char(')')?;
            iter_exps.as_slice().print(output)?;
            output.write_str(", then")?;
            if !short {
                output.write_str("\n\n")?;
                write_block_with(output, block, tier_printer, level + 1, 0)?;
                if *dangle {
                    write!(output, "\n\n{order}Else Dangling")?;
                }
            }
            Ok(())
        }
        InstrKind::IfLetSub(IfLetSubInstr {
            target: typ,
            exp_l,
            exp_r,
            block,
            dangle,
            fallible,
        }) => {
            write_order(output)?;
            output.write_str("If let ")?;
            exp_l.print(output)?;
            output.write_str(" of type ")?;
            typ.print(output)?;
            output.write_str(" be ")?;
            write_fallible(output, *fallible)?;
            exp_r.print(output)?;
            output.write_str(", then")?;
            if !short {
                output.write_str("\n\n")?;
                write_block_with(output, block, tier_printer, level + 1, 0)?;
                if *dangle {
                    write!(output, "\n\n{order}Else Dangling")?;
                }
            }
            Ok(())
        }
        InstrKind::IfLetMatch(IfLetMatchInstr {
            exp_l,
            exp_r,
            block,
            dangle,
            pattern,
            fallible,
        }) => {
            write_order(output)?;
            output.write_str("If let ")?;
            exp_l.print(output)?;
            output.write_str(" be ")?;
            write_fallible(output, *fallible)?;
            exp_r.print(output)?;
            output.write_str(" matching pattern ")?;
            pattern.print(output)?;
            output.write_str(", then")?;
            if !short {
                output.write_str("\n\n")?;
                write_block_with(output, block, tier_printer, level + 1, 0)?;
                if *dangle {
                    write!(output, "\n\n{order}Else Dangling")?;
                }
            }
            Ok(())
        }
        InstrKind::CheckLetMatch(CheckLetMatchInstr { exp_l, exp_r, block, pattern, fallible }) => {
            write_order(output)?;
            output.write_str("Check let ")?;
            exp_l.print(output)?;
            output.write_str(" be ")?;
            write_fallible(output, *fallible)?;
            exp_r.print(output)?;
            output.write_str(" matching pattern ")?;
            pattern.print(output)?;
            // A required binding never falls through, so its body continues the steps
            if !short {
                output.write_str("\n\n")?;
                write_block_with(output, block, tier_printer, level, index)?;
            }
            Ok(())
        }
        InstrKind::Check(CheckInstr { exp, iter_exps, block, fallible }) => {
            write_order(output)?;
            output.write_str("Check (")?;
            write_fallible(output, *fallible)?;
            exp.print(output)?;
            output.write_char(')')?;
            iter_exps.as_slice().print(output)?;
            // A required condition never falls through, so its body continues the steps
            if !short {
                output.write_str("\n\n")?;
                write_block_with(output, block, tier_printer, level, index)?;
            }
            Ok(())
        }
        // `If (rel: args) holds, then` in one of two shapes
        InstrKind::Hold(HoldInstr { qid, not_exp, iter_exps, hold_case, fallible }) => {
            // The heading reads the same for holds and does-not-holds
            let write_holding = |output: &mut Printer<'_>, negative: bool| {
                output.write_str("If (")?;
                write_fallible(output, *fallible)?;
                qid.print(output)?;
                output.write_str(": ")?;
                not_exp.print_with(output, |exp| exp)?;
                output.write_char(')')?;
                iter_exps.as_slice().print(output)?;
                output.write_char(' ')?;
                output.write_str(if negative { "does not hold" } else { "holds" })?;
                output.write_str(", then")
            };
            match hold_case {
                // Both branches: then-block, `Else,`, else-block
                HoldCase::Both(block_hold, block_not_hold) => {
                    write_order(output)?;
                    write_holding(output, false)?;
                    if !short {
                        output.write_str("\n\n")?;
                        write_block_with(output, block_hold, tier_printer, level + 1, 0)?;
                        write!(output, "\n\n{order}Else,\n\n")?;
                        write_block_with(output, block_not_hold, tier_printer, level + 1, 0)?;
                    }
                    Ok(())
                }
                // One branch: its block, marking a dangling else
                HoldCase::Hold(block, dangle) | HoldCase::NotHold(block, dangle) => {
                    write_order(output)?;
                    write_holding(output, matches!(hold_case, HoldCase::NotHold(..)))?;
                    if !short {
                        output.write_str("\n\n")?;
                        write_block_with(output, block, tier_printer, level + 1, 0)?;
                        if *dangle {
                            write!(output, "\n\n{order}Else Dangling")?;
                        }
                    }
                    Ok(())
                }
            }
        }
        // `Case analysis on` and the numbered arms
        InstrKind::Case(CaseInstr { exp, cases, totality, dangle, fallible }) => {
            write_order(output)?;
            output.write_str("Case analysis on ")?;
            write_fallible(output, *fallible)?;
            exp.print(output)?;
            if *totality == Totality::Total {
                output.write_str(" (total)")?;
            }
            if !short {
                output.write_str("\n\n")?;
                write_cases_with(output, cases, tier_printer, level + 1)?;
                if *dangle {
                    write!(output, "\n\n{order}Else Dangling")?;
                }
            }
            Ok(())
        }
        // `(Let x be e)` with its iterations
        InstrKind::Let(LetInstr { exp_l, exp_r, iter_instrs, fallible }) => {
            write_order(output)?;
            output.write_str("(Let ")?;
            exp_l.print(output)?;
            output.write_str(" be ")?;
            write_fallible(output, *fallible)?;
            exp_r.print(output)?;
            output.write_char(')')?;
            iter_instrs.as_slice().print(output)
        }
        // `(LetEach x be e)` with its one iteration
        InstrKind::LetEach(LetEachInstr { var, exp_r, iter, fallible }) => {
            write_order(output)?;
            output.write_str("(LetEach ")?;
            var.print(output)?;
            output.write_str(" be ")?;
            write_fallible(output, *fallible)?;
            exp_r.print(output)?;
            output.write_char(')')?;
            let vars_bound = iter.vars_bound.clone();
            InstrIter { iter: iter.iter, vars_bound, vars_bind: vec![var.clone()] }.print(output)
        }
        // `Debug:` and the expression
        InstrKind::Debug(DebugInstr { exp, fallible }) => {
            write_order(output)?;
            output.write_str("Debug: ")?;
            write_fallible(output, *fallible)?;
            exp.print(output)
        }
        // `(Destruct (fields) = e)`
        InstrKind::Destruct(DestructInstr { bindings: fields, exp: exp_r, fallible }) => {
            write_order(output)?;
            output.write_str("(Destruct (")?;
            for (index, (_, exp)) in fields.iter().enumerate() {
                if index != 0 {
                    output.write_str(", ")?;
                }
                exp.print(output)?;
            }
            output.write_str(") = ")?;
            write_fallible(output, *fallible)?;
            exp_r.print(output)?;
            output.write_char(')')
        }
        // `(DestructEach (fields) = e)` with its one iteration
        InstrKind::DestructEach(DestructEachInstr { fields, exp: exp_r, iter, fallible }) => {
            write_order(output)?;
            output.write_str("(DestructEach (")?;
            for (index, (_, var)) in fields.iter().enumerate() {
                if index != 0 {
                    output.write_str(", ")?;
                }
                var.print(output)?;
            }
            output.write_str(") = ")?;
            write_fallible(output, *fallible)?;
            exp_r.print(output)?;
            output.write_char(')')?;
            let vars_bind: Vec<Var> = fields.iter().map(|(_, var)| var.clone()).collect();
            let vars_bound = iter.vars_bound.clone();
            InstrIter { iter: iter.iter, vars_bound, vars_bind }.print(output)
        }
        // The tier's own step
        // The body printer prints its end step as the end line
        InstrKind::End(_) => unreachable!("an end step closes a definition or rule-group body"),
        InstrKind::Tier(TierInstr { tier }) => tier_printer(output, tier, short, level, index),
    }
}

// - Group-body tier

impl Print for Instr<GroupInstr> {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        write_instr_with(printer, self, write_group_instr_with, false, 0, 0)
    }
}

/// Prints a group-body instruction; a backtrack lists its arms.
fn write_group_instr_with(
    output: &mut Printer<'_>,
    tier: &GroupInstr,
    short: bool,
    level: usize,
    index: usize,
) -> fmt::Result {
    let order = format!("{}{index}. ", "  ".repeat(level));
    if !short {
        output.write_str(&order)?;
    }

    match tier {
        // A relation without outputs only holds
        GroupInstr::Result(ResultInstr { exps_output, .. }) if exps_output.is_empty() => {
            output.write_str("The relation holds")
        }
        // `Result in:` with the outputs in the notation
        GroupInstr::Result(ResultInstr { rel_signature, exps_output, fallible }) => {
            output.write_str("Result in: ")?;
            write_fallible(output, *fallible)?;
            write_reloutput(output, rel_signature, exps_output)
        }
        // `Return` and the value
        GroupInstr::Return(ReturnInstr { exp, fallible }) => {
            output.write_str("Return ")?;
            write_fallible(output, *fallible)?;
            exp.print(output)
        }
        // `(? rel: args)` with its iterations; a relation may not apply
        GroupInstr::Rule(RuleInstr { qid, not_exp, iter_instrs, .. }) => {
            output.write_str("(? ")?;
            qid.print(output)?;
            output.write_str(": ")?;
            not_exp.print_with(output, |exp| exp)?;
            output.write_char(')')?;
            iter_instrs.as_slice().print(output)
        }
        // `Block (n arms)` and each arm's block
        GroupInstr::Backtrack(BacktrackInstr { blocks }) => {
            write!(output, "Block ({} arms)", blocks.len())?;
            if !short {
                let indent = "  ".repeat(level);
                output.write_str("\n\n")?;
                for (arm_idx, arm) in blocks.iter().enumerate() {
                    if arm_idx != 0 {
                        output.write_str("\n\n")?;
                    }
                    write!(output, "{indent}Arm {}:\n\n", arm_idx + 1)?;
                    write_group_block_with(output, arm, level + 1, 0)?;
                }
            }
            Ok(())
        }
    }
}

impl Print for GroupBlock {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        write_group_block_with(printer, self, 0, 0)
    }
}

/// Prints a group-body block.
fn write_group_block_with(
    output: &mut Printer<'_>,
    block: &GroupBlock,
    level: usize,
    index: usize,
) -> fmt::Result {
    write_block_with(output, block, write_group_instr_with, level, index)
}

// - Dispatch tier

impl Print for Instr<DispatchInstr> {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        write_instr_with(printer, self, write_dispatch_instr_with, false, 0, 0)
    }
}

/// Prints a dispatch instruction; a route lists its arms.
fn write_dispatch_instr_with(
    output: &mut Printer<'_>,
    tier: &DispatchInstr,
    short: bool,
    level: usize,
    index: usize,
) -> fmt::Result {
    let order = format!("{}{index}. ", "  ".repeat(level));
    if !short {
        output.write_str(&order)?;
    }

    match tier {
        // `Group id:` with the inputs in the notation, then the body
        DispatchInstr::Group(RuleGroupInstr {
            id_group, rel_signature, exps_input, block, ..
        }) => {
            output.write_str("Group ")?;
            id_group.print(output)?;
            output.write_str(": ")?;
            write_relinput(output, rel_signature, exps_input)?;
            if !short {
                output.write_str("\n\n")?;
                write_body_with(output, block, write_group_instr_with, level + 1, EndOwner::Rel)?;
            }
            Ok(())
        }
        // `Block (n arms)` and each arm's block
        DispatchInstr::Route(RouteInstr { blocks }) => {
            write!(output, "Block ({} arms)", blocks.len())?;
            if !short {
                let indent = "  ".repeat(level);
                output.write_str("\n\n")?;
                for (arm_idx, arm) in blocks.iter().enumerate() {
                    if arm_idx != 0 {
                        output.write_str("\n\n")?;
                    }
                    write!(output, "{indent}Arm {}:\n\n", arm_idx + 1)?;
                    write_dispatch_block_with(output, arm, level + 1, 0)?;
                }
            }
            Ok(())
        }
    }
}

impl Print for DispatchBlock {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        write_dispatch_block_with(printer, self, 0, 0)
    }
}

/// Prints a dispatch block.
fn write_dispatch_block_with(
    output: &mut Printer<'_>,
    block: &DispatchBlock,
    level: usize,
    index: usize,
) -> fmt::Result {
    write_block_with(output, block, write_dispatch_instr_with, level, index)
}

// - Case analysis

impl Print for Guard {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        match self {
            Guard::Bool(value) => write!(printer, "{value}"),
            Guard::Cmp(op, _, exp) => {
                printer.write_str("(% ")?;
                op.print(printer)?;
                printer.write_char(' ')?;
                exp.print(printer)?;
                printer.write_char(')')
            }
            Guard::Sub(typ) => {
                printer.write_str("(% has type ")?;
                typ.print(printer)?;
                printer.write_char(')')
            }
            Guard::Match(pattern) => {
                printer.write_str("(% matches pattern ")?;
                pattern.print(printer)?;
                printer.write_char(')')
            }
            Guard::LetSub(typ, exp_l) => {
                printer.write_str("(% has type ")?;
                typ.print(printer)?;
                printer.write_str(", let ")?;
                exp_l.print(printer)?;
                printer.write_str(" = %)")
            }
            Guard::LetMatch(pattern, exp_l) => {
                printer.write_str("(% matches pattern ")?;
                pattern.print(printer)?;
                printer.write_str(", let ")?;
                exp_l.print(printer)?;
                printer.write_str(" = %)")
            }
            Guard::Mem(exp) => {
                printer.write_str("(% is in ")?;
                exp.print(printer)?;
                printer.write_char(')')
            }
        }
    }
}

/// Prints the arms of a case analysis, numbered from one.
fn write_cases_with<Tier>(
    output: &mut Printer<'_>,
    cases: &[Case<Tier>],
    tier_printer: TierPrinter<Tier>,
    level: usize,
) -> fmt::Result {
    for (index, case) in cases.iter().enumerate() {
        if index != 0 {
            output.write_str("\n\n")?;
        }
        write_case_with(output, case, tier_printer, level, index + 1)?;
    }
    Ok(())
}

/// Prints one arm as `Case guard` and its block.
fn write_case_with<Tier>(
    output: &mut Printer<'_>,
    case: &Case<Tier>,
    tier_printer: TierPrinter<Tier>,
    level: usize,
    index: usize,
) -> fmt::Result {
    write!(output, "{}{index}. Case ", "  ".repeat(level))?;
    write_fallible(output, case.fallible)?;
    case.guard.print(output)?;
    output.write_str("\n\n")?;
    write_block_with(output, &case.block, tier_printer, level + 1, 0)
}

// - Blocks

/// Prints a block's instructions as consecutive steps.
fn write_block_with<Tier>(
    output: &mut Printer<'_>,
    block: &Block<Tier>,
    tier_printer: TierPrinter<Tier>,
    level: usize,
    index: usize,
) -> fmt::Result {
    write_instrs_with(output, &block.instrs, tier_printer, level, index)
}

/// Prints a definition or rule-group body with its end line.
fn write_body_with<Tier>(
    output: &mut Printer<'_>,
    block: &Block<Tier>,
    tier_printer: TierPrinter<Tier>,
    level: usize,
    owner: EndOwner,
) -> fmt::Result {
    let (instrs, end_opt) = block.split_end();
    write_instrs_with(output, instrs, tier_printer, level, 0)?;
    // The end step stands unnumbered below the steps
    match end_opt {
        Some(end) => write_block_end(output, level, owner, end),
        None => Ok(()),
    }
}

/// Prints instructions as consecutive steps numbered after `index`.
fn write_instrs_with<Tier>(
    output: &mut Printer<'_>,
    instrs: &[Instr<Tier>],
    tier_printer: TierPrinter<Tier>,
    level: usize,
    index: usize,
) -> fmt::Result {
    for (offset, instr) in instrs.iter().enumerate() {
        if offset != 0 {
            output.write_str("\n\n")?;
        }
        write_instr_with(output, instr, tier_printer, false, level, index + offset + 1)?;
    }
    Ok(())
}

// - End lines
//
//   Rel,  Group(g)    -> If the above yields no result, continue with Group g.
//   Rel,  Otherwise   -> If the above yields no result, continue with Otherwise.
//   Rel,  Unmatch     -> If the above yields no result, the relation does not hold.
//   Func, Unmatch     -> If the above does not return, the function returns nothing.

/// Prints the line that says what follows when no step above concludes.
fn write_block_end(
    output: &mut Printer<'_>,
    level: usize,
    owner: EndOwner,
    end: &End,
) -> fmt::Result {
    write!(output, "\n\n{}{}, ", "  ".repeat(level), owner.lead())?;
    match end {
        End::Group(id_group) => {
            output.write_str("continue with Group ")?;
            id_group.print(output)?;
            output.write_char('.')
        }
        End::Otherwise => output.write_str("continue with Otherwise."),
        End::Unmatch => write!(output, "{}.", owner.unmatch()),
    }
}

/// Prints the otherwise block as the next step.
fn write_elseblock_opt_with<Tier>(
    output: &mut Printer<'_>,
    block: &Option<Block<Tier>>,
    tier_printer: TierPrinter<Tier>,
    level: usize,
    index: usize,
) -> fmt::Result {
    let Some(block) = block else { return Ok(()) };
    write!(output, "\n\n{}{next}. Otherwise,\n\n", "  ".repeat(level), next = index + 1)?;
    write_block_with(output, block, tier_printer, level + 1, 0)
}

// - Table rows

impl Print for TableRow {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        printer.write_str("\n  Row : ")?;
        printer.separated(&self.exps_input, ", ")?;
        printer.write_str(" -> ")?;
        self.exp.print(printer)?;
        printer.write_str(":\n\n")?;
        write_group_block_with(printer, &self.block, 2, 0)
    }
}

impl Print for [TableRow] {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        for (index, table_row) in self.iter().enumerate() {
            if index != 0 {
                printer.write_char('\n')?;
            }
            table_row.print(printer)?;
        }
        Ok(())
    }
}

// == Type definitions

impl Print for TypDef {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        match self {
            Self::Extern(extern_typ) => {
                printer.write_str("extern syntax ")?;
                extern_typ.qid.print(printer)
            }
            Self::Defined(defined_typ) => {
                printer.write_str("syntax ")?;
                defined_typ.qid.print(printer)?;
                if !defined_typ.tparams.is_empty() {
                    printer.write_char('<')?;
                    printer.separated(&defined_typ.tparams, ", ")?;
                    printer.write_char('>')?;
                }
                printer.write_str(" = ")?;
                defined_typ.def_typ.print(printer)
            }
        }
    }
}

// == Meta-variable definitions

impl Print for VarDef {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        printer.write_str("var ")?;
        self.qid.print(printer)?;
        printer.write_str(" : ")?;
        self.typ.print(printer)
    }
}

// == Relation definitions

impl Print for RelDef {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        match self {
            Self::Extern(relation) => {
                printer.write_str("extern relation ")?;
                relation.print(printer)
            }
            Self::Defined(relation) => {
                printer.write_str("relation ")?;
                relation.print(printer)
            }
        }
    }
}

impl Print for ExternRel {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        self.qid.print(printer)?;
        printer.write_str(": ")?;
        write_relinput(printer, &self.rel_signature, &self.exps_input)
    }
}

impl Print for DefinedRel {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        self.qid.print(printer)?;
        printer.write_str(": ")?;
        write_relinput(printer, &self.rel_signature, &self.exps_input)?;
        for var_decl in &self.vars_local {
            printer.write_str("\n  ")?;
            var_decl.print(printer)?;
        }
        printer.write_str("\n\n")?;
        write_body_with(printer, &self.block, write_dispatch_instr_with, 0, EndOwner::Rel)?;
        write_elseblock_opt_with(
            printer,
            &self.block_else_opt,
            write_dispatch_instr_with,
            0,
            self.block.split_end().0.len(),
        )
    }
}

/// Fills the input expressions into the notation at the hint's positions.
fn write_relinput(
    output: &mut Printer<'_>,
    rel_signature: &RelSignature,
    exps_input: &[Exp],
) -> fmt::Result {
    let not_typ = &rel_signature.not_typ;
    let idxs_input = rel_signature.input_hint.indices();
    assert_eq!(idxs_input.len(), exps_input.len());
    // Each notation position takes its input, or `%`
    let mixfix = notation::Mixfix::fill(Rc::clone(not_typ.node.mixop()), |index| {
        idxs_input
            .iter()
            .position(|idx_input| idx_input.node == index)
            .map(|position| &exps_input[position])
    });
    mixfix.print_with(output, |exp| items::ArgRef { arg: *exp })
}

/// Fills the output expressions into the notation at the non-input positions.
fn write_reloutput(
    output: &mut Printer<'_>,
    rel_signature: &RelSignature,
    exps_output: &[Exp],
) -> fmt::Result {
    let not_typ = &rel_signature.not_typ;
    let idxs_input = rel_signature.input_hint.indices();
    // Outputs are the positions the hint leaves
    let outputs = (0..not_typ.node.arity())
        .filter(|index| !idxs_input.iter().any(|idx_input| idx_input.node == *index))
        .collect::<Vec<_>>();
    assert_eq!(outputs.len(), exps_output.len());
    let mixfix = notation::Mixfix::fill(Rc::clone(not_typ.node.mixop()), |index| {
        outputs
            .iter()
            .position(|output| *output == index)
            .map(|position| &exps_output[position])
    });
    mixfix.print_with(output, |exp| items::ArgRef { arg: *exp })
}

// == Meta-function definitions

impl Print for MetaFuncDef {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        match self {
            Self::Extern(func) => {
                printer.write_str("extern def ")?;
                func.print(printer)
            }
            Self::Builtin(func) => {
                printer.write_str("builtin def ")?;
                func.print(printer)
            }
            Self::Table(func) => {
                printer.write_str("tbl def ")?;
                func.print(printer)
            }
            Self::Defined(func) => {
                printer.write_str("def ")?;
                func.print(printer)
            }
        }
    }
}

impl Print for ExternFunc {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        printer.write_char('$')?;
        self.qid.print(printer)?;
        if !self.tparams.is_empty() {
            printer.write_char('<')?;
            printer.separated(&self.tparams, ", ")?;
            printer.write_char('>')?;
        }
        self.params.as_slice().print(printer)
    }
}

impl Print for BuiltinFunc {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        printer.write_char('$')?;
        self.qid.print(printer)?;
        if !self.tparams.is_empty() {
            printer.write_char('<')?;
            printer.separated(&self.tparams, ", ")?;
            printer.write_char('>')?;
        }
        self.params.as_slice().print(printer)
    }
}

impl Print for TableFunc {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        printer.write_char('$')?;
        self.qid.print(printer)?;
        self.params.as_slice().print(printer)?;
        printer.write_str("\n=\n")?;
        self.rows.print(printer)
    }
}

impl Print for DefinedFunc {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        printer.write_char('$')?;
        self.qid.print(printer)?;
        if !self.tparams.is_empty() {
            printer.write_char('<')?;
            printer.separated(&self.tparams, ", ")?;
            printer.write_char('>')?;
        }
        self.params.as_slice().print(printer)?;
        for var_decl in &self.vars_local {
            printer.write_str("\n  ")?;
            var_decl.print(printer)?;
        }
        printer.write_str("\n\n")?;
        match &self.block_else_opt {
            // The otherwise clause right below the body stands in for its end line
            Some(_) => {
                let (instrs, _) = self.block.split_end();
                write_instrs_with(printer, instrs, write_group_instr_with, 0, 0)?;
            }
            None => {
                write_body_with(printer, &self.block, write_group_instr_with, 0, EndOwner::Func)?
            }
        }
        write_elseblock_opt_with(
            printer,
            &self.block_else_opt,
            write_group_instr_with,
            0,
            self.block.split_end().0.len(),
        )
    }
}

// == Definitions

impl Print for Def {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        match &self.node.node {
            DefKind::Typ(typ_def) => typ_def.print(printer),
            DefKind::Var(var_def) => var_def.print(printer),
            DefKind::Rel(rel_def) => rel_def.print(printer),
            DefKind::MetaFunc(meta_func_def) => meta_func_def.print(printer),
        }
    }
}

impl Print for [Def] {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        for (index, def) in self.iter().enumerate() {
            if index != 0 {
                printer.write_str("\n\n")?;
            }
            def.print(printer)?;
        }
        Ok(())
    }
}

// == Modules

impl Print for Module {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        printer.write_str("mod ")?;
        self.modid.print(printer)?;
        printer.write_str("\n\n")?;
        self.defs.as_slice().print(printer)
    }
}

impl Print for [Module] {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        for (index, module) in self.iter().enumerate() {
            if index != 0 {
                printer.write_str("\n\n")?;
            }
            module.print(printer)?;
        }
        Ok(())
    }
}

// == Specifications

impl Print for Spec {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        self.as_slice().print(printer)
    }
}
