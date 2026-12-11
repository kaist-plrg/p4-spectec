//! Recognize conditional bindings and hinted destructuring in prose instructions
//!
//! A let binding one variable under one iteration becomes LetEach
//! A let over case notation with a matching `prose_fields` hint becomes Destruct
//! Binding analysis has already renamed repeated binders and extracted checks
//! `if v matches C; let C(x) = v` becomes an explicit conditional binding
//! `let x? = e; check x? matches ?(_) { let ?(y) = x?; ... }` becomes a required binding
//! Hinted and iterated lets remain intact for their own rendering

use crate::lang::{
    common::Name,
    il::ast::{ListPattern, OptPattern, Pattern},
    pl::ast::{self as pl, ExpKind},
    traits::{eq::SyntaxEq, free::FreeNames},
};

// == Conditional bindings

/// Compares only plain variable references, retaining their type distinction.
fn is_same_var_exp(exp_l: &pl::Exp, exp_r: &pl::Exp) -> bool {
    matches!((&exp_l.node.node, &exp_r.node.node), (ExpKind::Name(name_l), ExpKind::Name(name_r)) if name_l.syntax_eq(name_r))
        && exp_l.node.note.syntax_eq(&exp_r.node.note)
        && exp_l.hints.node == Default::default()
        && exp_r.hints.node == Default::default()
}

/// Matches a guard to the binding shape produced by partial binding.
fn is_binding_pattern(pattern: &pl::Pattern, exp: &pl::Exp) -> bool {
    if exp.hints.node != Default::default() {
        return false;
    }
    match (pattern, &exp.node.node) {
        (Pattern::Case(mixop), ExpKind::Case(not_exp)) => not_exp.mixop().syntax_eq(mixop),
        (Pattern::List(ListPattern::Nil), ExpKind::List(exps)) => exps.is_empty(),
        (Pattern::List(ListPattern::Fixed(len)), ExpKind::List(exps)) => exps.len() == *len,
        (Pattern::List(ListPattern::Cons), ExpKind::Cons(..)) => true,
        (Pattern::Opt(OptPattern::None), ExpKind::Opt(None)) => true,
        (Pattern::Opt(OptPattern::Some), ExpKind::Opt(Some(_))) => true,
        _ => false,
    }
}

/// Checks that the subtype test accounts for the whole binding operation.
fn is_sub_binding(typ: &pl::Typ, exp_scrut: &pl::Exp, instr_let: &pl::LetInstr) -> bool {
    // Preserve narrowing casts, without inventing a cast for same-type bindings
    let same_source = match &instr_let.exp_r.node.node {
        ExpKind::DownCast(typ_cast, exp) => {
            typ.syntax_eq(typ_cast)
                && is_same_var_exp(exp, exp_scrut)
                && !exp_scrut.node.note.as_ref().syntax_eq(&typ.node)
        }
        _ => is_same_var_exp(&instr_let.exp_r, exp_scrut),
    };
    // Keep the binding's type and presentation while retaining the original test
    same_source
        && instr_let.exp_l.node.note.as_ref().syntax_eq(&typ.node)
        && instr_let.exp_r.node.note.as_ref().syntax_eq(&typ.node)
        && instr_let.exp_l.hints.node == Default::default()
}

/// Checks that the match proves the binding shape on the same typed variable.
fn is_match_binding(pattern: &pl::Pattern, exp_scrut: &pl::Exp, instr_let: &pl::LetInstr) -> bool {
    is_same_var_exp(&instr_let.exp_r, exp_scrut)
        && instr_let
            .exp_l
            .node
            .note
            .syntax_eq(&instr_let.exp_r.node.note)
        && is_binding_pattern(pattern, &instr_let.exp_l)
}

/// Finds an unhinted, noniterated leading let eligible for a conditional binding.
fn find_leading_let_instr<Tier>(block: &pl::Block<Tier>) -> Option<&pl::LetInstr> {
    let instr = block.instrs.first()?;
    if instr.hints.node != Default::default() {
        return None;
    }
    let pl::InstrKind::Let(instr_let) = &instr.node.node else { return None };
    if !instr_let.iter_instrs.is_empty() || instr_let.exp_r.hints.node != Default::default() {
        return None;
    }
    Some(instr_let)
}

/// Removes the leading let after its binding has been validated.
fn take_binding_exp<Tier>(block: &mut pl::Block<Tier>) -> pl::Exp {
    let pl::InstrKind::Let(instr_let) = block.instrs.remove(0).node.node else {
        unreachable!("validated leading let")
    };
    instr_let.exp_l
}

/// Folds a safe leading let into its subtype or pattern condition.
fn shorten_if_instr<Tier>(
    shorten_block: fn(pl::Block<Tier>) -> pl::Block<Tier>,
    mut instr_if: pl::IfInstr<Tier>,
) -> pl::InstrKind<Tier> {
    // Iterated conditions and hinted bindings keep their separate instructions
    let binding = instr_if.iter_exps.is_empty()
        && find_leading_let_instr(&instr_if.block).is_some_and(|instr_let| {
            match &instr_if.exp.node.node {
                ExpKind::Sub(exp, typ) => is_sub_binding(typ, exp, instr_let),
                ExpKind::Match(exp, pattern) => is_match_binding(pattern, exp, instr_let),
                _ => false,
            }
        });
    if !binding {
        instr_if.block = shorten_block(instr_if.block);
        return pl::InstrKind::If(instr_if);
    }
    // Move the binding into syntax before shortening the remaining body
    let exp_l = take_binding_exp(&mut instr_if.block);
    let block = shorten_block(instr_if.block);
    let dangle = instr_if.dangle;
    let fallthrough = instr_if.fallthrough;
    match instr_if.exp.node.node {
        ExpKind::Sub(exp_r, typ) => pl::InstrKind::IfLetSub(pl::IfLetSubInstr {
            target: typ,
            exp_l,
            exp_r: *exp_r,
            block,
            dangle,
            fallthrough,
        }),
        ExpKind::Match(exp_r, pattern) => pl::InstrKind::IfLetMatch(pl::IfLetMatchInstr {
            pattern,
            exp_l,
            exp_r: *exp_r,
            block,
            dangle,
            fallthrough,
        }),
        _ => unreachable!("validated conditional binding"),
    }
}

/// Folds each safe leading let into its case guard before shortening the body.
fn shorten_case_instr<Tier>(
    shorten_block: fn(pl::Block<Tier>) -> pl::Block<Tier>,
    mut instr_case: pl::CaseInstr<Tier>,
) -> pl::InstrKind<Tier> {
    for case in &mut instr_case.cases {
        // Keep guards and bindings separate unless the guard proves the binding
        let binding =
            find_leading_let_instr(&case.block).is_some_and(|instr_let| match &case.guard {
                pl::Guard::Sub(typ) => is_sub_binding(typ, &instr_case.exp, instr_let),
                pl::Guard::Match(pattern) => is_match_binding(pattern, &instr_case.exp, instr_let),
                _ => false,
            });
        if binding {
            let exp_l = take_binding_exp(&mut case.block);
            case.guard = match &case.guard {
                pl::Guard::Sub(typ) => pl::Guard::LetSub(typ.clone(), exp_l),
                pl::Guard::Match(pattern) => pl::Guard::LetMatch(pattern.clone(), exp_l),
                _ => unreachable!("validated conditional binding"),
            };
        }
        // Shorten the continuation after preserving its binding in the guard
        let block = pl::Block { instrs: std::mem::take(&mut case.block.instrs) };
        case.block = shorten_block(block);
    }
    pl::InstrKind::Case(instr_case)
}

// == Option unwraps

/// Views an expression as an option variable, `x` or `x?`, by its name.
fn as_opt_var_name(exp: &pl::Exp) -> Option<&Name> {
    match &exp.node.node {
        ExpKind::Name(name) => Some(name),
        ExpKind::Iter(exp_inner, pl::ExpIter { iter: pl::Iter::Opt, .. }) => {
            match &exp_inner.node.node {
                ExpKind::Name(name) => Some(name),
                _ => None,
            }
        }
        _ => None,
    }
}

/// An option test: its scrutinee, its body, and where a call in it goes.
type SomeTest<'a, Tier> = (&'a pl::Exp, &'a pl::Block<Tier>, &'a Option<pl::Fallthrough>);

/// Takes the option test and its body from an `if` or `check` without iterations.
fn find_some_test<Tier>(instr: &pl::Instr<Tier>) -> Option<SomeTest<'_, Tier>> {
    let (exp, block, fallthrough) = match &instr.node.node {
        pl::InstrKind::If(instr_if) if instr_if.iter_exps.is_empty() => {
            (&instr_if.exp, &instr_if.block, &instr_if.fallthrough)
        }
        pl::InstrKind::Check(instr_check) if instr_check.iter_exps.is_empty() => {
            (&instr_check.exp, &instr_check.block, &instr_check.fallthrough)
        }
        _ => return None,
    };
    let ExpKind::Match(exp_scrut, Pattern::Opt(OptPattern::Some)) = &exp.node.node else {
        return None;
    };
    Some((exp_scrut, block, fallthrough))
}

/// Checks that `let x? = e`, its test, and the unwrap in the test's body fold into one binding.
///
/// The fold hides the test and the name `x?`,
/// so the steps must fail to one place and nothing after them may read `x?`.
fn is_unwrap<Tier: FreeNames>(
    instr_let: &pl::Instr<Tier>,
    instr_test: &pl::Instr<Tier>,
    instrs_after: &[pl::Instr<Tier>],
) -> bool {
    // The option is bound by a plain let to a variable
    let pl::InstrKind::Let(let_opt) = &instr_let.node.node else { return false };
    if instr_let.hints.node != Default::default() || !let_opt.iter_instrs.is_empty() {
        return false;
    }
    let Some(name_opt) = as_opt_var_name(&let_opt.exp_l) else { return false };
    // The next step tests that very variable for a value
    let Some((exp_scrut, block, fallthrough_test)) = find_some_test(instr_test) else {
        return false;
    };
    if !as_opt_var_name(exp_scrut).is_some_and(|name| name.syntax_eq(name_opt)) {
        return false;
    }
    // The test's body opens by taking the value out
    let [instr_unwrap, instrs_cont @ ..] = block.instrs.as_slice() else { return false };
    let pl::InstrKind::Let(let_unwrap) = &instr_unwrap.node.node else { return false };
    if !matches!(let_unwrap.exp_l.node.node, ExpKind::Opt(Some(_)))
        || !as_opt_var_name(&let_unwrap.exp_r).is_some_and(|name| name.syntax_eq(name_opt))
        || !let_unwrap.iter_instrs.is_empty()
        || let_unwrap.fallthrough.is_some()
    {
        return false;
    }
    // The test fails where the binding does
    if fallthrough_test
        .as_ref()
        .is_some_and(|fallthrough| Some(fallthrough) != let_opt.fallthrough.as_ref())
    {
        return false;
    }
    // Nothing after the fold reads the option
    !instrs_cont
        .free_names()
        .union(instrs_after.free_names())
        .contains(name_opt)
}

/// Folds a validated unwrap into a conditional or required binding.
fn fold_unwrap<Tier>(
    instr_let: pl::Instr<Tier>,
    mut instr_test: pl::Instr<Tier>,
) -> pl::Instr<Tier> {
    let pl::InstrKind::Let(let_opt) = instr_let.node.node else {
        unreachable!("validated option let")
    };
    let pattern = Pattern::Opt(OptPattern::Some);
    // The folded binding fails where the let did
    instr_test.node.node = match instr_test.node.node {
        pl::InstrKind::If(mut instr_if) => {
            let exp_l = take_binding_exp(&mut instr_if.block);
            pl::InstrKind::IfLetMatch(pl::IfLetMatchInstr {
                pattern,
                exp_l,
                exp_r: let_opt.exp_r,
                block: instr_if.block,
                dangle: instr_if.dangle,
                fallthrough: let_opt.fallthrough,
            })
        }
        pl::InstrKind::Check(mut instr_check) => {
            let exp_l = take_binding_exp(&mut instr_check.block);
            pl::InstrKind::CheckLetMatch(pl::CheckLetMatchInstr {
                pattern,
                exp_l,
                exp_r: let_opt.exp_r,
                block: instr_check.block,
                fallthrough: let_opt.fallthrough,
            })
        }
        _ => unreachable!("validated option test"),
    };
    instr_test
}

/// Folds each `let x? = e` followed by its option test into one binding.
///
/// Binding analysis lowers `-- if ?(y) = e` to
/// `let x? = e; check x? matches ?(_) { let ?(y) = x?; ... }`,
/// which becomes `check let ?(y) = e matching ?(_) { ... }`, and likewise for `if`.
fn shorten_unwraps<Tier: FreeNames>(mut instrs: Vec<pl::Instr<Tier>>) -> Vec<pl::Instr<Tier>> {
    let mut idx = 0;
    while idx + 1 < instrs.len() {
        if is_unwrap(&instrs[idx], &instrs[idx + 1], &instrs[idx + 2..]) {
            let instr_test = instrs.remove(idx + 1);
            let instr_let = instrs.remove(idx);
            instrs.insert(idx, fold_unwrap(instr_let, instr_test));
        }
        idx += 1;
    }
    instrs
}

// == Let-each

/// Folds `(let t = e)*{p <- p*, t -> t*}` binding one variable into a let-each.
///
/// The renderer shows it in one sentence:
/// "Let t* be e, for each p in p*".
fn shorten_let_each<Tier>(instr: &mut pl::Instr<Tier>) {
    let pl::InstrKind::Let(pl::LetInstr { exp_l, exp_r, iter_instrs, fallthrough }) =
        &instr.node.node
    else {
        return;
    };
    // One iteration whose only output is the bound variable itself
    let [iter_instr] = iter_instrs.as_slice() else {
        return;
    };
    let pl::ExpKind::Name(name) = &exp_l.node.node else {
        return;
    };
    let [var] = iter_instr.vars_bind.as_slice() else {
        return;
    };
    if !var.name.syntax_eq(name) {
        return;
    }
    let iter = pl::EachIter { iter: iter_instr.iter, vars_bound: iter_instr.vars_bound.clone() };
    instr.node.node = pl::InstrKind::LetEach(pl::LetEachInstr {
        var: var.clone(),
        exp_r: exp_r.clone(),
        iter,
        fallthrough: fallthrough.clone(),
    });
}

// == Destructuring

/// Whether a bound expression is shown; `_`-prefixed names are hidden.
fn visible(exp: &pl::Exp) -> bool {
    match &exp.node.node {
        pl::ExpKind::Name(name) => !name.id().node.starts_with('_'),
        pl::ExpKind::Iter(exp_inner, _) => visible(exp_inner),
        _ => true,
    }
}

/// Folds `let C(x, y) = e` with a `prose_fields` hint into a destructuring.
///
/// Under one iteration, every field must be a variable the iteration collects:
/// `(let C(_t, t) = p)*{p <- p*, _t -> _t*, t -> t*}` becomes a destruct-each,
/// which the renderer shows as "Let t* be the type of p, for each p in p*".
fn shorten_destruct<Tier>(instr: &mut pl::Instr<Tier>) {
    let Some(field_names) = instr
        .hints
        .node
        .prose_fields
        .as_ref()
        .map(|hint| hint.node.as_slice())
    else {
        return;
    };
    let pl::InstrKind::Let(pl::LetInstr { exp_l, exp_r, iter_instrs, fallthrough }) =
        &instr.node.node
    else {
        return;
    };
    let pl::ExpKind::Case(not_exp) = &exp_l.node.node else {
        return;
    };
    let exps = not_exp.args();
    // Field names must match the arity and something must be visible
    if exps.len() != field_names.len() || exps.iter().all(|exp| !visible(exp)) {
        return;
    }
    let names = exps
        .iter()
        .zip(field_names)
        .map(|(exp, name)| visible(exp).then(|| name.node.clone()));
    // Destructure directly, or once per element of a single iteration
    let instr_kind = match iter_instrs.as_slice() {
        [] => shorten_destruct_instr(exps, names, exp_r, fallthrough),
        [iter_instr] => {
            let Some(instr_kind) =
                shorten_destruct_each_instr(exps, names, exp_r, iter_instr, fallthrough)
            else {
                return;
            };
            instr_kind
        }
        _ => return,
    };
    instr.node.node = instr_kind;
}

/// Pairs each field name with its pattern.
fn shorten_destruct_instr<Tier>(
    exps: &[pl::Exp],
    names: impl Iterator<Item = Option<String>>,
    exp_r: &pl::Exp,
    fallthrough: &Option<pl::Fallthrough>,
) -> pl::InstrKind<Tier> {
    let bindings = names.zip(exps.iter().cloned()).collect();
    pl::InstrKind::Destruct(pl::DestructInstr {
        bindings,
        exp: exp_r.clone(),
        fallthrough: fallthrough.clone(),
    })
}

/// Pairs each field name with the collected variable the field binds.
///
/// Fails unless every field is a variable and the iteration collects exactly those.
fn shorten_destruct_each_instr<Tier>(
    exps: &[pl::Exp],
    names: impl Iterator<Item = Option<String>>,
    exp_r: &pl::Exp,
    iter_instr: &pl::InstrIter,
    fallthrough: &Option<pl::Fallthrough>,
) -> Option<pl::InstrKind<Tier>> {
    // Each field must be a variable the iteration collects
    let fields: Vec<_> = exps
        .iter()
        .zip(names)
        .map(|(exp, name)| {
            let pl::ExpKind::Name(name_exp) = &exp.node.node else {
                return None;
            };
            let var = iter_instr
                .vars_bind
                .iter()
                .find(|var| var.name.syntax_eq(name_exp))?;
            Some((name, var.clone()))
        })
        .collect::<Option<_>>()?;
    // The iteration must collect nothing else
    if fields.len() != iter_instr.vars_bind.len() {
        return None;
    }
    let iter = pl::EachIter { iter: iter_instr.iter, vars_bound: iter_instr.vars_bound.clone() };
    Some(pl::InstrKind::DestructEach(pl::DestructEachInstr {
        fields,
        exp: exp_r.clone(),
        iter,
        fallthrough: fallthrough.clone(),
    }))
}

// - Dispatch instruction

/// Shortens a dispatch-tier instruction.
fn shorten_dispatch_instr(mut instr: pl::Instr<pl::DispatchInstr>) -> pl::Instr<pl::DispatchInstr> {
    shorten_destruct(&mut instr);
    shorten_let_each(&mut instr);
    instr.node.node = shorten_dispatch_instr_kind(instr.node.node);
    instr
}

/// Recurses into the blocks of a dispatch-tier instruction.
fn shorten_dispatch_instr_kind(
    instr_kind: pl::InstrKind<pl::DispatchInstr>,
) -> pl::InstrKind<pl::DispatchInstr> {
    match instr_kind {
        pl::InstrKind::If(instr_if) => shorten_if_instr(shorten_dispatch_block, instr_if),
        pl::InstrKind::IfLetSub(mut instr) => {
            instr.block = shorten_dispatch_block(instr.block);
            pl::InstrKind::IfLetSub(instr)
        }
        pl::InstrKind::IfLetMatch(mut instr) => {
            instr.block = shorten_dispatch_block(instr.block);
            pl::InstrKind::IfLetMatch(instr)
        }
        pl::InstrKind::Check(mut instr_check) => {
            instr_check.block = shorten_dispatch_block(instr_check.block);
            pl::InstrKind::Check(instr_check)
        }
        pl::InstrKind::CheckLetMatch(mut instr) => {
            instr.block = shorten_dispatch_block(instr.block);
            pl::InstrKind::CheckLetMatch(instr)
        }
        pl::InstrKind::Hold(mut instr_hold) => {
            instr_hold.hold_case = shorten_dispatch_hold_case(instr_hold.hold_case);
            pl::InstrKind::Hold(instr_hold)
        }
        pl::InstrKind::Case(instr_case) => shorten_case_instr(shorten_dispatch_block, instr_case),
        pl::InstrKind::Tier(instr_tier) => {
            let tier = shorten_dispatch_tier(instr_tier.tier);
            pl::InstrKind::Tier(pl::TierInstr { tier })
        }
        // Leaves have no blocks
        kind @ (pl::InstrKind::Let(_)
        | pl::InstrKind::LetEach(_)
        | pl::InstrKind::Debug(_)
        | pl::InstrKind::Destruct(_)
        | pl::InstrKind::DestructEach(_)) => kind,
    }
}

/// Shortens a dispatch block and its nested bodies.
fn shorten_dispatch_block(block: pl::DispatchBlock) -> pl::DispatchBlock {
    let instrs = shorten_unwraps(block.instrs)
        .into_iter()
        .map(shorten_dispatch_instr)
        .collect();
    pl::Block { instrs }
}

// - Holding condition

/// Recurses into a hold's branches.
fn shorten_dispatch_hold_case(
    hold_case: pl::HoldCase<pl::DispatchInstr>,
) -> pl::HoldCase<pl::DispatchInstr> {
    match hold_case {
        pl::HoldCase::Both(block_hold, block_not_hold) => {
            let block_hold = shorten_dispatch_block(block_hold);
            let block_not_hold = shorten_dispatch_block(block_not_hold);
            pl::HoldCase::Both(block_hold, block_not_hold)
        }
        pl::HoldCase::Hold(block, dangle) => {
            let block = shorten_dispatch_block(block);
            pl::HoldCase::Hold(block, dangle)
        }
        pl::HoldCase::NotHold(block, dangle) => {
            let block = shorten_dispatch_block(block);
            pl::HoldCase::NotHold(block, dangle)
        }
    }
}

// - Tier instruction

/// Recurses into a rule group's body or a route's arms.
fn shorten_dispatch_tier(instr_dispatch: pl::DispatchInstr) -> pl::DispatchInstr {
    match instr_dispatch {
        pl::DispatchInstr::Group(mut instr_group) => {
            instr_group.block = shorten_group_block(instr_group.block);
            pl::DispatchInstr::Group(instr_group)
        }
        pl::DispatchInstr::Route(mut instr_route) => {
            let mut blocks = Vec::with_capacity(instr_route.blocks.len());
            for block in instr_route.blocks {
                blocks.push(shorten_dispatch_block(block));
            }
            instr_route.blocks = blocks;
            pl::DispatchInstr::Route(instr_route)
        }
    }
}

// - Group instruction

/// Shortens a group-tier instruction.
fn shorten_group_instr(mut instr: pl::Instr<pl::GroupInstr>) -> pl::Instr<pl::GroupInstr> {
    shorten_destruct(&mut instr);
    shorten_let_each(&mut instr);
    instr.node.node = shorten_group_instr_kind(instr.node.node);
    instr
}

/// Recurses into the blocks of a group-tier instruction.
fn shorten_group_instr_kind(
    instr_kind: pl::InstrKind<pl::GroupInstr>,
) -> pl::InstrKind<pl::GroupInstr> {
    match instr_kind {
        pl::InstrKind::If(instr_if) => shorten_if_instr(shorten_group_block, instr_if),
        pl::InstrKind::IfLetSub(mut instr) => {
            instr.block = shorten_group_block(instr.block);
            pl::InstrKind::IfLetSub(instr)
        }
        pl::InstrKind::IfLetMatch(mut instr) => {
            instr.block = shorten_group_block(instr.block);
            pl::InstrKind::IfLetMatch(instr)
        }
        pl::InstrKind::Check(mut instr_check) => {
            instr_check.block = shorten_group_block(instr_check.block);
            pl::InstrKind::Check(instr_check)
        }
        pl::InstrKind::CheckLetMatch(mut instr) => {
            instr.block = shorten_group_block(instr.block);
            pl::InstrKind::CheckLetMatch(instr)
        }
        pl::InstrKind::Hold(mut instr_hold) => {
            instr_hold.hold_case = shorten_group_hold_case(instr_hold.hold_case);
            pl::InstrKind::Hold(instr_hold)
        }
        pl::InstrKind::Case(instr_case) => shorten_case_instr(shorten_group_block, instr_case),
        pl::InstrKind::Tier(instr_tier) => {
            let tier = shorten_group_tier(instr_tier.tier);
            pl::InstrKind::Tier(pl::TierInstr { tier })
        }
        // Leaves have no blocks
        kind @ (pl::InstrKind::Let(_)
        | pl::InstrKind::LetEach(_)
        | pl::InstrKind::Debug(_)
        | pl::InstrKind::Destruct(_)
        | pl::InstrKind::DestructEach(_)) => kind,
    }
}

/// Shortens a group block and its nested bodies.
fn shorten_group_block(block: pl::GroupBlock) -> pl::GroupBlock {
    let instrs = shorten_unwraps(block.instrs)
        .into_iter()
        .map(shorten_group_instr)
        .collect();
    pl::Block { instrs }
}

// - Holding condition

/// Recurses into a hold's branches.
fn shorten_group_hold_case(
    hold_case: pl::HoldCase<pl::GroupInstr>,
) -> pl::HoldCase<pl::GroupInstr> {
    match hold_case {
        pl::HoldCase::Both(block_hold, block_not_hold) => {
            let block_hold = shorten_group_block(block_hold);
            let block_not_hold = shorten_group_block(block_not_hold);
            pl::HoldCase::Both(block_hold, block_not_hold)
        }
        pl::HoldCase::Hold(block, dangle) => {
            let block = shorten_group_block(block);
            pl::HoldCase::Hold(block, dangle)
        }
        pl::HoldCase::NotHold(block, dangle) => {
            let block = shorten_group_block(block);
            pl::HoldCase::NotHold(block, dangle)
        }
    }
}

// - Tier instruction

/// Recurses into a backtrack's arms; other group instructions have no blocks.
fn shorten_group_tier(instr_group: pl::GroupInstr) -> pl::GroupInstr {
    match instr_group {
        pl::GroupInstr::Backtrack(mut instr_backtrack) => {
            let mut blocks = Vec::with_capacity(instr_backtrack.blocks.len());
            for block in instr_backtrack.blocks {
                blocks.push(shorten_group_block(block));
            }
            instr_backtrack.blocks = blocks;
            pl::GroupInstr::Backtrack(instr_backtrack)
        }
        instr_group @ (pl::GroupInstr::Result(_)
        | pl::GroupInstr::Return(_)
        | pl::GroupInstr::Rule(_)) => instr_group,
    }
}

// == Relation definitions

/// Shortens a defined relation's blocks.
fn shorten_rel_def(def_rel: pl::RelDef) -> pl::RelDef {
    match def_rel {
        pl::RelDef::Defined(mut def_rel) => {
            def_rel.block = shorten_dispatch_block(def_rel.block);
            def_rel.block_else_opt = def_rel.block_else_opt.map(shorten_dispatch_block);
            pl::RelDef::Defined(def_rel)
        }
        pl::RelDef::Extern(def_rel) => pl::RelDef::Extern(def_rel),
    }
}

// == Meta-function definitions

/// Shortens table rows and defined function blocks.
fn shorten_func_def(def_func: pl::MetaFuncDef) -> pl::MetaFuncDef {
    match def_func {
        pl::MetaFuncDef::Table(mut def_func) => {
            for row in &mut def_func.rows {
                let block = pl::Block { instrs: std::mem::take(&mut row.block.instrs) };
                row.block = shorten_group_block(block);
            }
            pl::MetaFuncDef::Table(def_func)
        }
        pl::MetaFuncDef::Defined(mut def_func) => {
            def_func.block = shorten_group_block(def_func.block);
            def_func.block_else_opt = def_func.block_else_opt.map(shorten_group_block);
            pl::MetaFuncDef::Defined(def_func)
        }
        def_func @ (pl::MetaFuncDef::Extern(_) | pl::MetaFuncDef::Builtin(_)) => def_func,
    }
}

// == Definitions

/// Shortens one definition.
fn shorten_def(mut def: pl::Def) -> pl::Def {
    def.node.node = shorten_def_kind(def.node.node);
    def
}

/// Shortens relations and functions; types and variables have no blocks.
fn shorten_def_kind(def_kind: pl::DefKind) -> pl::DefKind {
    match def_kind {
        pl::DefKind::Rel(def_rel) => {
            let def_rel = shorten_rel_def(def_rel);
            pl::DefKind::Rel(def_rel)
        }
        pl::DefKind::MetaFunc(def_func) => {
            let def_func = shorten_func_def(def_func);
            pl::DefKind::MetaFunc(def_func)
        }
        kind @ (pl::DefKind::Typ(_) | pl::DefKind::Var(_)) => kind,
    }
}

// == Modules

/// Shortens every definition of one module.
fn shorten_module(mut module: pl::Module) -> pl::Module {
    module.defs = module.defs.into_iter().map(shorten_def).collect();
    module
}

// == Entry point

/// Applies the shorthands to every definition.
pub(super) fn shorten_spec(spec: pl::Spec) -> pl::Spec {
    spec.into_iter().map(shorten_module).collect()
}
