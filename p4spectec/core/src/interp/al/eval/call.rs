//! AL invocation and ordered candidate selection
//!
//! `invoke_rel` and `invoke_func` look the callee up,
//! serve it from the cache when eligible, and dispatch on its kind:
//! extern and builtin calls go to the host,
//! table rows and clauses are tried as candidates,
//! rule paths of a defined relation likewise, then the otherwise group.
//! A candidate that preparation ended with a tail call yields `TailCall`;
//! the invoker then swaps in the new callee and loops instead of recursing,
//! remembering the caller so a failure still shows the whole call chain.
//! With `guard` on, inputs and outputs are type-checked at the boundary.

use std::{borrow::Cow, rc::Rc};

use crate::lang::common::source::Span;

use crate::lang::{
    data::{arena::Arena, callable::Callable, frame::FrameLayout, value::flat::Value},
    hints::input,
    traits::print::Print,
};

use crate::lang::al::prepared as ast;

use crate::diagnostic::{Diagnostic, Label, Report};

use crate::runtime::ops::{typ, value};

use crate::runner::{Extern, Interface, RunnerContext, SideEffect};

use crate::interp::shared::{
    backtrack::{self, Backtrack, WithFrame, fatal, ok, unmatch, unwrap, unwrap_from_result},
    cache::CallKey,
    context::ReadContext,
    error,
    eval::{
        assign::assign_tparams,
        tail::{eval_tail_func, eval_tail_rel},
    },
};

use super::super::{
    AlInterp,
    backtrack::{choose_deterministic, choose_sequential},
    context::Context,
};

use super::{assign, expr, prem::eval_prems};

// = Invocation results

/// What a function candidate produced: a value, or a tail call to make.
enum FuncOutcome {
    Return(Value),
    TailCall(ast::QId, Vec<ast::Typ>, Vec<Value>),
}

/// What a relation candidate produced: outputs, or a tail call to make.
enum RelOutcome {
    Result(Vec<Value>),
    TailCall(ast::QId, Vec<Value>),
}

// = Input and output checks

/// Checks the input count and, with `guard`, the input types.
pub(in crate::interp::al) fn check_rel_inputs(
    arena: &Arena,
    ctx: &Context<'_>,
    qid: &ast::QId,
    values: &[Value],
    guard: bool,
) -> Backtrack<()> {
    let rel = unwrap_from_result!(ctx.find_rel(qid), &qid.id.span);
    // Extern and defined relations share the signature shape
    let (not_typ, inputs) = match rel {
        ast::RelDef::Extern(rel) => (&rel.not_typ, &rel.input_hint),
        ast::RelDef::Defined(rel) => (&rel.not_typ, &rel.input_hint),
    };
    // Always check the input count, even without type guards
    unwrap!(backtrack::check(inputs.indices().len() == values.len(), qid.id.span, || {
        error::guard::relation_input_arity_mismatch(inputs.indices().len(), values.len())
    }));
    if !guard {
        return ok!(());
    }
    // Input types are the notation arguments the hint selects
    let typs = not_typ.node.args();
    let typs = inputs
        .indices()
        .iter()
        .map(|idx| typs[idx.node].clone())
        .collect::<Vec<_>>();
    check_values(arena, ctx, qid.id.span, &typs, values, || {
        error::guard::relation_input_type_mismatch(Print::to_string(qid))
    })
}

/// Checks argument counts and, with `guard`, the argument types.
pub(in crate::interp::al) fn check_func_inputs(
    arena: &Arena,
    ctx: &Context<'_>,
    qid: &ast::QId,
    targs: &[ast::Typ],
    values: &[Value],
    guard: bool,
) -> Backtrack<()> {
    let typ = unwrap_from_result!(ctx.find_func_typ(qid), &qid.id.span);
    // Check type and value argument counts before binding them
    unwrap!(backtrack::check(typ.tparams.len() == targs.len(), qid.id.span, || {
        error::call::type_argument_arity_mismatch(typ.tparams.len(), targs.len())
    }));
    unwrap!(backtrack::check(typ.typs_params.len() == values.len(), qid.id.span, || {
        error::guard::function_input_arity_mismatch(typ.typs_params.len(), values.len())
    }));
    if !guard {
        return ok!(());
    }
    // Bind type arguments before checking parameter types
    let ctx_local = unwrap!(assign_tparams(ctx.localize(), &typ.tparams, targs, &qid.id.span));
    // Parameter types resolve against the bound type parameters
    check_values(arena, &ctx_local, qid.id.span, &typ.typs_params, values, || {
        error::guard::function_input_type_mismatch(Print::to_string(qid))
    })
}

/// Checks each value against its type, failing with `error`.
fn check_values(
    arena: &Arena,
    ctx: &Context<'_>,
    span: Span,
    typs: &[ast::Typ],
    values: &[Value],
    diagnostic: impl FnOnce() -> Diagnostic,
) -> Backtrack<()> {
    // Subtyping resolves type names and function types through the context
    let find_typdef_opt = |name: &ast::Name| ctx.find_typdef_opt(name);
    let find_host_typdef_opt = |name: &ast::Name| ctx.find_host_typdef_opt(name);
    let find_func = |qid: &ast::QId| ctx.find_func_typ(qid).ok();
    // Check all values against their types at once
    let matches = unwrap_from_result!(
        value::subs(arena, &find_typdef_opt, &find_host_typdef_opt, &find_func, typs, values),
        &span
    );
    backtrack::check(matches, span, diagnostic)
}

/// Type-checks a function result with the type parameters substituted.
fn check_func_output(
    arena: &Arena,
    ctx: &Context<'_>,
    name: &ast::Name,
    tparams: &[ast::TParam],
    typ: &ast::Typ,
    targs: &[ast::Typ],
    value: &Value,
) -> Backtrack<()> {
    let span = name.id().span;
    // Substitute the type arguments into the declared result type
    let theta = unwrap_from_result!(typ::Theta::from_lists(tparams, targs), &span);
    let typ = unwrap_from_result!(typ::subst_typ(&|id| theta.get(id), typ), &span);
    // Check the single result
    check_values(arena, ctx, span, &[typ], std::slice::from_ref(value), || {
        error::guard::function_output_type_mismatch(Print::to_string(name))
    })
}

// = Cache eligibility

/// Whether a relation call may be memoized: caching on, relation defined.
pub(in crate::interp::al) fn cache_rel<Iface: Interface, Ext: Extern>(
    runner_ctx: &RunnerContext<'_, AlInterp, Iface, Ext>,
    ctx: &Context<'_>,
    qid: &ast::QId,
) -> bool {
    runner_ctx.interp().config.cache && matches!(ctx.find_rel(qid), Ok(ast::RelDef::Defined(_)))
}

/// Whether a function call may be memoized: caching on, definition not extern.
///
/// Calls through function parameters and with function-valued arguments
/// name global definitions, so they are keyed by those definitions too.
pub(in crate::interp::al) fn cache_func<Iface: Interface, Ext: Extern>(
    runner_ctx: &RunnerContext<'_, AlInterp, Iface, Ext>,
    func: &ast::MetaFuncDef,
) -> bool {
    runner_ctx.interp().config.cache && !matches!(func, ast::MetaFuncDef::Extern(_))
}

// = Relation invocation

/// Invokes a relation, looping through tail calls and memoizing pure results.
pub fn invoke_rel<Iface: Interface, Ext: Extern>(
    runner_ctx: &mut RunnerContext<'_, AlInterp, Iface, Ext>,
    ctx: &Context<'_>,
    qid: &ast::QId,
    values: &[Value],
) -> Backtrack<Vec<Value>> {
    let mut qid = Cow::Borrowed(qid);
    let mut values = Cow::Borrowed(values);
    // Retain tail callers to reconstruct the call chain on failure
    let mut qids_trace: Vec<ast::QId> = Vec::new();
    // Cache the final result for these calls unless an effect occurs
    let mut keys_cache = Vec::new();
    loop {
        // Serve from the cache when eligible
        let cache = cache_rel(runner_ctx, ctx, &qid);
        if cache
            && let Some(values) =
                runner_ctx
                    .interp()
                    .cache
                    .find_rel(runner_ctx.arena(), &qid, &values)
        {
            let values = values.clone();
            // Cached results also complete the pure callers in this chain
            for key in keys_cache {
                runner_ctx
                    .interp_mut()
                    .cache
                    .rels
                    .insert(key, values.clone());
            }
            return ok!(values);
        }
        if cache {
            keys_cache.push(CallKey::new(runner_ctx.arena(), &qid, &values));
        }
        // Track effects for memoization; grow the stack for deep recursion
        let checkpoint = runner_ctx.effect_checkpoint();
        let result = stacker::maybe_grow(64 * 1024, 1024 * 1024, || {
            match unwrap_from_result!(ctx.find_rel(&qid), &qid.id.span) {
                ast::RelDef::Extern(rel) => {
                    let values = unwrap!(invoke_extern_rel(runner_ctx, ctx, &qid, rel, &values));
                    ok!(RelOutcome::Result(values))
                }
                ast::RelDef::Defined(rel) => {
                    invoke_defined_rel(runner_ctx, ctx, &qid, rel, &values)
                }
            }
        });
        if runner_ctx.effect_since(checkpoint) == SideEffect::Impure {
            // An effect invalidates this prefix and every earlier tail caller
            keys_cache.clear();
        }
        // Nest failures under this call and then under the tail-calling callers
        let mut result =
            result.with_frame(qid.id.span, || error::trace::message_rel_invocation(&qid));
        if result.is_err() {
            for qid in qids_trace.iter().rev() {
                result =
                    result.with_frame(qid.id.span, || error::trace::message_rel_invocation(qid));
            }
        }
        // Fatal errors and mismatches leave the loop here
        match unwrap!(result) {
            // Memoize a pure result
            RelOutcome::Result(values) => {
                for key in keys_cache {
                    runner_ctx
                        .interp_mut()
                        .cache
                        .rels
                        .insert(key, values.clone());
                }
                return ok!(values);
            }
            // Tail call: remember this callee for the trace and loop
            RelOutcome::TailCall(qid_tail, values_tail) => {
                qids_trace.push(qid.into_owned());
                qid = Cow::Owned(qid_tail);
                values = Cow::Owned(values_tail);
            }
        }
    }
}

// - Extern relation

/// Calls a host relation, recording its effect and guarding its outputs.
fn invoke_extern_rel<Iface: Interface, Ext: Extern>(
    runner_ctx: &mut RunnerContext<'_, AlInterp, Iface, Ext>,
    ctx: &Context<'_>,
    qid: &ast::QId,
    rel: &ast::ExternRel,
    values: &[Value],
) -> Backtrack<Vec<Value>> {
    // Dispatch by the definition's name, recording effects before the result
    let result = runner_ctx.call_extern_rel(&rel.qid.id.node, values);
    // Attach the call site to fatal host failures
    let values = unwrap!(result.map_err(|failure| failure.with_span(&qid.id.span)));
    // Check the number of extern outputs before assigning them
    let len = rel.not_typ.node.args().len() - rel.input_hint.indices().len();
    unwrap!(backtrack::check(len == values.len(), qid.id.span, || {
        error::guard::relation_output_arity_mismatch(len, values.len())
    }));
    if runner_ctx.interp().config.guard {
        // Output types are the notation arguments the hint leaves
        let typs = rel.not_typ.node.args().to_vec();
        let (_, typs) = input::split(&rel.input_hint, typs).expect("input hint must fit relation");
        unwrap!(check_values(runner_ctx.arena(), ctx, qid.id.span, &typs, &values, || {
            error::guard::relation_output_type_mismatch(Print::to_string(qid))
        }));
    }
    ok!(values)
}

// - Defined relation

/// Runs one rule path: bind inputs, check premises, then conclude with its result.
fn eval_rule_path<Iface: Interface, Ext: Extern>(
    runner_ctx: &mut RunnerContext<'_, AlInterp, Iface, Ext>,
    ctx: &Context<'_>,
    layout: &Rc<FrameLayout>,
    rule_match: &ast::RuleMatch,
    path: &ast::RulePath,
    values: &[Value],
) -> Backtrack<RelOutcome> {
    // Input count must match the rule's input patterns
    assert_eq!(rule_match.exps_input.len(), values.len(), "validated rule input arity");
    // Inputs bind into a fresh frame for the rule
    let mut ctx = ctx.localize_with_layout(layout);
    unwrap!(assign::assign_exps(runner_ctx.arena_mut(), &mut ctx, &rule_match.exps_input, values));
    // Shared premises of the group, then the path's own
    let ctx = unwrap!(eval_prems(runner_ctx, ctx, &rule_match.prems));
    let ctx = unwrap!(eval_prems(runner_ctx, ctx, &path.prems));
    // The result evaluates in the extended context
    match &path.res {
        // The values finish the relation
        ast::RelResult::Values(exps) => {
            ok!(RelOutcome::Result(unwrap!(expr::eval_exps(runner_ctx, &ctx, exps))))
        }
        // A tail call goes to the invoker loop
        ast::RelResult::Tail(tail) => {
            let (qid, values) = unwrap!(eval_tail_rel(runner_ctx, &ctx, tail));
            ok!(RelOutcome::TailCall(qid, values))
        }
    }
}

/// Tries the rule paths in order or all at once, then the otherwise group.
fn invoke_defined_rel<Iface: Interface, Ext: Extern>(
    runner_ctx: &mut RunnerContext<'_, AlInterp, Iface, Ext>,
    ctx: &Context<'_>,
    qid: &ast::QId,
    rel: &ast::DefinedRel,
    values: &[Value],
) -> Backtrack<RelOutcome> {
    let det = runner_ctx.interp().config.det;
    // Flatten the groups into (group, path) candidates
    let paths: Vec<_> = rel
        .rule_groups
        .iter()
        .flat_map(|group| {
            group
                .def
                .node
                .rule_paths
                .iter()
                .map(move |path| (group, path))
        })
        .collect();
    // Evaluate each candidate in its group's frame, without adding a rule-path frame
    let mut evaluate = |&(group, path): &(&Callable<ast::RuleGroup>, &ast::RulePath)| {
        eval_rule_path(runner_ctx, ctx, &group.layout, &group.def.node.rule_match, path, values)
    };
    // Deterministic mode rejects two matching paths
    let result = if det {
        choose_deterministic(paths, &mut evaluate, |(group_a, path_a), (group_b, path_b)| {
            let diagnostic = error::call::relation_nondeterministic(
                Print::to_string(qid),
                group_a.def.node.id.node.to_string(),
                path_a.id.node.to_string(),
                group_b.def.node.id.node.to_string(),
                path_b.id.node.to_string(),
            )
            .with_label(Label::primary(&qid.id.span, ""));
            Box::new(Report::from(diagnostic))
        })
    // Sequential mode takes the first matching path
    } else {
        choose_sequential(paths, &mut evaluate)
    };
    match result {
        // A match is the answer
        ok!(result) => ok!(result),
        // A fatal error aborts
        fatal!(errors) => fatal!(errors),
        // No path matched: the otherwise group is the fallback
        unmatch!(errors) => match &rel.else_group {
            // The otherwise group runs like any path
            Some(group) => eval_rule_path(
                runner_ctx,
                ctx,
                &group.layout,
                &group.def.node.rule_match,
                &group.def.node.rule_path,
                values,
            ),
            // No fallback: propagate the selected mismatches
            None => unmatch!(errors),
        },
    }
}

// = Function invocation

/// Invokes a function, looping through tail calls and memoizing pure results.
pub fn invoke_func<Iface: Interface, Ext: Extern>(
    runner_ctx: &mut RunnerContext<'_, AlInterp, Iface, Ext>,
    ctx: &Context<'_>,
    name: &ast::Name,
    targs: &[ast::Typ],
    values: &[Value],
) -> Backtrack<Value> {
    // A call through a function parameter invokes the global definition its value names
    let mut qid_def = ctx.resolve_func(runner_ctx.arena(), name);
    let mut name = Cow::Borrowed(name);
    let mut targs = Cow::Borrowed(targs);
    let mut values = Cow::Borrowed(values);
    // Retain tail callers and type arguments for failure traces
    let mut calls_trace: Vec<(ast::Name, Vec<ast::Typ>)> = Vec::new();
    // Cache the final result for these calls unless an effect occurs
    let mut keys_cache = Vec::new();
    loop {
        // Serve from the cache when eligible, keyed by the global definition
        let cache = matches!(ctx.find_func(&qid_def), Ok(func) if cache_func(runner_ctx, func));
        if cache
            && let Some(value) =
                runner_ctx
                    .interp()
                    .cache
                    .find_func(runner_ctx.arena(), &qid_def, &values)
        {
            let value = *value;
            // Cached results also complete the pure callers in this chain
            for key in keys_cache {
                runner_ctx.interp_mut().cache.funcs.insert(key, value);
            }
            return ok!(value);
        }
        if cache {
            keys_cache.push(CallKey::new(runner_ctx.arena(), &qid_def, &values));
        }
        // Track effects for memoization; grow the stack for deep recursion
        let checkpoint = runner_ctx.effect_checkpoint();
        let result = stacker::maybe_grow(64 * 1024, 1024 * 1024, || {
            let func = unwrap_from_result!(ctx.find_func(&qid_def), &name.id().span);
            match func.as_ref() {
                ast::MetaFuncDef::Extern(func) => ok!(FuncOutcome::Return(unwrap!(
                    invoke_extern_func(runner_ctx, ctx, &name, func, &targs, &values)
                ))),
                ast::MetaFuncDef::Builtin(func) => ok!(FuncOutcome::Return(unwrap!(
                    invoke_builtin_func(runner_ctx, ctx, &name, func, &targs, &values)
                ))),
                ast::MetaFuncDef::Table(func) => invoke_table_func(runner_ctx, ctx, func, &values),
                ast::MetaFuncDef::Defined(func) => {
                    invoke_defined_func(runner_ctx, ctx, func, &targs, &values)
                }
            }
        });
        if runner_ctx.effect_since(checkpoint) == SideEffect::Impure {
            // An effect invalidates this prefix and every earlier tail caller
            keys_cache.clear();
        }
        // Nest failures under this call and then under the tail-calling callers
        let mut result = result
            .with_frame(name.id().span, || error::trace::message_func_invocation(&name, &targs));
        if result.is_err() {
            for (name, targs) in calls_trace.iter().rev() {
                result = result.with_frame(name.id().span, || {
                    error::trace::message_func_invocation(name, targs)
                });
            }
        }
        // Fatal errors and mismatches leave the loop here
        match unwrap!(result) {
            // Memoize a pure result
            FuncOutcome::Return(value) => {
                for key in keys_cache {
                    runner_ctx.interp_mut().cache.funcs.insert(key, value);
                }
                return ok!(value);
            }
            // Tail call: remember this callee for the trace and loop
            FuncOutcome::TailCall(qid_tail, targs_tail, values_tail) => {
                calls_trace.push((name.into_owned(), targs.into_owned()));
                // Tail calls already name global definitions
                qid_def = qid_tail.clone();
                name = Cow::Owned(ast::Name::Qualified(qid_tail));
                targs = Cow::Owned(targs_tail);
                values = Cow::Owned(values_tail);
            }
        }
    }
}

// - Extern function

/// Calls a host function, recording its effect and guarding its result.
fn invoke_extern_func<Iface: Interface, Ext: Extern>(
    runner_ctx: &mut RunnerContext<'_, AlInterp, Iface, Ext>,
    ctx: &Context<'_>,
    name: &ast::Name,
    extern_func: &ast::ExternFunc,
    targs: &[ast::Typ],
    values: &[Value],
) -> Backtrack<Value> {
    // Dispatch by the definition's name, recording effects before the result
    let result = runner_ctx.call_extern_func(&extern_func.qid.id.node, &[], values);
    // Attach the call site to fatal host failures
    let value = unwrap!(result.map_err(|failure| failure.with_span(&name.id().span)));
    // Guard the result against the declared type
    if runner_ctx.interp().config.guard {
        unwrap!(check_func_output(
            runner_ctx.arena(),
            ctx,
            name,
            &extern_func.tparams,
            &extern_func.typ,
            targs,
            &value
        ));
    }
    ok!(value)
}

// - Builtin function

/// Calls a builtin, propagating every failure as fatal.
fn invoke_builtin_func<Iface: Interface, Ext: Extern>(
    runner_ctx: &mut RunnerContext<'_, AlInterp, Iface, Ext>,
    ctx: &Context<'_>,
    name: &ast::Name,
    builtin_func: &ast::BuiltinFunc,
    targs: &[ast::Typ],
    values: &[Value],
) -> Backtrack<Value> {
    // Dispatch by the definition's name at the call site, recording effects
    let id_builtin = crate::phrase!(node: builtin_func.qid.id.node.clone(), span: name.id().span);
    let result = runner_ctx.call_builtin(&id_builtin, targs, values);
    match result {
        // Guard the result against the declared type
        Ok(value) => {
            if runner_ctx.interp().config.guard {
                unwrap!(check_func_output(
                    runner_ctx.arena(),
                    ctx,
                    name,
                    &builtin_func.tparams,
                    &builtin_func.typ,
                    targs,
                    &value
                ));
            }
            ok!(value)
        }
        // Builtin failures let the caller try another candidate
        Err(failure) => Err(failure.with_span(&name.id().span)),
    }
}

// - Table function

/// Runs one table row: bind arguments, check premises, then conclude.
fn eval_table_row<Iface: Interface, Ext: Extern>(
    runner_ctx: &mut RunnerContext<'_, AlInterp, Iface, Ext>,
    ctx: &Context<'_>,
    layout: &Rc<FrameLayout>,
    table_row: &ast::TableRow,
    values: &[Value],
) -> Backtrack<FuncOutcome> {
    // Argument count must match the row
    assert_eq!(table_row.node.args.len(), values.len(), "validated table row argument arity");
    // Arguments bind into a fresh frame for the row
    let mut ctx = ctx.localize_with_layout(layout);
    unwrap!(assign::assign_args(runner_ctx.arena_mut(), &mut ctx, &table_row.node.args, values));
    // Premises, then the row concludes with its value or a tail call
    let ctx = unwrap!(eval_prems(runner_ctx, ctx, &table_row.node.prems));
    match &table_row.node.ret {
        // The value finishes the function
        ast::FuncReturn::Value(exp) => {
            ok!(FuncOutcome::Return(unwrap!(expr::eval_exp(runner_ctx, &ctx, exp))))
        }
        // A tail call goes to the invoker loop
        ast::FuncReturn::Tail(tail) => {
            let (qid, targs, values) = unwrap!(eval_tail_func(runner_ctx, &ctx, tail));
            ok!(FuncOutcome::TailCall(qid, targs, values))
        }
    }
}

/// Tries the table rows in order; the first matching row decides.
fn invoke_table_func<Iface: Interface, Ext: Extern>(
    runner_ctx: &mut RunnerContext<'_, AlInterp, Iface, Ext>,
    ctx: &Context<'_>,
    table_func: &ast::TableFunc,
    values: &[Value],
) -> Backtrack<FuncOutcome> {
    // Each row runs in its own frame
    choose_sequential(&table_func.table_rows, |table_row| {
        eval_table_row(runner_ctx, ctx, &table_row.layout, &table_row.def, values)
    })
}

// - Defined function

/// Runs one clause: bind arguments, check premises, then conclude.
fn eval_clause<Iface: Interface, Ext: Extern>(
    runner_ctx: &mut RunnerContext<'_, AlInterp, Iface, Ext>,
    ctx_tparams: &Context<'_>,
    layout: &Rc<FrameLayout>,
    clause_kind: &ast::ClauseKind,
    values: &[Value],
) -> Backtrack<FuncOutcome> {
    // Argument count must match the clause
    assert_eq!(clause_kind.args.len(), values.len(), "validated clause argument arity");
    // Arguments bind into the clause's own frame
    let mut ctx = ctx_tparams.localize_frame(layout);
    unwrap!(assign::assign_args(runner_ctx.arena_mut(), &mut ctx, &clause_kind.args, values));
    // Premises, then the clause concludes with its value or a tail call
    let ctx = unwrap!(eval_prems(runner_ctx, ctx, &clause_kind.prems));
    match &clause_kind.ret {
        // The value finishes the function
        ast::FuncReturn::Value(exp) => {
            ok!(FuncOutcome::Return(unwrap!(expr::eval_exp(runner_ctx, &ctx, exp))))
        }
        // A tail call goes to the invoker loop
        ast::FuncReturn::Tail(tail) => {
            let (qid, targs, values) = unwrap!(eval_tail_func(runner_ctx, &ctx, tail));
            ok!(FuncOutcome::TailCall(qid, targs, values))
        }
    }
}

/// Binds the type parameters, tries the clauses, then the otherwise clause.
fn invoke_defined_func<Iface: Interface, Ext: Extern>(
    runner_ctx: &mut RunnerContext<'_, AlInterp, Iface, Ext>,
    ctx: &Context<'_>,
    defined_func: &ast::DefinedFunc,
    targs: &[ast::Typ],
    values: &[Value],
) -> Backtrack<FuncOutcome> {
    // Type arguments bind once; each clause starts its own frame under them
    let ctx_tparams = unwrap!(assign_tparams(
        ctx.localize(),
        &defined_func.tparams,
        targs,
        &defined_func.qid.id.span
    ));
    let det = runner_ctx.interp().config.det;
    // Clauses are candidates by index
    let len = defined_func.clauses.len();
    let mut evaluate = |idx: &usize| {
        let clause = &defined_func.clauses[*idx];
        eval_clause(runner_ctx, &ctx_tparams, &clause.layout, &clause.def.node, values)
    };
    // Deterministic mode rejects two matching clauses
    let result = if det {
        choose_deterministic(0..len, &mut evaluate, |idx_a, idx_b| {
            let diagnostic = error::call::function_nondeterministic(
                Print::to_string(&defined_func.qid),
                idx_a,
                idx_b,
            )
            .with_label(Label::primary(&defined_func.qid.id.span, ""));
            Box::new(Report::from(diagnostic))
        })
    // Sequential mode takes the first matching clause
    } else {
        choose_sequential(0..len, &mut evaluate)
    };
    match result {
        // A match is the answer
        ok!(result) => ok!(result),
        // A fatal error aborts
        fatal!(errors) => fatal!(errors),
        // No clause matched: the otherwise clause is the fallback
        unmatch!(errors) => match &defined_func.else_clause {
            // The otherwise clause runs like any clause
            Some(clause) => eval_clause(
                runner_ctx,
                &ctx_tparams,
                &clause.layout,
                &clause.def.node.clause,
                values,
            ),
            // No fallback: propagate the selected mismatches
            None => unmatch!(errors),
        },
    }
}
