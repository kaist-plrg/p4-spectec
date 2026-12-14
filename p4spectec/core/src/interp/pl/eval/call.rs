//! PL invocation, memoization, and call-boundary checks
//!
//! `invoke_rel` and `invoke_func` look up prepared definitions,
//! serve eligible calls from the cache, and dispatch on the definition kind.
//! Defined bodies bind inputs in a fresh frame and run through `instr`.
//! Only pure results are memoized; failures retain their invocation trace.
//! A body that ends in a tail call yields `TailCall`;
//! the invoker then swaps in the new callee and loops instead of recursing,
//! remembering the caller so a failure still shows the whole call chain.
//! With `guard` enabled, host outputs and public inputs are type-checked.

use std::{borrow::Cow, rc::Rc};

use crate::lang::common::source::Span;

use crate::lang::{
    data::{arena::Arena, frame::FrameLayout, value::flat::Value},
    hints::input,
    traits::print::Print,
};

use crate::lang::pl::prepared as ast;

use crate::diagnostic::Diagnostic;

use crate::runtime::ops::{typ, value};

use crate::runner::{Extern, Interface, RunnerContext, SideEffect};

use crate::interp::shared::{
    backtrack::{self, Backtrack, WithFrame, fatal, ok, unmatch, unwrap, unwrap_from_result},
    cache::CallKey,
    context::ReadContext,
    error,
    eval::assign::assign_tparams,
};

use crate::interp::pl::{PlInterp, context::Context, flow::Flow};

use super::{
    assign::{assign_exps, assign_params},
    instr::{eval_block, eval_dispatch_block, eval_group_block, eval_group_instr},
};

// = Invocation results

/// What a function body produced: a value, or a tail call to make.
enum FuncOutcome {
    Return(Value),
    TailCall(ast::QId, Vec<ast::Typ>, Vec<Value>),
}

/// What a relation body produced: outputs, or a tail call to make.
enum RelOutcome {
    Result(Vec<Value>),
    TailCall(ast::QId, Vec<Value>),
}

// = Input and output checks

/// Checks the input count and, with `guard`, the input types.
pub(crate) fn check_rel_inputs(
    arena: &Arena,
    ctx: &Context<'_>,
    qid: &ast::QId,
    values: &[Value],
    guard: bool,
) -> Backtrack<()> {
    // Extern and defined relations share the signature shape
    let rel = unwrap_from_result!(ctx.find_rel(qid), &qid.id.span);
    let signature = match rel {
        ast::RelDef::Extern(rel) => &rel.rel_signature,
        ast::RelDef::Defined(rel) => &rel.def.rel_signature,
    };
    // Always check the input count, even without type guards
    unwrap!(backtrack::check(
        signature.input_hint.indices().len() == values.len(),
        qid.id.span,
        || {
            error::guard::relation_input_arity_mismatch(
                signature.input_hint.indices().len(),
                values.len(),
            )
        }
    ));
    if !guard {
        return ok!(());
    }
    // Select input types at the positions named by the hint
    let typs = signature.not_typ.node.args();
    let typs = signature
        .input_hint
        .indices()
        .iter()
        .map(|idx| typs[idx.node].clone())
        .collect::<Vec<_>>();
    check_values(arena, ctx, qid.id.span, &typs, values, || {
        error::guard::relation_input_type_mismatch(Print::to_string(qid))
    })
}

/// Checks argument counts and, with `guard`, the argument types.
pub(crate) fn check_func_inputs(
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
    // Parameter types resolve against the local type bindings
    check_values(arena, &ctx_local, qid.id.span, &typ.typs_params, values, || {
        error::guard::function_input_type_mismatch(Print::to_string(qid))
    })
}

/// Checks each value against its type, failing with the supplied guard error.
fn check_values(
    arena: &Arena,
    ctx: &Context<'_>,
    span: Span,
    typs: &[ast::Typ],
    values: &[Value],
    diagnostic: impl FnOnce() -> Diagnostic,
) -> Backtrack<()> {
    // Resolve type names and function types through the context
    let find_typdef_opt = |name: &ast::Name| ctx.find_typdef_opt(name);
    let find_host_typdef_opt = |name: &ast::Name| ctx.find_host_typdef_opt(name);
    let find_func = |qid: &ast::QId| ctx.find_func_typ(qid).ok();
    // Check all values against their declared types
    let matches = unwrap_from_result!(
        value::subs(arena, &find_typdef_opt, &find_host_typdef_opt, &find_func, typs, values),
        &span
    );
    backtrack::check(matches, span, diagnostic)
}

/// Type-checks a function result with its type arguments substituted.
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
    // Substitute type arguments into the declared result type
    let theta = unwrap_from_result!(typ::Theta::from_lists(tparams, targs), &span);
    let typ = unwrap_from_result!(typ::subst_typ(&|id| theta.get(id), typ), &span);
    // Check the single result
    check_values(arena, ctx, span, &[typ], std::slice::from_ref(value), || {
        error::guard::function_output_type_mismatch(Print::to_string(name))
    })
}

// = Cache eligibility

/// Checks whether memoization is enabled for this defined relation.
pub(crate) fn cache_rel<Iface: Interface, Ext: Extern>(
    runner_ctx: &RunnerContext<'_, PlInterp, Iface, Ext>,
    ctx: &Context<'_>,
    qid: &ast::QId,
) -> bool {
    runner_ctx.interp().config.cache && matches!(ctx.find_rel(qid), Ok(ast::RelDef::Defined(_)))
}

/// Checks whether a function call may be memoized: caching on, definition not extern.
///
/// Calls through function parameters and with function-valued arguments
/// name global definitions, so they are keyed by those definitions too.
pub(crate) fn cache_func<Iface: Interface, Ext: Extern>(
    runner_ctx: &RunnerContext<'_, PlInterp, Iface, Ext>,
    func: &ast::MetaFuncDef,
) -> bool {
    runner_ctx.interp().config.cache && !matches!(func, ast::MetaFuncDef::Extern(_))
}

// = Relation invocation

/// Invokes a relation, looping through tail calls and memoizing pure results.
pub(crate) fn invoke_rel<Iface: Interface, Ext: Extern>(
    runner_ctx: &mut RunnerContext<'_, PlInterp, Iface, Ext>,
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
                    invoke_defined_rel(runner_ctx, ctx, &rel.layout, &rel.def, &values)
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
    runner_ctx: &mut RunnerContext<'_, PlInterp, Iface, Ext>,
    ctx: &Context<'_>,
    qid: &ast::QId,
    rel: &ast::ExternRel,
    values: &[Value],
) -> Backtrack<Vec<Value>> {
    // Dispatch by the definition's name, recording effects before the result
    let result = runner_ctx.call_extern_rel(&rel.qid, values);
    // Attach the call site to fatal host failures
    let values = unwrap!(result.map_err(|failure| failure.with_span(&qid.id.span)));
    // Check the number of extern outputs before assigning them
    let len =
        rel.rel_signature.not_typ.node.args().len() - rel.rel_signature.input_hint.indices().len();
    unwrap!(backtrack::check(len == values.len(), qid.id.span, || {
        error::guard::relation_output_arity_mismatch(len, values.len())
    }));
    // Guard the outputs against their declared types
    if runner_ctx.interp().config.guard {
        let typs = rel.rel_signature.not_typ.node.args().to_vec();
        // Output types occupy the positions the input hint leaves
        let (_, typs) = input::split(&rel.rel_signature.input_hint, typs)
            .expect("input hint must fit relation");
        unwrap!(check_values(runner_ctx.arena(), ctx, qid.id.span, &typs, &values, || {
            error::guard::relation_output_type_mismatch(Print::to_string(qid))
        },));
    }
    ok!(values)
}

// - Defined relation

/// Binds the inputs and runs the body with its otherwise block.
fn invoke_defined_rel<Iface: Interface, Ext: Extern>(
    runner_ctx: &mut RunnerContext<'_, PlInterp, Iface, Ext>,
    ctx: &Context<'_>,
    layout: &Rc<FrameLayout>,
    rel: &ast::DefinedRel,
    values: &[Value],
) -> Backtrack<RelOutcome> {
    // Inputs bind into a fresh frame
    let mut ctx_local = ctx.localize_with_layout(layout);
    unwrap!(assign_exps(runner_ctx.arena_mut(), &mut ctx_local, &rel.exps_input, values));
    // Run the body, retaining recoverable mismatches as continuations
    let mut flow = match eval_dispatch_block(runner_ctx, ctx_local.clone(), &rel.block) {
        // Prosify leaves out the end step only where the body always concludes
        ok!((_, Flow::Cont(_))) if !rel.block.has_end() => {
            unreachable!("a body without an end step concluded nothing")
        }
        // A completed block reports its own conclusion or continuation
        ok!((_, flow)) => flow,
        // A recoverable mismatch permits the otherwise block
        unmatch!(errors) => Flow::Cont(errors),
        // A fatal error aborts the call
        fatal!(errors) => return fatal!(errors),
    };
    // Try the otherwise block from the original input bindings
    if matches!(flow, Flow::Cont(_))
        && let Some(block) = &rel.block_else_opt
    {
        flow = unwrap!(eval_dispatch_block(runner_ctx, ctx_local, block)).1;
    }
    match flow {
        // Results finish the relation
        Flow::Result(values) => ok!(RelOutcome::Result(values.node)),
        // Tail calls go back to the invoker loop
        Flow::TailRel(call) => {
            let (qid, values) = call.node;
            ok!(RelOutcome::TailCall(qid, values))
        }
        // Falling through the entire body is a mismatch
        Flow::Cont(errors) => unmatch!(errors),
        // A relation cannot return a function result
        Flow::Return(_) | Flow::TailFunc(_) => unreachable!("function flow in relation body"),
    }
}

// = Function invocation

/// Invokes a function, looping through tail calls and memoizing pure results.
pub(crate) fn invoke_func<Iface: Interface, Ext: Extern>(
    runner_ctx: &mut RunnerContext<'_, PlInterp, Iface, Ext>,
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
                ast::MetaFuncDef::Table(func) => {
                    invoke_table_func(runner_ctx, ctx, &func.layout, &func.def, &values)
                }
                ast::MetaFuncDef::Defined(func) => invoke_defined_func(
                    runner_ctx,
                    ctx,
                    &func.layout,
                    name.id().span,
                    &func.def,
                    &targs,
                    &values,
                ),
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
    runner_ctx: &mut RunnerContext<'_, PlInterp, Iface, Ext>,
    ctx: &Context<'_>,
    name: &ast::Name,
    func: &ast::ExternFunc,
    targs: &[ast::Typ],
    values: &[Value],
) -> Backtrack<Value> {
    // Dispatch by the definition's name, recording effects before the result
    let result = runner_ctx.call_extern_func(&func.qid.id.node, &[], values);
    // Attach the call site to fatal host failures
    let value = unwrap!(result.map_err(|failure| failure.with_span(&name.id().span)));
    // Guard the outputs against their declared types
    if runner_ctx.interp().config.guard {
        unwrap!(check_func_output(
            runner_ctx.arena(),
            ctx,
            name,
            &func.tparams,
            &func.typ,
            targs,
            &value,
        ));
    }
    ok!(value)
}

// - Builtin function

/// Calls a builtin, propagating every failure as fatal.
fn invoke_builtin_func<Iface: Interface, Ext: Extern>(
    runner_ctx: &mut RunnerContext<'_, PlInterp, Iface, Ext>,
    ctx: &Context<'_>,
    name: &ast::Name,
    func: &ast::BuiltinFunc,
    targs: &[ast::Typ],
    values: &[Value],
) -> Backtrack<Value> {
    // Dispatch by the definition's name at the call site, recording effects
    let id_builtin = crate::phrase!(node: func.qid.id.node.clone(), span: name.id().span);
    let result = runner_ctx.call_builtin(&id_builtin, targs, values);
    match result {
        // A successful builtin result may still fail its output guard
        Ok(value) => {
            if runner_ctx.interp().config.guard {
                unwrap!(check_func_output(
                    runner_ctx.arena(),
                    ctx,
                    name,
                    &func.tparams,
                    &func.typ,
                    targs,
                    &value,
                ));
            }
            ok!(value)
        }
        // Builtin failures allow another candidate; other errors are fatal
        Err(failure) => Err(failure.with_span(&name.id().span)),
    }
}

// - Table function

/// Runs row blocks in sequence until one returns a value.
fn invoke_table_func<Iface: Interface, Ext: Extern>(
    runner_ctx: &mut RunnerContext<'_, PlInterp, Iface, Ext>,
    ctx: &Context<'_>,
    layout: &Rc<FrameLayout>,
    func: &ast::TableFunc,
    values: &[Value],
) -> Backtrack<FuncOutcome> {
    // Parameters bind into a fresh frame
    let mut ctx_local = ctx.localize_with_layout(layout);
    unwrap!(assign_params(runner_ctx.arena_mut(), &mut ctx_local, &func.params, values));
    // Table rows stay sequential and borrow their instructions
    let instrs = func.rows.iter().flat_map(|row| &row.block.instrs);
    let (_, flow) = unwrap!(eval_block(runner_ctx, ctx_local, eval_group_instr, instrs));
    match flow {
        // The first return is the table result
        Flow::Return(value) => ok!(FuncOutcome::Return(value.node)),
        // Tail calls go back to the invoker loop
        Flow::TailFunc(call) => {
            let (qid, targs, values) = call.node;
            ok!(FuncOutcome::TailCall(qid, targs, values))
        }
        // Exhausting the rows preserves their recoverable failures
        Flow::Cont(errors) => unmatch!(errors),
        // Relation flows cannot appear in a function table
        Flow::Result(_) | Flow::TailRel(_) => unreachable!("relation flow in table body"),
    }
}

// - Defined function

/// Binds type parameters and arguments, then runs the body and otherwise block.
fn invoke_defined_func<Iface: Interface, Ext: Extern>(
    runner_ctx: &mut RunnerContext<'_, PlInterp, Iface, Ext>,
    ctx: &Context<'_>,
    layout: &Rc<FrameLayout>,
    span: Span,
    func: &ast::DefinedFunc,
    targs: &[ast::Typ],
    values: &[Value],
) -> Backtrack<FuncOutcome> {
    // Bind type arguments in the callee frame
    let mut ctx_local =
        unwrap!(assign_tparams(ctx.localize_with_layout(layout), &func.tparams, targs, &span));
    // Bind parameters after their type arguments are in scope
    unwrap!(assign_params(runner_ctx.arena_mut(), &mut ctx_local, &func.params, values));
    // Run the body, retaining recoverable mismatches as continuations
    let mut flow = match eval_group_block(runner_ctx, ctx_local.clone(), &func.block) {
        // Prosify leaves out the end step only where the body always concludes
        ok!((_, Flow::Cont(_))) if !func.block.has_end() => {
            unreachable!("a body without an end step concluded nothing")
        }
        // A completed block reports its own conclusion or continuation
        ok!((_, flow)) => flow,
        // A recoverable mismatch permits the otherwise block
        unmatch!(errors) => Flow::Cont(errors),
        // A fatal error aborts the call
        fatal!(errors) => return fatal!(errors),
    };
    // Try the otherwise block from the original input bindings
    if matches!(flow, Flow::Cont(_))
        && let Some(block) = &func.block_else_opt
    {
        flow = unwrap!(eval_group_block(runner_ctx, ctx_local, block)).1;
    }
    match flow {
        // Returns finish the function
        Flow::Return(value) => ok!(FuncOutcome::Return(value.node)),
        // Tail calls go back to the invoker loop
        Flow::TailFunc(call) => {
            let (qid, targs, values) = call.node;
            ok!(FuncOutcome::TailCall(qid, targs, values))
        }
        // Falling through the entire body is a mismatch
        Flow::Cont(errors) => unmatch!(errors),
        // A function cannot produce relation outputs
        Flow::Result(_) | Flow::TailRel(_) => unreachable!("relation flow in function body"),
    }
}
