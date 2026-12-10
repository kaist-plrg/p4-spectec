//! Name resolution over EL
//!
//! `resolve_spec` checks module dependencies,
//! then qualifies every bare name a module declares with that module.

use crate::lang::{
    common::{Name, QId},
    traits::eq::SyntaxEq,
};

use crate::lang::el::ast as el;

use super::context::{Context, ModEnv, Scope};
use super::namespace::load_spec;
use super::{ResolveError, dep, error};

// == Names

// - Type names

/// Resolves a type name, qualifying a bare one found in a module.
fn resolve_typ_name(ctx: &Context, name: &mut Name) -> Result<(), ResolveError> {
    match name {
        Name::Qualified(qid) => ctx.check_type(qid),
        Name::Bare(id) => match ctx.resolve_type(id)? {
            Scope::Local => Ok(()),
            Scope::Itself(modid) | Scope::Use(modid) => {
                // Bare names from a used module become qualified
                *name = Name::Qualified(QId::new(modid, id.clone()));
                Ok(())
            }
        },
    }
}

// - Meta-variable names

/// Resolves a meta-variable name; the wildcard `_` is left as is.
fn resolve_var_name(ctx: &Context, name: &mut Name) -> Result<(), ResolveError> {
    match name {
        Name::Qualified(qid) => ctx.check_var(qid),
        Name::Bare(id) if id.node.as_ref() == "_" => Ok(()),
        Name::Bare(id) => match ctx.resolve_var(id)? {
            Scope::Local => Ok(()),
            Scope::Itself(modid) | Scope::Use(modid) => {
                // Bare names from a used module become qualified
                *name = Name::Qualified(QId::new(modid, id.clone()));
                Ok(())
            }
        },
    }
}

// - Relation names

/// Resolves a relation name, qualifying a bare one found in a module.
fn resolve_rel_name(ctx: &Context, name: &mut Name) -> Result<(), ResolveError> {
    match name {
        Name::Qualified(qid) => ctx.check_rel(qid),
        Name::Bare(id) => match ctx.resolve_rel(id)? {
            Scope::Local => Ok(()),
            Scope::Itself(modid) | Scope::Use(modid) => {
                // Bare names from a used module become qualified
                *name = Name::Qualified(QId::new(modid, id.clone()));
                Ok(())
            }
        },
    }
}

// - Function names

/// Resolves a function name, qualifying a bare one found in a module.
fn resolve_func_name(ctx: &Context, name: &mut Name) -> Result<(), ResolveError> {
    match name {
        Name::Qualified(qid) => ctx.check_func(qid),
        Name::Bare(id) => match ctx.resolve_func(id)? {
            Scope::Local => Ok(()),
            Scope::Itself(modid) | Scope::Use(modid) => {
                // Bare names from a used module become qualified
                *name = Name::Qualified(QId::new(modid, id.clone()));
                Ok(())
            }
        },
    }
}

// == Types

// - Plain types

/// Resolves the type names in a plain type.
fn resolve_plain_typ(ctx: &Context, plain_typ: &mut el::PlainTyp) -> Result<(), ResolveError> {
    match &mut plain_typ.node {
        el::PlainTypKind::Bool | el::PlainTypKind::Num(_) | el::PlainTypKind::Text => Ok(()),
        el::PlainTypKind::Var(name, targs) => {
            resolve_typ_name(ctx, name)?;
            resolve_targs(ctx, targs)
        }
        el::PlainTypKind::Paren(plain_typ) => resolve_plain_typ(ctx, plain_typ),
        el::PlainTypKind::Tuple(plain_typs) => resolve_plain_typs(ctx, plain_typs),
        el::PlainTypKind::Iter(plain_typ, _) => resolve_plain_typ(ctx, plain_typ),
    }
}

/// Resolves plain types in order.
fn resolve_plain_typs(
    ctx: &Context,
    plain_typs: &mut Vec<el::PlainTyp>,
) -> Result<(), ResolveError> {
    for plain_typ in plain_typs.iter_mut() {
        resolve_plain_typ(ctx, plain_typ)?;
    }
    Ok(())
}

// - Type arguments

/// Resolves type arguments in order.
fn resolve_targs(ctx: &Context, targs: &mut Vec<el::PlainTyp>) -> Result<(), ResolveError> {
    for targ in targs.iter_mut() {
        resolve_plain_typ(ctx, targ)?;
    }
    Ok(())
}

// - Notation types

/// Resolves a plain or notation type.
fn resolve_typ(ctx: &Context, typ: &mut el::Typ) -> Result<(), ResolveError> {
    match typ {
        el::Typ::Plain(plain_typ) => resolve_plain_typ(ctx, plain_typ),
        el::Typ::Notation(not_typ) => resolve_not_typ(ctx, not_typ),
    }
}

/// Resolves the types inside a notation type.
fn resolve_not_typ(ctx: &Context, not_typ: &mut el::NotTyp) -> Result<(), ResolveError> {
    match &mut not_typ.node {
        el::NotTypKind::Atom(_) => Ok(()),
        el::NotTypKind::Seq(typs) => {
            for typ in typs.iter_mut() {
                resolve_typ(ctx, typ)?;
            }
            Ok(())
        }
        el::NotTypKind::Infix(typ_l, _, typ_r) => {
            resolve_typ(ctx, typ_l)?;
            resolve_typ(ctx, typ_r)
        }
        el::NotTypKind::Brack(_, typ, _) => resolve_typ(ctx, typ),
    }
}

// - Definition types

/// Resolves the body of a type definition.
fn resolve_def_typ(ctx: &Context, def_typ: &mut el::DefTyp) -> Result<(), ResolveError> {
    match &mut def_typ.node {
        el::DefTypKind::Plain(plain_typ) => resolve_plain_typ(ctx, plain_typ),
        el::DefTypKind::Struct(typfields) => resolve_struct_typ(ctx, typfields),
        el::DefTypKind::Variant(typcases) => resolve_variant_typ(ctx, typcases),
    }
}

/// Resolves the field types of a struct type.
fn resolve_struct_typ(ctx: &Context, typfields: &mut [el::TypField]) -> Result<(), ResolveError> {
    for typfield in typfields.iter_mut() {
        resolve_plain_typ(ctx, &mut typfield.typ)?;
    }
    Ok(())
}

/// Resolves the case types of a variant type.
fn resolve_variant_typ(ctx: &Context, typcases: &mut [el::TypCase]) -> Result<(), ResolveError> {
    for typcase in typcases.iter_mut() {
        resolve_typ(ctx, &mut typcase.typ)?;
    }
    Ok(())
}

// == Expressions

// - Expression resolution

/// Resolves the names in an expression.
fn resolve_exp(ctx: &Context, exp: &mut el::Exp) -> Result<(), ResolveError> {
    match &mut exp.node {
        el::ExpKind::Bool(_) | el::ExpKind::Num(..) | el::ExpKind::Text(_) => Ok(()),
        el::ExpKind::Name(name) => resolve_id_exp(ctx, name),
        el::ExpKind::Un(_, exp) => resolve_un_exp(ctx, exp),
        el::ExpKind::Bin(exp_l, _, exp_r) => resolve_bin_exp(ctx, exp_l, exp_r),
        el::ExpKind::Cmp(exp_l, _, exp_r) => resolve_cmp_exp(ctx, exp_l, exp_r),
        el::ExpKind::Arith(exp) => resolve_arith_exp(ctx, exp),
        el::ExpKind::Eps => Ok(()),
        el::ExpKind::List(exps) => resolve_list_exp(ctx, exps),
        el::ExpKind::Cons(exp_h, exp_t) => resolve_cons_exp(ctx, exp_h, exp_t),
        el::ExpKind::Cat(exp_l, exp_r) => resolve_cat_exp(ctx, exp_l, exp_r),
        el::ExpKind::Tuple(exps) => resolve_tuple_exp(ctx, exps),
        el::ExpKind::Len(exp) => resolve_len_exp(ctx, exp),
        el::ExpKind::Mem(exp_e, exp_s) => resolve_mem_exp(ctx, exp_e, exp_s),
        el::ExpKind::Idx(exp_b, exp_i) => resolve_idx_exp(ctx, exp_b, exp_i),
        el::ExpKind::Slice(exp_b, exp_l, exp_h) => resolve_slice_exp(ctx, exp_b, exp_l, exp_h),
        el::ExpKind::Dot(exp_b, _) => resolve_dot_exp(ctx, exp_b),
        el::ExpKind::Upd(exp_b, path, exp_f) => resolve_upd_exp(ctx, exp_b, path, exp_f),
        el::ExpKind::Paren(exp) => resolve_paren_exp(ctx, exp),
        el::ExpKind::Call(name, targs, args) => resolve_call_exp(ctx, name, targs, args),
        el::ExpKind::Iter(exp, _) => resolve_iter_exp(ctx, exp),
        el::ExpKind::Sub(exp, plain_typ) => resolve_sub_exp(ctx, exp, plain_typ),
        el::ExpKind::Str(fields) => resolve_str_exp(ctx, fields),
        el::ExpKind::Atom(_) => Ok(()),
        el::ExpKind::Seq(exps) => resolve_seq_exp(ctx, exps),
        el::ExpKind::Infix(exp_l, _, exp_r) => resolve_infix_exp(ctx, exp_l, exp_r),
        el::ExpKind::Brack(_, exp, _) => resolve_brack_exp(ctx, exp),
        // Hint-only forms; hints are not resolved
        el::ExpKind::Hole(_) | el::ExpKind::Fuse(..) | el::ExpKind::Latex(_) => Ok(()),
    }
}

/// Resolves expressions in order.
fn resolve_exps(ctx: &Context, exps: &mut [el::Exp]) -> Result<(), ResolveError> {
    for exp in exps.iter_mut() {
        resolve_exp(ctx, exp)?;
    }
    Ok(())
}

// - Identifier expression resolution

/// Resolves an identifier as a meta-variable.
fn resolve_id_exp(ctx: &Context, name: &mut Name) -> Result<(), ResolveError> {
    resolve_var_name(ctx, name)
}

// - Unary expression resolution

/// Resolves the operand of a unary expression.
fn resolve_un_exp(ctx: &Context, exp: &mut el::Exp) -> Result<(), ResolveError> {
    resolve_exp(ctx, exp)
}

// - Binary expression resolution

/// Resolves both operands of a binary expression.
fn resolve_bin_exp(
    ctx: &Context,
    exp_l: &mut el::Exp,
    exp_r: &mut el::Exp,
) -> Result<(), ResolveError> {
    resolve_exp(ctx, exp_l)?;
    resolve_exp(ctx, exp_r)
}

// - Comparison expression resolution

/// Resolves both sides of a comparison.
fn resolve_cmp_exp(
    ctx: &Context,
    exp_l: &mut el::Exp,
    exp_r: &mut el::Exp,
) -> Result<(), ResolveError> {
    resolve_exp(ctx, exp_l)?;
    resolve_exp(ctx, exp_r)
}

// - Arithmetic expression resolution

/// Resolves the expression inside arithmetic brackets.
fn resolve_arith_exp(ctx: &Context, exp: &mut el::Exp) -> Result<(), ResolveError> {
    resolve_exp(ctx, exp)
}

// - List expression resolution

/// Resolves the elements of a list.
fn resolve_list_exp(ctx: &Context, exps: &mut [el::Exp]) -> Result<(), ResolveError> {
    resolve_exps(ctx, exps)
}

// - Cons expression resolution

/// Resolves the head and tail of a cons.
fn resolve_cons_exp(
    ctx: &Context,
    exp_h: &mut el::Exp,
    exp_t: &mut el::Exp,
) -> Result<(), ResolveError> {
    resolve_exp(ctx, exp_h)?;
    resolve_exp(ctx, exp_t)
}

// - Concatenation expression resolution

/// Resolves both sides of a concatenation.
fn resolve_cat_exp(
    ctx: &Context,
    exp_l: &mut el::Exp,
    exp_r: &mut el::Exp,
) -> Result<(), ResolveError> {
    resolve_exp(ctx, exp_l)?;
    resolve_exp(ctx, exp_r)
}

// - Tuple expression resolution

/// Resolves the components of a tuple.
fn resolve_tuple_exp(ctx: &Context, exps: &mut [el::Exp]) -> Result<(), ResolveError> {
    resolve_exps(ctx, exps)
}

// - Length expression resolution

/// Resolves the operand of a length.
fn resolve_len_exp(ctx: &Context, exp: &mut el::Exp) -> Result<(), ResolveError> {
    resolve_exp(ctx, exp)
}

// - Membership expression resolution

/// Resolves the element and the list of a membership test.
fn resolve_mem_exp(
    ctx: &Context,
    exp_e: &mut el::Exp,
    exp_s: &mut el::Exp,
) -> Result<(), ResolveError> {
    resolve_exp(ctx, exp_e)?;
    resolve_exp(ctx, exp_s)
}

// - Index expression resolution

/// Resolves the base and index of an index expression.
fn resolve_idx_exp(
    ctx: &Context,
    exp_b: &mut el::Exp,
    exp_i: &mut el::Exp,
) -> Result<(), ResolveError> {
    resolve_exp(ctx, exp_b)?;
    resolve_exp(ctx, exp_i)
}

// - Slice expression resolution

/// Resolves the base and bounds of a slice.
fn resolve_slice_exp(
    ctx: &Context,
    exp_b: &mut el::Exp,
    exp_l: &mut el::Exp,
    exp_h: &mut el::Exp,
) -> Result<(), ResolveError> {
    resolve_exp(ctx, exp_b)?;
    resolve_exp(ctx, exp_l)?;
    resolve_exp(ctx, exp_h)
}

// - Dot expression resolution

/// Resolves the base of a field access; field names are not resolved.
fn resolve_dot_exp(ctx: &Context, exp_b: &mut el::Exp) -> Result<(), ResolveError> {
    resolve_exp(ctx, exp_b)
}

// - Update expression resolution

/// Resolves the base, path, and new value of a field update.
fn resolve_upd_exp(
    ctx: &Context,
    exp_b: &mut el::Exp,
    path: &mut el::Path,
    exp_f: &mut el::Exp,
) -> Result<(), ResolveError> {
    resolve_exp(ctx, exp_b)?;
    resolve_path(ctx, path)?;
    resolve_exp(ctx, exp_f)
}

// - Parenthesized expression resolution

/// Resolves the expression inside parentheses.
fn resolve_paren_exp(ctx: &Context, exp: &mut el::Exp) -> Result<(), ResolveError> {
    resolve_exp(ctx, exp)
}

// - Call expression resolution

/// Resolves the function, type arguments, and arguments of a call.
fn resolve_call_exp(
    ctx: &Context,
    name: &mut Name,
    targs: &mut Vec<el::Targ>,
    args: &mut [el::Arg],
) -> Result<(), ResolveError> {
    resolve_func_name(ctx, name)?;
    resolve_targs(ctx, targs)?;
    resolve_args(ctx, args)
}

// - Iterated expression resolution

/// Resolves the body of an iterated expression.
fn resolve_iter_exp(ctx: &Context, exp: &mut el::Exp) -> Result<(), ResolveError> {
    resolve_exp(ctx, exp)
}

// - Subtype expression resolution

/// Resolves the expression and type of a subtype test.
fn resolve_sub_exp(
    ctx: &Context,
    exp: &mut el::Exp,
    plain_typ: &mut el::PlainTyp,
) -> Result<(), ResolveError> {
    resolve_exp(ctx, exp)?;
    resolve_plain_typ(ctx, plain_typ)
}

// - Struct expression resolution

/// Resolves the field values of a struct literal.
fn resolve_str_exp(ctx: &Context, fields: &mut [(el::Atom, el::Exp)]) -> Result<(), ResolveError> {
    for (_, exp) in fields.iter_mut() {
        resolve_exp(ctx, exp)?;
    }
    Ok(())
}

// - Notation expression resolution

/// Resolves the elements of a notation sequence.
fn resolve_seq_exp(ctx: &Context, exps: &mut [el::Exp]) -> Result<(), ResolveError> {
    resolve_exps(ctx, exps)
}

/// Resolves both sides of an infix notation.
fn resolve_infix_exp(
    ctx: &Context,
    exp_l: &mut el::Exp,
    exp_r: &mut el::Exp,
) -> Result<(), ResolveError> {
    resolve_exp(ctx, exp_l)?;
    resolve_exp(ctx, exp_r)
}

/// Resolves the expression inside notation brackets.
fn resolve_brack_exp(ctx: &Context, exp: &mut el::Exp) -> Result<(), ResolveError> {
    resolve_exp(ctx, exp)
}

// == Paths

// - Path resolution

/// Resolves the index and slice expressions along a path.
fn resolve_path(ctx: &Context, path: &mut el::Path) -> Result<(), ResolveError> {
    match &mut path.node {
        el::PathKind::Root => Ok(()),
        el::PathKind::Idx(path, exp) => {
            resolve_path(ctx, path)?;
            resolve_exp(ctx, exp)
        }
        el::PathKind::Slice(path, exp_l, exp_h) => {
            resolve_path(ctx, path)?;
            resolve_exp(ctx, exp_l)?;
            resolve_exp(ctx, exp_h)
        }
        el::PathKind::Dot(path, _) => resolve_path(ctx, path),
    }
}

// == Parameters and arguments

// - Parameter resolution

/// Resolves a parameter type; a function parameter scopes its type parameters.
fn resolve_param(ctx: &Context, param: &mut el::Param) -> Result<(), ResolveError> {
    match &mut param.node {
        el::ParamKind::Exp(plain_typ) => resolve_plain_typ(ctx, plain_typ),
        el::ParamKind::Def(_, tparams, params, plain_typ) => {
            // Type parameters scope over the parameters and return type only
            let ctx = &ctx.add_tparams(tparams)?;
            resolve_params(ctx, params)?;
            resolve_plain_typ(ctx, plain_typ)
        }
    }
}

/// Resolves parameters in order.
fn resolve_params(ctx: &Context, params: &mut [el::Param]) -> Result<(), ResolveError> {
    for param in params.iter_mut() {
        resolve_param(ctx, param)?;
    }
    Ok(())
}

// - Argument resolution

/// Resolves a call argument; `def $g` must name a function in scope.
fn resolve_arg(ctx: &Context, arg: &mut el::Arg) -> Result<(), ResolveError> {
    match &mut arg.node {
        el::ArgKind::Exp(exp) => resolve_exp(ctx, exp),
        el::ArgKind::Def(name) => resolve_func_name(ctx, name),
    }
}

/// Resolves call arguments in order.
fn resolve_args(ctx: &Context, args: &mut [el::Arg]) -> Result<(), ResolveError> {
    for arg in args.iter_mut() {
        resolve_arg(ctx, arg)?;
    }
    Ok(())
}

/// Resolves a clause head argument; `$g` binds a local function in `ctx`.
fn resolve_arg_as_param(ctx: &mut Context, arg: &mut el::Arg) -> Result<(), ResolveError> {
    match &mut arg.node {
        el::ArgKind::Exp(exp) => resolve_exp(ctx, exp),
        el::ArgKind::Def(Name::Bare(id)) => {
            *ctx = ctx.add_func_param(id.clone())?;
            Ok(())
        }
        // A head argument binds a new name, so it has no module
        el::ArgKind::Def(Name::Qualified(qid)) => Err(error::func_param_qualified(qid)),
    }
}

/// Resolves clause head arguments in order, binding each `def $g`.
fn resolve_args_as_params(ctx: &mut Context, args: &mut [el::Arg]) -> Result<(), ResolveError> {
    for arg in args.iter_mut() {
        resolve_arg_as_param(ctx, arg)?;
    }
    Ok(())
}

// == Premises

// - Variable premise resolution

/// Resolves the type of a variable premise, then binds its name in `ctx`.
fn resolve_var_prem(ctx: &mut Context, var_prem: &mut el::VarPrem) -> Result<(), ResolveError> {
    resolve_plain_typ(ctx, &mut var_prem.plain_typ)?;
    *ctx = ctx.add_var_prem(var_prem.id.clone())?;
    Ok(())
}

/// Binds every variable premise of a rule or clause in `ctx`, rejecting iterated ones.
fn resolve_var_prems(ctx: &Context, prems: &mut [el::Prem]) -> Result<Context, ResolveError> {
    /// Whether a premise is a variable premise, possibly under iterations.
    fn is_var_prem(prem: &el::Prem) -> bool {
        match &prem.node {
            el::PremKind::Var(_) => true,
            el::PremKind::Iter(iter_prem) => is_var_prem(&iter_prem.prem),
            _ => false,
        }
    }

    let mut ctx = ctx.clone();
    for prem in prems.iter_mut() {
        match &mut prem.node {
            el::PremKind::Var(var_prem) => resolve_var_prem(&mut ctx, var_prem)?,
            el::PremKind::Iter(iter_prem) if is_var_prem(&iter_prem.prem) => {
                return Err(error::var_prem_iterated(&iter_prem.prem.span));
            }
            _ => continue,
        }
    }
    Ok(ctx)
}

// - Non-variable premise resolution

/// Resolves a non-variable premise.
fn resolve_non_var_prem(ctx: &Context, prem: &mut el::Prem) -> Result<(), ResolveError> {
    match &mut prem.node {
        el::PremKind::Var(_) => Ok(()),
        el::PremKind::Rule(rule_prem) => resolve_rule_prem(ctx, rule_prem),
        el::PremKind::RuleNot(rule_not_prem) => resolve_rule_not_prem(ctx, rule_not_prem),
        el::PremKind::If(if_prem) => resolve_if_prem(ctx, if_prem),
        el::PremKind::Else => Ok(()),
        el::PremKind::Iter(iter_prem) => resolve_iter_prem(ctx, iter_prem),
        el::PremKind::Debug(debug_prem) => resolve_debug_prem(ctx, debug_prem),
    }
}

fn resolve_non_var_prems(ctx: &Context, prems: &mut [el::Prem]) -> Result<(), ResolveError> {
    for prem in prems.iter_mut() {
        resolve_non_var_prem(ctx, prem)?;
    }
    Ok(())
}

// - Rule premise resolution

/// Resolves the relation and expression of a rule premise.
fn resolve_rule_prem(ctx: &Context, rule_prem: &mut el::RulePrem) -> Result<(), ResolveError> {
    resolve_rel_name(ctx, &mut rule_prem.name)?;
    resolve_exp(ctx, &mut rule_prem.exp)
}

// - Negated rule premise resolution

/// Resolves the relation and expression of a negated rule premise.
fn resolve_rule_not_prem(
    ctx: &Context,
    rule_not_prem: &mut el::RuleNotPrem,
) -> Result<(), ResolveError> {
    resolve_rel_name(ctx, &mut rule_not_prem.name)?;
    resolve_exp(ctx, &mut rule_not_prem.exp)
}

// - Conditional premise resolution

/// Resolves the condition of an if premise.
fn resolve_if_prem(ctx: &Context, if_prem: &mut el::IfPrem) -> Result<(), ResolveError> {
    resolve_exp(ctx, &mut if_prem.exp)
}

// - Iteration premise resolution

/// Resolves the inner premise; an inner variable premise also extends `ctx`.
fn resolve_iter_prem(ctx: &Context, iter_prem: &mut el::IterPrem) -> Result<(), ResolveError> {
    resolve_non_var_prem(ctx, &mut iter_prem.prem)
}

// - Debug premise resolution

/// Resolves the expression of a debug premise.
fn resolve_debug_prem(ctx: &Context, debug_prem: &mut el::DebugPrem) -> Result<(), ResolveError> {
    resolve_exp(ctx, &mut debug_prem.exp)
}

// == Definitions

// - Definition resolution

/// Resolves the names a definition refers to.
fn resolve_def(ctx: &Context, def: &mut el::Def) -> Result<(), ResolveError> {
    match &mut def.node {
        el::DefKind::ExternSyntax(_) => Ok(()),
        el::DefKind::Syntax(syntax_def) => resolve_syntax_def(ctx, syntax_def),
        el::DefKind::Var(var_def) => resolve_var_def(ctx, var_def),
        el::DefKind::ExternRel(extern_rel_def) => resolve_extern_rel_def(ctx, extern_rel_def),
        el::DefKind::Rel(rel_def) => resolve_rel_def(ctx, rel_def),
        el::DefKind::RuleGroup(rule_group_def) => resolve_rule_group_def(ctx, rule_group_def),
        el::DefKind::ExternDec(extern_dec_def) => resolve_extern_dec_def(ctx, extern_dec_def),
        el::DefKind::BuiltinDec(builtin_dec_def) => resolve_builtin_dec_def(ctx, builtin_dec_def),
        el::DefKind::TableDec(table_dec_def) => resolve_table_dec_def(ctx, table_dec_def),
        el::DefKind::FuncDec(func_dec_def) => resolve_func_dec_def(ctx, func_dec_def),
        el::DefKind::TableDef(table_def) => resolve_table_def(ctx, table_def),
        el::DefKind::FuncDef(func_def) => resolve_func_def(ctx, func_def),
        el::DefKind::Sep => Ok(()),
    }
}

// - Syntax declarations

/// Resolves a type definition under its type parameters.
fn resolve_syntax_def(ctx: &Context, syntax_def: &mut el::SyntaxDef) -> Result<(), ResolveError> {
    let ctx = &ctx.add_tparams(&syntax_def.tparams)?;
    resolve_def_typ(ctx, &mut syntax_def.def_typ)
}

// - Variable declarations

/// Resolves the type of a meta-variable declaration.
fn resolve_var_def(ctx: &Context, var_def: &mut el::VarDef) -> Result<(), ResolveError> {
    resolve_plain_typ(ctx, &mut var_def.plain_typ)
}

// - Relation definitions

/// Resolves the notation type of an extern relation.
fn resolve_extern_rel_def(
    ctx: &Context,
    extern_rel_def: &mut el::ExternRelDef,
) -> Result<(), ResolveError> {
    resolve_not_typ(ctx, &mut extern_rel_def.not_typ)
}

/// Resolves the notation type of a relation.
fn resolve_rel_def(ctx: &Context, rel_def: &mut el::RelDef) -> Result<(), ResolveError> {
    resolve_not_typ(ctx, &mut rel_def.not_typ)
}

// - Function declarations

/// Resolves the signature of an extern function.
fn resolve_extern_dec_def(
    ctx: &Context,
    extern_dec_def: &mut el::ExternDecDef,
) -> Result<(), ResolveError> {
    let ctx = &ctx.add_tparams(&extern_dec_def.tparams)?;
    resolve_params(ctx, &mut extern_dec_def.params)?;
    resolve_plain_typ(ctx, &mut extern_dec_def.plain_typ)
}

/// Resolves the signature of a builtin function.
fn resolve_builtin_dec_def(
    ctx: &Context,
    builtin_dec_def: &mut el::BuiltinDecDef,
) -> Result<(), ResolveError> {
    let ctx = &ctx.add_tparams(&builtin_dec_def.tparams)?;
    resolve_params(ctx, &mut builtin_dec_def.params)?;
    resolve_plain_typ(ctx, &mut builtin_dec_def.plain_typ)
}

/// Resolves the signature of a table function.
fn resolve_table_dec_def(
    ctx: &Context,
    table_dec_def: &mut el::TableDecDef,
) -> Result<(), ResolveError> {
    resolve_params(ctx, &mut table_dec_def.params)?;
    resolve_plain_typ(ctx, &mut table_dec_def.plain_typ)
}

/// Resolves the signature of a function.
fn resolve_func_dec_def(
    ctx: &Context,
    func_dec_def: &mut el::FuncDecDef,
) -> Result<(), ResolveError> {
    let ctx = &ctx.add_tparams(&func_dec_def.tparams)?;
    resolve_params(ctx, &mut func_dec_def.params)?;
    resolve_plain_typ(ctx, &mut func_dec_def.plain_typ)
}

// - Rule group definitions

/// Resolves a rule of a relation declared in the current module.
fn resolve_rule(ctx: &Context, rule: &mut el::Rule) -> Result<(), ResolveError> {
    ctx.check_extension_rel(&rule.node.id_rel)?;
    let ctx = resolve_var_prems(ctx, &mut rule.node.prems)?;
    resolve_exp(&ctx, &mut rule.node.exp)?;
    resolve_non_var_prems(&ctx, &mut rule.node.prems)
}

/// Resolves rules in order.
fn resolve_rules(ctx: &Context, rules: &mut [el::Rule]) -> Result<(), ResolveError> {
    for rule in rules.iter_mut() {
        resolve_rule(ctx, rule)?;
    }
    Ok(())
}

/// Resolves a rule group of a relation declared in the current module.
fn resolve_rule_group_def(
    ctx: &Context,
    rule_group_def: &mut el::RuleGroupDef,
) -> Result<(), ResolveError> {
    ctx.check_extension_rel(&rule_group_def.id_rel)?;
    resolve_rules(ctx, &mut rule_group_def.rules)?;
    Ok(())
}

// - Table function definitions

/// Resolves the pattern and body of a table row.
fn resolve_table_row(ctx: &Context, table_row: &mut el::TableRow) -> Result<(), ResolveError> {
    resolve_exp(ctx, &mut table_row.node.exp_pattern)?;
    resolve_exp(ctx, &mut table_row.node.exp_body)
}

/// Resolves table rows in order.
fn resolve_table_rows(ctx: &Context, table_rows: &mut [el::TableRow]) -> Result<(), ResolveError> {
    for table_row in table_rows.iter_mut() {
        resolve_table_row(ctx, table_row)?;
    }
    Ok(())
}

/// Resolves the rows of a table declared in the current module.
fn resolve_table_def(ctx: &Context, table_def: &mut el::TableDef) -> Result<(), ResolveError> {
    ctx.check_extension_func(&table_def.id)?;
    resolve_table_rows(ctx, &mut table_def.rows)
}

// - Function definitions

/// Resolves a clause of a function declared in the current module;
/// its head binds the meta-variables and functions the body sees.
fn resolve_func_def(ctx: &Context, func_def: &mut el::FuncDef) -> Result<(), ResolveError> {
    ctx.check_extension_func(&func_def.id)?;
    let ctx = ctx.add_tparams(&func_def.tparams)?;
    let mut ctx = resolve_var_prems(&ctx, &mut func_def.prems)?;
    resolve_args_as_params(&mut ctx, &mut func_def.args)?;
    resolve_exp(&ctx, &mut func_def.exp)?;
    resolve_non_var_prems(&ctx, &mut func_def.prems)?;
    Ok(())
}

// == Specification

// - Files

/// Resolves a file against its own module and `use` lines.
fn resolve_file(modenv: &ModEnv, file: &mut el::File) -> Result<(), ResolveError> {
    let ctx = Context::new(modenv.clone(), file);
    for def in file.defs.iter_mut() {
        resolve_def(&ctx, def)?;
    }
    Ok(())
}

/// Resolves every file in order.
fn resolve_files(modenv: &ModEnv, spec: &mut el::Spec) -> Result<(), ResolveError> {
    for file in spec.iter_mut() {
        resolve_file(modenv, file)?;
    }
    Ok(())
}

// - Entry point

/// Checks module dependencies, resolves the names of every file,
/// then orders the files so each module follows the modules it refers to.
pub(super) fn resolve_spec(spec: &mut el::Spec) -> Result<(), ResolveError> {
    // Check module dependencies before resolving names
    let modids = dep::check_dep(spec)?;
    // Load the namespace of every module
    let modenv = load_spec(spec)?;
    resolve_files(&modenv, spec)?;
    // A stable sort keeps the files of one module together, in source order
    spec.sort_by_key(|file| {
        modids
            .iter()
            .position(|modid| modid.syntax_eq(&file.module))
    });
    Ok(())
}
