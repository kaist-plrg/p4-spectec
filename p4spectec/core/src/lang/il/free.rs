//! Free names in internal-language data
//!
//! Only expressions contribute identifiers;
//! types, patterns, iteration binders, and signatures have none.
//! Rules, clauses, and table rows collect from their expressions and premises.

use crate::lang::{
    common::ds::set::NameSet,
    traits::{
        eq::SyntaxEq,
        free::{FreeNames, FreeVars},
    },
};

use super::ast::*;

// == Free names

// - Types

impl FreeNames for TypKind {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

// - Defined types

impl FreeNames for DefTypKind {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

impl FreeNames for TypField {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

impl FreeNames for TypOriginKind {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

impl FreeNames for TypCase {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

// - Operator types

impl FreeNames for OpTyp {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

// - Expressions

impl FreeNames for ExpKind {
    fn free_names_into(&self, free: &mut NameSet) {
        match self {
            Self::Bool(_) | Self::Num(_) | Self::Text(_) => {}
            Self::Name(name) => {
                free.insert(name.clone());
            }
            Self::Un(_, _, exp)
            | Self::UpCast(_, exp)
            | Self::DownCast(_, exp)
            | Self::Sub(exp, _)
            | Self::Match(exp, _)
            | Self::Len(exp)
            | Self::Dot(exp, _)
            | Self::Iter(exp, _) => exp.free_names_into(free),
            Self::Bin(_, _, exp_l, exp_r)
            | Self::Cmp(_, _, exp_l, exp_r)
            | Self::Cons(exp_l, exp_r)
            | Self::Cat(exp_l, exp_r)
            | Self::Mem(exp_l, exp_r)
            | Self::Idx(exp_l, exp_r) => {
                exp_l.free_names_into(free);
                exp_r.free_names_into(free);
            }
            Self::Tuple(exps) | Self::List(exps) => exps.as_slice().free_names_into(free),
            Self::Case(not_exp) => not_exp.free_names_into(free),
            Self::Str(fields) => {
                for ExpField { exp, .. } in fields {
                    exp.free_names_into(free);
                }
            }
            Self::Opt(exp) => exp.free_names_into(free),
            Self::Slice(exp_base, exp_idx, exp_len) => {
                exp_base.free_names_into(free);
                exp_idx.free_names_into(free);
                exp_len.free_names_into(free);
            }
            Self::Upd(exp_base, path, exp_field) => {
                exp_base.free_names_into(free);
                path.free_names_into(free);
                exp_field.free_names_into(free);
            }
            Self::Call(_, _, args) => args.as_slice().free_names_into(free),
        }
    }
}

impl FreeVars for Exp {
    fn free_vars(&self) -> Vec<Var> {
        match &self.node {
            ExpKind::Bool(_) | ExpKind::Num(_) | ExpKind::Text(_) => Vec::new(),
            ExpKind::Name(name) => vec![Var {
                name: name.clone(),
                typ: crate::phrase! {
                    node: self.note.as_ref().clone(),
                    span: self.span,
                },
                iters: Vec::new(),
            }],
            ExpKind::Un(_, _, exp_inner)
            | ExpKind::UpCast(_, exp_inner)
            | ExpKind::DownCast(_, exp_inner)
            | ExpKind::Sub(exp_inner, _)
            | ExpKind::Match(exp_inner, _)
            | ExpKind::Len(exp_inner)
            | ExpKind::Dot(exp_inner, _) => exp_inner.free_vars(),
            ExpKind::Bin(_, _, exp_l, exp_r)
            | ExpKind::Cmp(_, _, exp_l, exp_r)
            | ExpKind::Cons(exp_l, exp_r)
            | ExpKind::Cat(exp_l, exp_r)
            | ExpKind::Mem(exp_l, exp_r)
            | ExpKind::Idx(exp_l, exp_r) => {
                let mut vars_free = exp_l.free_vars();
                exp_r.free_vars_into(&mut vars_free);
                vars_free
            }
            ExpKind::Tuple(exps) | ExpKind::List(exps) => {
                let mut vars_free = Vec::new();
                for exp in exps {
                    exp.free_vars_into(&mut vars_free);
                }
                vars_free
            }
            ExpKind::Case(not_exp) => {
                let mut vars_free = Vec::new();
                for exp in not_exp.args() {
                    exp.free_vars_into(&mut vars_free);
                }
                vars_free
            }
            ExpKind::Str(fields) => {
                let mut vars_free = Vec::new();
                for ExpField { exp, .. } in fields {
                    exp.free_vars_into(&mut vars_free);
                }
                vars_free
            }
            ExpKind::Opt(exp_opt) => exp_opt.free_vars(),
            ExpKind::Slice(exp_base, exp_idx, exp_len) => {
                let mut vars_free = exp_base.free_vars();
                exp_idx.free_vars_into(&mut vars_free);
                exp_len.free_vars_into(&mut vars_free);
                vars_free
            }
            ExpKind::Upd(exp_base, path, exp_field) => {
                let mut vars_free = exp_base.free_vars();
                path.free_vars_into(&mut vars_free);
                exp_field.free_vars_into(&mut vars_free);
                vars_free
            }
            ExpKind::Call(_, _, args) => args.as_slice().free_vars(),
            ExpKind::Iter(exp_inner, ExpIter { iter, vars: vars_bound }) => {
                let mut vars_free = exp_inner.free_vars();
                for var_free in &mut vars_free {
                    if vars_bound
                        .iter()
                        .any(|var_bound| var_bound.syntax_eq(var_free))
                    {
                        var_free.iters.push(*iter);
                    }
                }
                vars_free
            }
        }
    }
}

impl FreeNames for ExpIter {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

// - Patterns

impl FreeNames for Pattern {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

impl FreeNames for ListPattern {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

impl FreeNames for OptPattern {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

// - Paths

impl FreeNames for PathKind {
    fn free_names_into(&self, free: &mut NameSet) {
        match self {
            Self::Root => {}
            Self::Idx(path, exp_idx) => {
                path.free_names_into(free);
                exp_idx.free_names_into(free);
            }
            Self::Slice(path, exp_idx, exp_len) => {
                path.free_names_into(free);
                exp_idx.free_names_into(free);
                exp_len.free_names_into(free);
            }
            Self::Dot(path, _) => path.free_names_into(free),
        }
    }
}

impl FreeVars for Path {
    fn free_vars(&self) -> Vec<Var> {
        match &self.node {
            PathKind::Root => Vec::new(),
            PathKind::Idx(path_inner, exp_idx) => {
                let mut vars_free = path_inner.free_vars();
                exp_idx.free_vars_into(&mut vars_free);
                vars_free
            }
            PathKind::Slice(path_inner, exp_idx, exp_len) => {
                let mut vars_free = path_inner.free_vars();
                exp_idx.free_vars_into(&mut vars_free);
                exp_len.free_vars_into(&mut vars_free);
                vars_free
            }
            PathKind::Dot(path_inner, _) => path_inner.free_vars(),
        }
    }
}

// - Parameters

impl FreeNames for ParamKind {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

// - Arguments

impl FreeNames for ArgKind {
    fn free_names_into(&self, free: &mut NameSet) {
        match self {
            Self::Exp(exp) => exp.free_names_into(free),
            Self::Def(_) => {}
        }
    }
}

impl FreeVars for Arg {
    fn free_vars(&self) -> Vec<Var> {
        match &self.node {
            ArgKind::Exp(exp) => exp.free_vars(),
            ArgKind::Def(_) => Vec::new(),
        }
    }
}

// - Premises

impl FreeNames for PremKind {
    fn free_names_into(&self, free: &mut NameSet) {
        match self {
            Self::Rule(prem) => prem.free_names_into(free),
            Self::If(prem) => prem.free_names_into(free),
            Self::IfHold(prem) => prem.free_names_into(free),
            Self::IfNotHold(prem) => prem.free_names_into(free),
            Self::Iter(prem) => prem.free_names_into(free),
            Self::Debug(prem) => prem.free_names_into(free),
        }
    }
}

impl FreeNames for RulePrem {
    fn free_names_into(&self, free: &mut NameSet) {
        self.not_exp.free_names_into(free);
    }
}

impl FreeNames for IfPrem {
    fn free_names_into(&self, free: &mut NameSet) {
        self.exp.free_names_into(free);
    }
}

impl FreeNames for IfHoldPrem {
    fn free_names_into(&self, free: &mut NameSet) {
        self.not_exp.free_names_into(free);
    }
}

impl FreeNames for IfNotHoldPrem {
    fn free_names_into(&self, free: &mut NameSet) {
        self.not_exp.free_names_into(free);
    }
}

impl FreeNames for IterPrem {
    fn free_names_into(&self, free: &mut NameSet) {
        self.prem.free_names_into(free);
    }
}

impl FreeNames for DebugPrem {
    fn free_names_into(&self, free: &mut NameSet) {
        self.exp.free_names_into(free);
    }
}

impl FreeNames for PremIter {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

// - Rules

impl FreeNames for RuleKind {
    fn free_names_into(&self, free: &mut NameSet) {
        self.not_exp.free_names_into(free);
        self.prems.as_slice().free_names_into(free);
    }
}

impl FreeNames for RuleGroupKind {
    fn free_names_into(&self, free: &mut NameSet) {
        self.rules.as_slice().free_names_into(free);
    }
}

impl FreeNames for ElseGroupKind {
    fn free_names_into(&self, free: &mut NameSet) {
        self.rule.free_names_into(free);
    }
}

// - Clauses

impl FreeNames for ClauseKind {
    fn free_names_into(&self, free: &mut NameSet) {
        self.args.as_slice().free_names_into(free);
        self.exp.free_names_into(free);
        self.prems.as_slice().free_names_into(free);
    }
}

// - Table rows

impl FreeNames for TableRowKind {
    fn free_names_into(&self, free: &mut NameSet) {
        self.args.as_slice().free_names_into(free);
        self.exp.free_names_into(free);
    }
}

// == Type definitions

impl FreeNames for TypDef {
    fn free_names_into(&self, free: &mut NameSet) {
        match self {
            Self::Extern(extern_typ) => extern_typ.free_names_into(free),
            Self::Defined(defined_typ) => defined_typ.free_names_into(free),
        }
    }
}

impl FreeNames for ExternTyp {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

impl FreeNames for DefinedTyp {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

// == Meta-variable definitions

impl FreeNames for VarDef {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

// == Relation definitions

impl FreeNames for RelDef {
    fn free_names_into(&self, free: &mut NameSet) {
        match self {
            Self::Extern(extern_rel) => extern_rel.free_names_into(free),
            Self::Defined(defined_rel) => defined_rel.free_names_into(free),
        }
    }
}

impl FreeNames for ExternRel {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

impl FreeNames for DefinedRel {
    fn free_names_into(&self, free: &mut NameSet) {
        self.rule_groups.as_slice().free_names_into(free);
        self.else_group.free_names_into(free);
    }
}

// == Meta-function definitions

impl FreeNames for MetaFuncDef {
    fn free_names_into(&self, free: &mut NameSet) {
        match self {
            Self::Extern(extern_func) => extern_func.free_names_into(free),
            Self::Builtin(builtin_func) => builtin_func.free_names_into(free),
            Self::Table(table_func) => table_func.free_names_into(free),
            Self::Defined(defined_func) => defined_func.free_names_into(free),
        }
    }
}

impl FreeNames for ExternFunc {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

impl FreeNames for BuiltinFunc {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

impl FreeNames for TableFunc {
    fn free_names_into(&self, free: &mut NameSet) {
        self.rows.as_slice().free_names_into(free);
    }
}

impl FreeNames for DefinedFunc {
    fn free_names_into(&self, free: &mut NameSet) {
        self.clauses.as_slice().free_names_into(free);
        self.else_clause.free_names_into(free);
    }
}

// == Definitions

impl FreeNames for DefKind {
    fn free_names_into(&self, free: &mut NameSet) {
        match self {
            Self::Typ(typ_def) => typ_def.free_names_into(free),
            Self::Var(var_def) => var_def.free_names_into(free),
            Self::Rel(rel_def) => rel_def.free_names_into(free),
            Self::MetaFunc(meta_func_def) => meta_func_def.free_names_into(free),
        }
    }
}

// == Modules

impl FreeNames for Module {
    fn free_names_into(&self, free: &mut NameSet) {
        self.defs.as_slice().free_names_into(free);
    }
}

// == Specifications

impl FreeNames for Spec {
    fn free_names_into(&self, free: &mut NameSet) {
        self.as_slice().free_names_into(free);
    }
}
