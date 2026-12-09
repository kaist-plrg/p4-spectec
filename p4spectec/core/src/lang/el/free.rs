//! Free names in elaboration-language data
//!
//! Only expressions contribute identifiers;
//! types, operators, and declarations have none.
//! Rules, table rows, and function clauses collect from their expressions
//! and premises.

use crate::lang::{common::ds::set::NameSet, traits::free::FreeNames};

use super::ast::*;

// == Free names

// - Types

impl FreeNames for Typ {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

// - Plain types

impl FreeNames for PlainTypKind {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

// - Notation types

impl FreeNames for NotTypKind {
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

impl FreeNames for TypCase {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

// - Operators

impl FreeNames for NumOp {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

impl FreeNames for UnOp {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

impl FreeNames for BinOp {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

impl FreeNames for CmpOp {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

// - Expressions

impl FreeNames for ExpKind {
    fn free_names_into(&self, free: &mut NameSet) {
        match self {
            Self::Bool(_)
            | Self::Num(_, _)
            | Self::Text(_)
            | Self::Eps
            | Self::Atom(_)
            | Self::Hole(_)
            | Self::Latex(_) => {}
            Self::Name(name) => {
                free.insert(name.clone());
            }
            Self::Un(_, exp)
            | Self::Arith(exp)
            | Self::Len(exp)
            | Self::Dot(exp, _)
            | Self::Paren(exp)
            | Self::Iter(exp, _)
            | Self::Sub(exp, _)
            | Self::Brack(_, exp, _) => exp.free_names_into(free),
            Self::Bin(exp_l, _, exp_r)
            | Self::Cmp(exp_l, _, exp_r)
            | Self::Cons(exp_l, exp_r)
            | Self::Cat(exp_l, exp_r)
            | Self::Idx(exp_l, exp_r)
            | Self::Mem(exp_l, exp_r)
            | Self::Infix(exp_l, _, exp_r)
            | Self::Fuse(exp_l, _, exp_r) => {
                exp_l.free_names_into(free);
                exp_r.free_names_into(free);
            }
            Self::List(exps) | Self::Tuple(exps) | Self::Seq(exps) => {
                exps.as_slice().free_names_into(free);
            }
            Self::Slice(exp_base, exp_idx, exp_len) => {
                exp_base.free_names_into(free);
                exp_idx.free_names_into(free);
                exp_len.free_names_into(free);
            }
            Self::Str(fields) => {
                for (_, exp) in fields {
                    exp.free_names_into(free);
                }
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

impl FreeNames for Hole {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

// - Paths

impl FreeNames for PathKind {
    fn free_names_into(&self, free: &mut NameSet) {
        match self {
            Self::Root => {}
            Self::Idx(path, exp) => {
                path.free_names_into(free);
                exp.free_names_into(free);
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

// - Hints

impl FreeNames for Hint {
    fn free_names(&self) -> NameSet {
        self.exp.free_names()
    }
}

// - Premises

impl FreeNames for PremKind {
    fn free_names_into(&self, free: &mut NameSet) {
        match self {
            Self::Var(prem) => prem.free_names_into(free),
            Self::Rule(prem) => prem.free_names_into(free),
            Self::RuleNot(prem) => prem.free_names_into(free),
            Self::If(prem) => prem.free_names_into(free),
            Self::Else => {}
            Self::Iter(prem) => prem.free_names_into(free),
            Self::Debug(prem) => prem.free_names_into(free),
        }
    }
}

impl FreeNames for VarPrem {
    fn free_names_into(&self, free: &mut NameSet) {
        free.insert(Name::Bare(self.id.clone()));
    }
}

impl FreeNames for RulePrem {
    fn free_names_into(&self, free: &mut NameSet) {
        self.exp.free_names_into(free);
    }
}

impl FreeNames for RuleNotPrem {
    fn free_names_into(&self, free: &mut NameSet) {
        self.exp.free_names_into(free);
    }
}

impl FreeNames for IfPrem {
    fn free_names_into(&self, free: &mut NameSet) {
        self.exp.free_names_into(free);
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

// - Rules

impl FreeNames for RuleKind {
    fn free_names_into(&self, free: &mut NameSet) {
        self.exp.free_names_into(free);
        self.prems.as_slice().free_names_into(free);
    }
}

// - Table rows

impl FreeNames for TableRowKind {
    fn free_names_into(&self, free: &mut NameSet) {
        self.exp_pattern.free_names_into(free);
        self.exp_body.free_names_into(free);
    }
}

// == Syntax definitions

impl FreeNames for ExternSyntaxDef {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

impl FreeNames for SyntaxDef {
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

impl FreeNames for ExternRelDef {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

impl FreeNames for RelDef {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

impl FreeNames for RuleGroupDef {
    fn free_names_into(&self, free: &mut NameSet) {
        self.rules.as_slice().free_names_into(free);
    }
}

// == Meta-function definitions

impl FreeNames for ExternDecDef {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

impl FreeNames for BuiltinDecDef {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

impl FreeNames for TableDecDef {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

impl FreeNames for FuncDecDef {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

impl FreeNames for TableDef {
    fn free_names_into(&self, free: &mut NameSet) {
        self.rows.as_slice().free_names_into(free);
    }
}

impl FreeNames for FuncDef {
    fn free_names_into(&self, free: &mut NameSet) {
        self.args.as_slice().free_names_into(free);
        self.exp.free_names_into(free);
        self.prems.as_slice().free_names_into(free);
    }
}

// == Definitions

impl FreeNames for DefKind {
    fn free_names_into(&self, free: &mut NameSet) {
        match self {
            Self::ExternSyntax(def) => def.free_names_into(free),
            Self::Syntax(def) => def.free_names_into(free),
            Self::Var(def) => def.free_names_into(free),
            Self::ExternRel(def) => def.free_names_into(free),
            Self::Rel(def) => def.free_names_into(free),
            Self::RuleGroup(def) => def.free_names_into(free),
            Self::ExternDec(def) => def.free_names_into(free),
            Self::BuiltinDec(def) => def.free_names_into(free),
            Self::TableDec(def) => def.free_names_into(free),
            Self::FuncDec(def) => def.free_names_into(free),
            Self::TableDef(def) => def.free_names_into(free),
            Self::FuncDef(def) => def.free_names_into(free),
            Self::Sep => {}
        }
    }
}

// == Specifications

impl FreeNames for File {
    fn free_names_into(&self, free: &mut NameSet) {
        self.defs.as_slice().free_names_into(free);
    }
}

impl FreeNames for Spec {
    fn free_names_into(&self, free: &mut NameSet) {
        self.as_slice().free_names_into(free);
    }
}
