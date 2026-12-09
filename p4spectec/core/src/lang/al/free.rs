//! Free names in algorithmic-language data
//!
//! Only expressions contribute identifiers;
//! matches, paths, clauses, and rows collect from their expressions
//! and premises.

use crate::lang::{common::ds::set::NameSet, traits::free::FreeNames};

use super::ast::*;

// == Free names

// - Premises

impl FreeNames for PremKind {
    fn free_names_into(&self, free: &mut NameSet) {
        match self {
            Self::Rule(prem) => prem.free_names_into(free),
            Self::If(prem) => prem.free_names_into(free),
            Self::IfHold(prem) => prem.free_names_into(free),
            Self::IfNotHold(prem) => prem.free_names_into(free),
            Self::Let(prem) => prem.free_names_into(free),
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

impl FreeNames for LetPrem {
    fn free_names_into(&self, free: &mut NameSet) {
        self.exp_l.free_names_into(free);
        self.exp_r.free_names_into(free);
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

impl FreeNames for RuleGroupKind {
    fn free_names(&self) -> NameSet {
        self.rule_match
            .free_names()
            .union(self.rule_paths.as_slice().free_names())
    }
}

impl FreeNames for ElseGroupKind {
    fn free_names(&self) -> NameSet {
        self.rule_match
            .free_names()
            .union(self.rule_path.free_names())
    }
}

impl FreeNames for RuleMatch {
    fn free_names(&self) -> NameSet {
        self.exps_signature
            .as_slice()
            .free_names()
            .union(self.exps_input.as_slice().free_names())
            .union(self.prems.as_slice().free_names())
    }
}

impl FreeNames for RulePath {
    fn free_names(&self) -> NameSet {
        self.prems
            .as_slice()
            .free_names()
            .union(self.res.as_slice().free_names())
    }
}

// - Clauses

impl FreeNames for ClauseKind {
    fn free_names(&self) -> NameSet {
        self.args
            .as_slice()
            .free_names()
            .union(self.ret.free_names())
            .union(self.prems.as_slice().free_names())
    }
}

impl FreeNames for ElseClauseKind {
    fn free_names(&self) -> NameSet {
        self.clause.free_names()
    }
}

// - Table rows

impl FreeNames for TableRowKind {
    fn free_names(&self) -> NameSet {
        self.args
            .as_slice()
            .free_names()
            .union(self.ret.free_names())
            .union(self.prems.as_slice().free_names())
    }
}

// == Relation definitions

impl FreeNames for RelDef {
    fn free_names(&self) -> NameSet {
        match self {
            Self::Extern(extern_rel) => extern_rel.free_names(),
            Self::Defined(defined_rel) => defined_rel.free_names(),
        }
    }
}

impl FreeNames for DefinedRel {
    fn free_names(&self) -> NameSet {
        self.rule_groups
            .as_slice()
            .free_names()
            .union(self.else_group.free_names())
    }
}

// == Meta-function definitions

impl FreeNames for MetaFuncDef {
    fn free_names(&self) -> NameSet {
        match self {
            Self::Extern(extern_func) => extern_func.free_names(),
            Self::Builtin(builtin_func) => builtin_func.free_names(),
            Self::Table(table_func) => table_func.free_names(),
            Self::Defined(defined_func) => defined_func.free_names(),
        }
    }
}

impl FreeNames for TableFunc {
    fn free_names(&self) -> NameSet {
        self.table_rows.as_slice().free_names()
    }
}

impl FreeNames for DefinedFunc {
    fn free_names(&self) -> NameSet {
        self.clauses
            .as_slice()
            .free_names()
            .union(self.else_clause.free_names())
    }
}

// == Definitions

impl FreeNames for DefKind {
    fn free_names(&self) -> NameSet {
        match self {
            Self::Typ(typ_def) => typ_def.free_names(),
            Self::Var(var_def) => var_def.free_names(),
            Self::Rel(rel_def) => rel_def.free_names(),
            Self::MetaFunc(meta_func_def) => meta_func_def.free_names(),
        }
    }
}

// == Modules

impl FreeNames for Module {
    fn free_names(&self) -> NameSet {
        self.defs.as_slice().free_names()
    }
}

// == Specifications

impl FreeNames for Spec {
    fn free_names(&self) -> NameSet {
        self.as_slice().free_names()
    }
}
