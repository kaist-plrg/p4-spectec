//! Free names in structured-language data
//!
//! Only expressions contribute identifiers;
//! instructions collect from their expressions and blocks.

use crate::lang::{common::ds::set::NameSet, traits::free::FreeNames};

use super::ast::*;

// == Free names

// - Parameters

impl FreeNames for ParamKind {
    fn free_names(&self) -> NameSet {
        match self {
            Self::Exp(_, exp) => exp.free_names(),
            Self::Def(..) => NameSet::new(),
        }
    }
}

// - Instructions

impl FreeNames for InstrKind {
    fn free_names(&self) -> NameSet {
        match self {
            Self::If(instr) => instr.free_names(),
            Self::Hold(instr) => instr.free_names(),
            Self::Case(instr) => instr.free_names(),
            Self::Group(instr) => instr.free_names(),
            Self::Let(instr) => instr.free_names(),
            Self::Rule(instr) => instr.free_names(),
            Self::Result(instr) => instr.free_names(),
            Self::Return(instr) => instr.free_names(),
            Self::Debug(instr) => instr.free_names(),
        }
    }
}

impl FreeNames for IfInstr {
    fn free_names(&self) -> NameSet {
        self.exp.free_names().union(self.block.free_names())
    }
}

impl FreeNames for HoldInstr {
    fn free_names(&self) -> NameSet {
        self.not_exp.free_names()
    }
}

impl FreeNames for CaseInstr {
    fn free_names(&self) -> NameSet {
        self.exp
            .free_names()
            .union(self.cases.as_slice().free_names())
    }
}

impl FreeNames for GroupInstr {
    fn free_names(&self) -> NameSet {
        self.exps
            .as_slice()
            .free_names()
            .union(self.block.free_names())
    }
}

impl FreeNames for LetInstr {
    fn free_names(&self) -> NameSet {
        self.exp_l
            .free_names()
            .union(self.exp_r.free_names())
            .union(self.block.free_names())
    }
}

impl FreeNames for RuleInstr {
    fn free_names(&self) -> NameSet {
        self.not_exp.free_names().union(self.block.free_names())
    }
}

impl FreeNames for ResultInstr {
    fn free_names(&self) -> NameSet {
        self.exps.as_slice().free_names()
    }
}

impl FreeNames for ReturnInstr {
    fn free_names(&self) -> NameSet {
        self.exp.free_names()
    }
}

impl FreeNames for DebugInstr {
    fn free_names(&self) -> NameSet {
        self.exp.free_names().union(self.instr.free_names())
    }
}

// - Holding conditions

impl FreeNames for HoldCase {
    fn free_names(&self) -> NameSet {
        match self {
            Self::Both(block_l, block_r) => block_l.free_names().union(block_r.free_names()),
            Self::Hold(block, _) | Self::NotHold(block, _) => block.free_names(),
        }
    }
}

// - Case analysis

impl FreeNames for Guard {
    fn free_names(&self) -> NameSet {
        match self {
            Self::Cmp(_, _, exp) | Self::Mem(exp) => exp.free_names(),
            Self::Bool(_) | Self::Sub(..) | Self::Match(_) => NameSet::new(),
        }
    }
}

impl FreeNames for Case {
    fn free_names(&self) -> NameSet {
        self.guard.free_names().union(self.block.free_names())
    }
}

// - Blocks

impl FreeNames for Block {
    fn free_names(&self) -> NameSet {
        self.instrs.as_slice().free_names()
    }
}

// - Table rows

impl FreeNames for TableRow {
    fn free_names(&self) -> NameSet {
        self.exps_input
            .as_slice()
            .free_names()
            .union(self.exp.free_names())
            .union(self.block.free_names())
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

impl FreeNames for ExternRel {
    fn free_names(&self) -> NameSet {
        self.exps_input.as_slice().free_names()
    }
}

impl FreeNames for DefinedRel {
    fn free_names(&self) -> NameSet {
        self.exps_input
            .as_slice()
            .free_names()
            .union(self.block.free_names())
            .union(self.block_else.free_names())
    }
}

impl FreeNames for RelSignature {
    fn free_names(&self) -> NameSet {
        NameSet::new()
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

impl FreeNames for ExternFunc {
    fn free_names(&self) -> NameSet {
        self.params.as_slice().free_names()
    }
}

impl FreeNames for BuiltinFunc {
    fn free_names(&self) -> NameSet {
        self.params.as_slice().free_names()
    }
}

impl FreeNames for TableFunc {
    fn free_names(&self) -> NameSet {
        self.params
            .as_slice()
            .free_names()
            .union(self.table_rows.as_slice().free_names())
    }
}

impl FreeNames for DefinedFunc {
    fn free_names(&self) -> NameSet {
        self.params
            .as_slice()
            .free_names()
            .union(self.block.free_names())
            .union(self.block_else.free_names())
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
