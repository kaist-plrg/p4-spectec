//! Free names in optimization-language data

use crate::lang::{common::ds::set::NameSet, traits::free::FreeNames};

use super::ast::*;

// == Free names

// - Instructions

impl FreeNames for InstrKind {
    fn free_names_into(&self, free: &mut NameSet) {
        match self {
            Self::If(instr) => instr.free_names_into(free),
            Self::Hold(instr) => instr.free_names_into(free),
            Self::Case(instr) => instr.free_names_into(free),
            Self::Group(instr) => instr.free_names_into(free),
            Self::Let(instr) => instr.free_names_into(free),
            Self::Rule(instr) => instr.free_names_into(free),
            Self::Result(instr) => instr.free_names_into(free),
            Self::Return(instr) => instr.free_names_into(free),
            Self::Debug(instr) => instr.free_names_into(free),
        }
    }
}

impl FreeNames for IfInstr {
    fn free_names_into(&self, free: &mut NameSet) {
        self.exp.free_names_into(free);
        self.block.free_names_into(free);
    }
}

impl FreeNames for HoldInstr {
    fn free_names_into(&self, free: &mut NameSet) {
        self.not_exp.free_names_into(free);
        self.block_hold.free_names_into(free);
        self.block_not_hold.free_names_into(free);
    }
}

impl FreeNames for CaseInstr {
    fn free_names_into(&self, free: &mut NameSet) {
        self.exp.free_names_into(free);
        self.cases.as_slice().free_names_into(free);
    }
}

impl FreeNames for GroupInstr {
    fn free_names_into(&self, free: &mut NameSet) {
        self.exps.as_slice().free_names_into(free);
        self.block.free_names_into(free);
    }
}

impl FreeNames for LetInstr {
    fn free_names_into(&self, free: &mut NameSet) {
        self.exp_l.free_names_into(free);
        self.exp_r.free_names_into(free);
        self.block.free_names_into(free);
    }
}

impl FreeNames for RuleInstr {
    fn free_names_into(&self, free: &mut NameSet) {
        self.not_exp.free_names_into(free);
        self.block.free_names_into(free);
    }
}

impl FreeNames for ResultInstr {
    fn free_names_into(&self, free: &mut NameSet) {
        self.exps.as_slice().free_names_into(free);
    }
}

impl FreeNames for ReturnInstr {
    fn free_names_into(&self, free: &mut NameSet) {
        self.exp.free_names_into(free);
    }
}

impl FreeNames for DebugInstr {
    fn free_names_into(&self, free: &mut NameSet) {
        self.exp.free_names_into(free);
        self.instr.free_names_into(free);
    }
}

// - Case analysis

impl FreeNames for Case {
    fn free_names_into(&self, free: &mut NameSet) {
        self.guard.free_names_into(free);
        self.block.free_names_into(free);
    }
}

// - Blocks

impl FreeNames for Block {
    fn free_names_into(&self, free: &mut NameSet) {
        self.as_slice().free_names_into(free);
    }
}
