//! Free names in prose-language data
//!
//! Only expressions contribute identifiers;
//! instructions of both tiers collect from their expressions and blocks,
//! definitions from their parameters, inputs, and blocks.

use crate::lang::{common::ds::set::NameSet, traits::free::FreeNames};

use super::ast::*;

// == Free names

// - Expressions

impl FreeNames for ExpKind {
    fn free_names(&self) -> NameSet {
        match self {
            Self::Bool(_) | Self::Num(_) | Self::Text(_) => NameSet::new(),
            Self::Name(name) => NameSet::from([name.clone()]),
            Self::Un(_, _, exp)
            | Self::UpCast(_, exp)
            | Self::DownCast(_, exp)
            | Self::Sub(exp, _)
            | Self::Match(exp, _)
            | Self::Len(exp)
            | Self::Dot(exp, _)
            | Self::Iter(exp, _) => exp.free_names(),
            Self::Bin(_, _, exp_l, exp_r)
            | Self::Cmp(_, _, exp_l, exp_r)
            | Self::Cons(exp_l, exp_r)
            | Self::Cat(exp_l, exp_r)
            | Self::Mem(exp_l, exp_r)
            | Self::Idx(exp_l, exp_r) => exp_l.free_names().union(exp_r.free_names()),
            Self::Tuple(exps) | Self::List(exps) => exps.as_slice().free_names(),
            Self::Case(not_exp) => not_exp.free_names(),
            Self::Str(fields) => fields
                .iter()
                .fold(NameSet::new(), |free, (_, exp)| free.union(exp.free_names())),
            Self::Opt(exp) => exp.free_names(),
            Self::Slice(exp_base, exp_idx, exp_len) => exp_base
                .free_names()
                .union(exp_idx.free_names())
                .union(exp_len.free_names()),
            Self::Upd(exp_base, path, exp_field) => exp_base
                .free_names()
                .union(path.free_names())
                .union(exp_field.free_names()),
            Self::Call(_, _, args) => args.as_slice().free_names(),
        }
    }
}

// - Paths

impl FreeNames for PathKind {
    fn free_names(&self) -> NameSet {
        match self {
            Self::Root => NameSet::new(),
            Self::Idx(path, exp_idx) => path.free_names().union(exp_idx.free_names()),
            Self::Slice(path, exp_idx, exp_len) => path
                .free_names()
                .union(exp_idx.free_names())
                .union(exp_len.free_names()),
            Self::Dot(path, _) => path.free_names(),
        }
    }
}

// - Parameters

impl FreeNames for ParamKind {
    fn free_names(&self) -> NameSet {
        match self {
            Self::Exp(_, exp) => exp.free_names(),
            Self::Def(..) => NameSet::new(),
        }
    }
}

// - Arguments

impl FreeNames for ArgKind {
    fn free_names(&self) -> NameSet {
        match self {
            Self::Exp(exp) => exp.free_names(),
            Self::Def(_) => NameSet::new(),
        }
    }
}

// - Instructions

impl<Tier: FreeNames> FreeNames for InstrKind<Tier> {
    fn free_names(&self) -> NameSet {
        match self {
            Self::If(instr) => instr.free_names(),
            Self::IfLetSub(instr) => instr.free_names(),
            Self::IfLetMatch(instr) => instr.free_names(),
            Self::Check(instr) => instr.free_names(),
            Self::CheckLetMatch(instr) => instr.free_names(),
            Self::Hold(instr) => instr.free_names(),
            Self::Case(instr) => instr.free_names(),
            Self::Let(instr) => instr.free_names(),
            Self::LetEach(instr) => instr.free_names(),
            Self::Debug(instr) => instr.free_names(),
            Self::Destruct(instr) => instr.free_names(),
            Self::DestructEach(instr) => instr.free_names(),
            Self::End(_) => NameSet::new(),
            Self::Tier(instr) => instr.free_names(),
        }
    }
}

impl<Tier: FreeNames> FreeNames for IfInstr<Tier> {
    fn free_names(&self) -> NameSet {
        self.exp.free_names().union(self.block.free_names())
    }
}

impl<Tier: FreeNames> FreeNames for IfLetSubInstr<Tier> {
    fn free_names(&self) -> NameSet {
        self.exp_l
            .free_names()
            .union(self.exp_r.free_names())
            .union(self.block.free_names())
    }
}

impl<Tier: FreeNames> FreeNames for IfLetMatchInstr<Tier> {
    fn free_names(&self) -> NameSet {
        self.exp_l
            .free_names()
            .union(self.exp_r.free_names())
            .union(self.block.free_names())
    }
}

impl<Tier: FreeNames> FreeNames for CheckLetMatchInstr<Tier> {
    fn free_names(&self) -> NameSet {
        self.exp_l
            .free_names()
            .union(self.exp_r.free_names())
            .union(self.block.free_names())
    }
}

impl<Tier: FreeNames> FreeNames for CheckInstr<Tier> {
    fn free_names(&self) -> NameSet {
        self.exp.free_names().union(self.block.free_names())
    }
}

impl<Tier: FreeNames> FreeNames for HoldInstr<Tier> {
    fn free_names(&self) -> NameSet {
        self.not_exp.free_names()
    }
}

impl<Tier: FreeNames> FreeNames for CaseInstr<Tier> {
    fn free_names(&self) -> NameSet {
        self.exp
            .free_names()
            .union(self.cases.as_slice().free_names())
    }
}

impl FreeNames for LetInstr {
    fn free_names(&self) -> NameSet {
        self.exp_l.free_names().union(self.exp_r.free_names())
    }
}

impl FreeNames for LetEachInstr {
    fn free_names(&self) -> NameSet {
        NameSet::from([self.var.name.clone()]).union(self.exp_r.free_names())
    }
}

impl FreeNames for DebugInstr {
    fn free_names(&self) -> NameSet {
        self.exp.free_names()
    }
}

impl FreeNames for DestructInstr {
    fn free_names(&self) -> NameSet {
        self.bindings
            .iter()
            .fold(NameSet::new(), |free, (_, exp)| free.union(exp.free_names()))
            .union(self.exp.free_names())
    }
}

impl FreeNames for DestructEachInstr {
    fn free_names(&self) -> NameSet {
        let names_field = NameSet::from_iter(self.fields.iter().map(|(_, var)| var.name.clone()));
        names_field.union(self.exp.free_names())
    }
}

impl<Tier: FreeNames> FreeNames for TierInstr<Tier> {
    fn free_names(&self) -> NameSet {
        self.tier.free_names()
    }
}

// - Group-body tier

impl FreeNames for GroupInstr {
    fn free_names(&self) -> NameSet {
        match self {
            Self::Result(instr) => instr.free_names(),
            Self::Return(instr) => instr.free_names(),
            Self::Rule(instr) => instr.free_names(),
            Self::Backtrack(instr) => instr.free_names(),
        }
    }
}

impl FreeNames for ResultInstr {
    fn free_names(&self) -> NameSet {
        self.exps_output.as_slice().free_names()
    }
}

impl FreeNames for ReturnInstr {
    fn free_names(&self) -> NameSet {
        self.exp.free_names()
    }
}

impl FreeNames for RuleInstr {
    fn free_names(&self) -> NameSet {
        self.not_exp.free_names()
    }
}

impl FreeNames for BacktrackInstr {
    fn free_names(&self) -> NameSet {
        self.blocks.as_slice().free_names()
    }
}

// - Dispatch tier

impl FreeNames for DispatchInstr {
    fn free_names(&self) -> NameSet {
        match self {
            Self::Group(instr) => instr.free_names(),
            Self::Route(instr) => instr.free_names(),
        }
    }
}

impl FreeNames for RuleGroupInstr {
    fn free_names(&self) -> NameSet {
        self.exps_input
            .as_slice()
            .free_names()
            .union(self.block.free_names())
    }
}

impl FreeNames for RouteInstr {
    fn free_names(&self) -> NameSet {
        self.blocks.as_slice().free_names()
    }
}

// - Holding conditions

impl<Tier: FreeNames> FreeNames for HoldCase<Tier> {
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
            Self::Cmp(_, _, exp)
            | Self::LetSub(_, exp)
            | Self::LetMatch(_, exp)
            | Self::Mem(exp) => exp.free_names(),
            Self::Bool(_) | Self::Sub(..) | Self::Match(_) => NameSet::new(),
        }
    }
}

impl<Tier: FreeNames> FreeNames for Case<Tier> {
    fn free_names(&self) -> NameSet {
        self.guard.free_names().union(self.block.free_names())
    }
}

// - Blocks

impl<Tier: FreeNames> FreeNames for Block<Tier> {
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

// == Type definitions

impl FreeNames for TypDef {
    fn free_names(&self) -> NameSet {
        match self {
            Self::Extern(extern_typ) => extern_typ.free_names(),
            Self::Defined(defined_typ) => defined_typ.free_names(),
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
            .union(self.block_else_opt.free_names())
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
            .union(self.rows.as_slice().free_names())
    }
}

impl FreeNames for DefinedFunc {
    fn free_names(&self) -> NameSet {
        self.params
            .as_slice()
            .free_names()
            .union(self.block.free_names())
            .union(self.block_else_opt.free_names())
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
