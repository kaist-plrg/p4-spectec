//! Module dependency checks
//!
//! Every file adds an edge from its module to each module it refers to,
//! by a `use` line or by a qualified name such as `B#t`.
//! An edge to an unknown module, to the module itself,
//! or one closing a cycle is an error.

use crate::lang::{
    common::{
        ModId,
        ds::{map::IdMap, set::IdSet},
    },
    traits::eq::SyntaxEq,
};

use crate::lang::el::ast as el;

use super::{ResolveError, error};

// == Module dependency graph

/// Declared modules and the modules each one refers to.
#[derive(Default, Debug, Clone)]
struct ModuleGraph {
    /// Modules declared by some file.
    mods: IdSet,
    /// Modules each module refers to, keeping each first reference's span.
    deps: IdMap<IdSet>,
}

impl ModuleGraph {
    /// Declares a module.
    fn add_mod(&mut self, modid: ModId) {
        self.mods.insert(modid);
    }

    /// Adds an edge, rejecting unknown, self, and cyclic references.
    fn add_dep(&mut self, modid_from: ModId, modid_to: ModId) -> Result<(), ResolveError> {
        if !self.mods.contains(&modid_to) {
            return Err(error::use_unknown(&modid_to));
        }
        if modid_from.syntax_eq(&modid_to) {
            return Err(error::use_self(&modid_to));
        }
        if let Some(path) = self.find_path(&modid_to, &modid_from) {
            return Err(error::use_cycle(&modid_from, &modid_to, &path));
        }
        self.deps.entry(modid_from).or_default().insert(modid_to);
        Ok(())
    }

    /// Returns the edges from `modid` to `modid_target`, if connected;
    /// each edge is the referenced module, spanned at its reference.
    fn find_path(&self, modid: &ModId, modid_target: &ModId) -> Option<Vec<ModId>> {
        // Prepends the edge into `modid` to a path found beyond it
        fn visit(
            graph: &ModuleGraph,
            modid: &ModId,
            modid_target: &ModId,
            visited: &mut IdSet,
        ) -> Option<Vec<ModId>> {
            if modid.syntax_eq(modid_target) {
                return Some(Vec::new());
            }
            if !visited.insert(modid.clone()) {
                return None;
            }
            for dep in graph
                .deps
                .get(modid)
                .into_iter()
                .flat_map(|deps| deps.iter())
            {
                if let Some(mut path) = visit(graph, dep, modid_target, visited) {
                    path.insert(0, dep.clone());
                    return Some(path);
                }
            }
            None
        }

        visit(self, modid, modid_target, &mut IdSet::new())
    }

    /// Orders modules so each comes after every module it refers to,
    /// visiting `modids` in the given order.
    fn topsort<'a>(&self, modids: impl IntoIterator<Item = &'a ModId>) -> Vec<ModId> {
        // Appends the dependencies of `modid`, then `modid` itself
        fn visit(graph: &ModuleGraph, modid: &ModId, visited: &mut IdSet, sorted: &mut Vec<ModId>) {
            if !visited.insert(modid.clone()) {
                return;
            }
            for dep in graph
                .deps
                .get(modid)
                .into_iter()
                .flat_map(|deps| deps.iter())
            {
                visit(graph, dep, visited, sorted);
            }
            sorted.push(modid.clone());
        }

        let mut visited = IdSet::new();
        let mut sorted = Vec::new();
        for modid in modids {
            visit(self, modid, &mut visited, &mut sorted);
        }
        sorted
    }
}

// == Qualified name collection

/// Collects the module of a qualified name.
fn collect_uses_name(uses: &mut IdSet, name: &el::Name) {
    if let el::Name::Qualified(qid) = name {
        uses.insert(qid.module.clone());
    }
}

/// Collects the modules qualifying names in a plain type.
fn collect_uses_plain_typ(uses: &mut IdSet, plain_typ: &el::PlainTyp) {
    match &plain_typ.node {
        el::PlainTypKind::Bool | el::PlainTypKind::Num(_) | el::PlainTypKind::Text => (),
        el::PlainTypKind::Var(name, targs) => {
            collect_uses_name(uses, name);
            for targ in targs {
                collect_uses_plain_typ(uses, targ);
            }
        }
        el::PlainTypKind::Paren(plain_typ) | el::PlainTypKind::Iter(plain_typ, _) => {
            collect_uses_plain_typ(uses, plain_typ)
        }
        el::PlainTypKind::Tuple(plain_typs) => {
            for plain_typ in plain_typs {
                collect_uses_plain_typ(uses, plain_typ);
            }
        }
    }
}

/// Collects the modules qualifying names in an expression.
fn collect_uses_exp(uses: &mut IdSet, exp: &el::Exp) {
    match &exp.node {
        el::ExpKind::Bool(_)
        | el::ExpKind::Num(_, _)
        | el::ExpKind::Text(_)
        | el::ExpKind::Eps
        | el::ExpKind::Atom(_)
        | el::ExpKind::Hole(_)
        | el::ExpKind::Latex(_) => (),
        el::ExpKind::Name(name) => collect_uses_name(uses, name),
        el::ExpKind::Un(_, exp)
        | el::ExpKind::Arith(exp)
        | el::ExpKind::Len(exp)
        | el::ExpKind::Dot(exp, _)
        | el::ExpKind::Paren(exp)
        | el::ExpKind::Iter(exp, _)
        | el::ExpKind::Brack(_, exp, _) => collect_uses_exp(uses, exp),
        el::ExpKind::Bin(exp_l, _, exp_r)
        | el::ExpKind::Cmp(exp_l, _, exp_r)
        | el::ExpKind::Cons(exp_l, exp_r)
        | el::ExpKind::Cat(exp_l, exp_r)
        | el::ExpKind::Idx(exp_l, exp_r)
        | el::ExpKind::Mem(exp_l, exp_r)
        | el::ExpKind::Infix(exp_l, _, exp_r)
        | el::ExpKind::Fuse(exp_l, _, exp_r) => {
            collect_uses_exp(uses, exp_l);
            collect_uses_exp(uses, exp_r);
        }
        el::ExpKind::Slice(exp_base, exp_l, exp_r) => {
            collect_uses_exp(uses, exp_base);
            collect_uses_exp(uses, exp_l);
            collect_uses_exp(uses, exp_r);
        }
        el::ExpKind::List(exps) | el::ExpKind::Tuple(exps) | el::ExpKind::Seq(exps) => {
            for exp in exps {
                collect_uses_exp(uses, exp);
            }
        }
        el::ExpKind::Str(fields) => {
            for (_, exp) in fields {
                collect_uses_exp(uses, exp);
            }
        }
        el::ExpKind::Upd(exp_base, path, exp_field) => {
            collect_uses_exp(uses, exp_base);
            collect_uses_path(uses, path);
            collect_uses_exp(uses, exp_field);
        }
        el::ExpKind::Call(name, targs, args) => {
            collect_uses_name(uses, name);
            for targ in targs {
                collect_uses_plain_typ(uses, targ);
            }
            for arg in args {
                collect_uses_arg(uses, arg);
            }
        }
        el::ExpKind::Sub(exp, plain_typ) => {
            collect_uses_exp(uses, exp);
            collect_uses_plain_typ(uses, plain_typ);
        }
    }
}

/// Collects the modules qualifying names along a path.
fn collect_uses_path(uses: &mut IdSet, path: &el::Path) {
    match &path.node {
        el::PathKind::Root => (),
        el::PathKind::Idx(path, exp) => {
            collect_uses_path(uses, path);
            collect_uses_exp(uses, exp);
        }
        el::PathKind::Slice(path, exp_l, exp_r) => {
            collect_uses_path(uses, path);
            collect_uses_exp(uses, exp_l);
            collect_uses_exp(uses, exp_r);
        }
        el::PathKind::Dot(path, _) => collect_uses_path(uses, path),
    }
}

/// Collects the modules qualifying names in an argument.
fn collect_uses_arg(uses: &mut IdSet, arg: &el::Arg) {
    match &arg.node {
        el::ArgKind::Exp(exp) => collect_uses_exp(uses, exp),
        el::ArgKind::Def(name) => collect_uses_name(uses, name),
    }
}

/// Collects the modules qualifying names in a plain or notation type.
fn collect_uses_typ(uses: &mut IdSet, typ: &el::Typ) {
    match typ {
        el::Typ::Plain(plain_typ) => collect_uses_plain_typ(uses, plain_typ),
        el::Typ::Notation(not_typ) => collect_uses_not_typ(uses, not_typ),
    }
}

/// Collects the modules qualifying names in a notation type.
fn collect_uses_not_typ(uses: &mut IdSet, not_typ: &el::NotTyp) {
    match &not_typ.node {
        el::NotTypKind::Atom(_) => (),
        el::NotTypKind::Seq(typs) => {
            for typ in typs {
                collect_uses_typ(uses, typ);
            }
        }
        el::NotTypKind::Infix(typ_l, _, typ_r) => {
            collect_uses_typ(uses, typ_l);
            collect_uses_typ(uses, typ_r);
        }
        el::NotTypKind::Brack(_, typ, _) => collect_uses_typ(uses, typ),
    }
}

/// Collects the modules qualifying names in a type definition body.
fn collect_uses_def_typ(uses: &mut IdSet, def_typ: &el::DefTyp) {
    match &def_typ.node {
        el::DefTypKind::Plain(plain_typ) => collect_uses_plain_typ(uses, plain_typ),
        el::DefTypKind::Struct(typ_fields) => {
            for typ_field in typ_fields {
                collect_uses_plain_typ(uses, &typ_field.typ);
            }
        }
        el::DefTypKind::Variant(typ_cases) => {
            for typ_case in typ_cases {
                collect_uses_typ(uses, &typ_case.typ);
            }
        }
    }
}

/// Collects the modules qualifying names in a parameter.
fn collect_uses_param(uses: &mut IdSet, param: &el::Param) {
    match &param.node {
        el::ParamKind::Exp(plain_typ) => collect_uses_plain_typ(uses, plain_typ),
        el::ParamKind::Def(_, _, params, plain_typ) => {
            for param in params {
                collect_uses_param(uses, param);
            }
            collect_uses_plain_typ(uses, plain_typ);
        }
    }
}

/// Collects the modules qualifying names in a premise.
fn collect_uses_prem(uses: &mut IdSet, prem: &el::Prem) {
    match &prem.node {
        el::PremKind::Var(var_prem) => collect_uses_plain_typ(uses, &var_prem.plain_typ),
        el::PremKind::Rule(el::RulePrem { name, exp })
        | el::PremKind::RuleNot(el::RuleNotPrem { name, exp }) => {
            collect_uses_name(uses, name);
            collect_uses_exp(uses, exp);
        }
        el::PremKind::If(el::IfPrem { exp }) | el::PremKind::Debug(el::DebugPrem { exp }) => {
            collect_uses_exp(uses, exp)
        }
        el::PremKind::Else => (),
        el::PremKind::Iter(iter_prem) => collect_uses_prem(uses, &iter_prem.prem),
    }
}

/// Collects the modules qualifying names in premises.
fn collect_uses_prems(uses: &mut IdSet, prems: &[el::Prem]) {
    for prem in prems {
        collect_uses_prem(uses, prem);
    }
}

/// Collects the modules qualifying names in a function signature.
fn collect_uses_signature(uses: &mut IdSet, params: &[el::Param], plain_typ: &el::PlainTyp) {
    for param in params {
        collect_uses_param(uses, param);
    }
    collect_uses_plain_typ(uses, plain_typ);
}

/// Collects the modules of every qualified name in a definition, hints aside.
fn collect_uses_def(uses: &mut IdSet, def: &el::Def) {
    match &def.node {
        el::DefKind::ExternSyntax(_) | el::DefKind::Sep => (),
        el::DefKind::Syntax(syntax_def) => collect_uses_def_typ(uses, &syntax_def.def_typ),
        el::DefKind::Var(var_def) => collect_uses_plain_typ(uses, &var_def.plain_typ),
        el::DefKind::ExternRel(extern_rel_def) => {
            collect_uses_not_typ(uses, &extern_rel_def.not_typ)
        }
        el::DefKind::Rel(rel_def) => collect_uses_not_typ(uses, &rel_def.not_typ),
        el::DefKind::RuleGroup(rule_group_def) => {
            for rule in &rule_group_def.rules {
                collect_uses_exp(uses, &rule.node.exp);
                collect_uses_prems(uses, &rule.node.prems);
            }
        }
        el::DefKind::ExternDec(extern_dec_def) => {
            collect_uses_signature(uses, &extern_dec_def.params, &extern_dec_def.plain_typ)
        }
        el::DefKind::BuiltinDec(builtin_dec_def) => {
            collect_uses_signature(uses, &builtin_dec_def.params, &builtin_dec_def.plain_typ)
        }
        el::DefKind::TableDec(table_dec_def) => {
            collect_uses_signature(uses, &table_dec_def.params, &table_dec_def.plain_typ)
        }
        el::DefKind::FuncDec(func_dec_def) => {
            collect_uses_signature(uses, &func_dec_def.params, &func_dec_def.plain_typ)
        }
        el::DefKind::TableDef(table_def) => {
            for row in &table_def.rows {
                collect_uses_exp(uses, &row.node.exp_pattern);
                collect_uses_exp(uses, &row.node.exp_body);
            }
        }
        el::DefKind::FuncDef(func_def) => {
            for arg in &func_def.args {
                collect_uses_arg(uses, arg);
            }
            collect_uses_exp(uses, &func_def.exp);
            collect_uses_prems(uses, &func_def.prems);
        }
    }
}

// == Dependency checks

/// Rejects a repeated `use`, then adds the file's edges.
fn check_deps_file(mod_graph: &mut ModuleGraph, file: &el::File) -> Result<(), ResolveError> {
    let modid_from = &file.module;
    // `use` lines first, so their spans win over qualified names
    let mut uses = IdSet::new();
    for r#use in &file.uses {
        if !uses.insert(r#use.module.clone()) {
            return Err(error::use_duplicate(modid_from, &r#use.module));
        }
    }
    for def in &file.defs {
        collect_uses_def(&mut uses, def);
    }
    for modid_to in uses.iter() {
        mod_graph.add_dep(modid_from.clone(), modid_to.clone())?;
    }
    Ok(())
}

/// Adds the edges of every file in source order.
fn check_deps_spec(mod_graph: &mut ModuleGraph, spec_el: &el::Spec) -> Result<(), ResolveError> {
    for file in spec_el {
        check_deps_file(mod_graph, file)?;
    }
    Ok(())
}

// == Entry point

/// Checks the module dependencies of a specification.
pub(super) fn check_dep(spec_el: &el::Spec) -> Result<Vec<ModId>, ResolveError> {
    // Declare every module first, so a file may use a later one
    let mut mod_graph = ModuleGraph::default();
    for file in spec_el {
        mod_graph.add_mod(file.module.clone());
    }
    check_deps_spec(&mut mod_graph, spec_el)?;
    // Unrelated modules keep their source order
    let modids = mod_graph.topsort(spec_el.iter().map(|file| &file.module));
    Ok(modids)
}
