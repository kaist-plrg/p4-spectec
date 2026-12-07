//! Walks over the definitions of one file
//!
//! Every reference to a type, relation, or function is rewritten in place:
//! a local binder stays bare, any other name gets the path of its module.
//! A definition head may only extend a declaration of the file's module.
//!
//! ```text
//! mod Typing, use Stdlib:   $find_map(m, k)   -> $Stdlib.find_map(m, k)
//! def $f(def $g) = $g(1):   $g(1)             -> $g(1), a local stays bare
//! ```
//!
//! A bare variable is qualified only where documents must tell it apart:
//! in a rule, clause, or row that also uses its base from another module.

use std::{collections::BTreeSet, rc::Rc};

use crate::lang::{
    common::{
        Id, ModId, QId, QRef,
        ds::set::{IdSet, VarSet},
    },
    el::ast::*,
    traits::free::FreeIds,
};

use super::{
    ModuleGraph,
    error::{self, ResolveError},
    scope::{FileScope, Namespace, TypState},
};

/// The definitions of one file, in the scope of its module and uses.
pub(super) struct Walk<'a> {
    scope: &'a FileScope,
    /// Gains an edge for each path to another module.
    graph: &'a mut ModuleGraph,
    /// The local binders of the definition under resolution.
    locals: BTreeSet<(Namespace, Rc<str>)>,
    /// The variable bases the current rule, clause, or row qualifies.
    bases_qualified: IdSet,
}

// == References

impl<'a> Walk<'a> {
    pub(super) fn new(scope: &'a FileScope, graph: &'a mut ModuleGraph) -> Self {
        Self { scope, graph, locals: BTreeSet::new(), bases_qualified: IdSet::new() }
    }

    /// Binds type parameters and function parameters as locals.
    fn bind_tparams(&mut self, tparams: &[TParam]) {
        for tparam in tparams {
            self.locals
                .insert((Namespace::Typ, Rc::clone(&tparam.node)));
        }
    }

    fn bind_params(&mut self, params: &[Param]) {
        for param in params {
            if let ParamKind::Def(id, tparams, params_inner, _) = &param.node {
                self.locals.insert((Namespace::Func, Rc::clone(&id.node)));
                self.bind_tparams(tparams);
                self.bind_params(params_inner);
            }
        }
    }

    /// Binds the function names a clause takes as arguments: `def $apply(def $f)`.
    fn bind_args(&mut self, args: &[Arg]) {
        for arg in args {
            if let ArgKind::Def(Ref::Bare(id)) = &arg.node {
                self.locals.insert((Namespace::Func, Rc::clone(&id.node)));
            }
        }
    }

    /// Resolves a reference in the namespace its position fixes.
    fn reference(&mut self, namespace: Namespace, reference: &mut Ref) -> Result<(), ResolveError> {
        match reference {
            // A local binder comes first
            Ref::Bare(id) if self.locals.contains(&(namespace, Rc::clone(&id.node))) => Ok(()),
            // Otherwise the current module, then the uses
            Ref::Bare(id) => {
                let qid = self.scope.resolve_bare(namespace, id)?;
                let name = crate::phrase!(node: qid.module.name().into(), span: qid.id.span);
                *reference = Ref::Qualified(name, qid.id);
                Ok(())
            }
            Ref::Qualified(name, id) => self.check_qualified(namespace, name, id),
        }
    }

    /// Finds the meta-variable a bare variable stands for, if global.
    fn resolve_var(&self, id: &Id) -> Option<QId> {
        let base = id.strip_suffix();
        if self
            .locals
            .contains(&(Namespace::Typ, Rc::clone(&base.node)))
        {
            return None;
        }
        let qid = self.scope.resolve_bare(Namespace::Metavar, &base).ok()?;
        Some(QId::new(qid.module, id.clone()))
    }

    /// Enters a rule, clause, or row using the variables `vars`.
    fn enter_vars(&mut self, vars: VarSet) {
        let vars: VarSet = vars
            .iter()
            .map(|var| match var {
                QRef::Local(id) => self
                    .resolve_var(id)
                    .map_or_else(|| var.clone(), QRef::Global),
                QRef::Global(_) => var.clone(),
            })
            .collect();
        self.bases_qualified = vars.bases_colliding();
    }

    /// Qualifies a bare variable whose base the current scope qualifies.
    fn var(&self, reference: &mut Ref) {
        let Ref::Bare(id) = reference else {
            return;
        };
        if !self.bases_qualified.contains(&id.strip_suffix()) {
            return;
        }
        if let Some(qid) = self.resolve_var(id) {
            let name = crate::phrase!(node: qid.module.name().into(), span: qid.id.span);
            *reference = Ref::Qualified(name, qid.id);
        }
    }

    /// Checks that a module name names a known module declaring the id.
    ///
    /// That module then becomes a dependency of the current module.
    fn check_qualified(
        &mut self,
        namespace: Namespace,
        name: &Id,
        id: &Id,
    ) -> Result<(), ResolveError> {
        let module = ModId::from_name(name);
        if !self.graph.edges.contains_key(&module) {
            return Err(error::module_undefined(name));
        }
        let owners = self.scope.decls.owners(namespace, id);
        if !owners.iter().any(|owner| owner.module == module) {
            return Err(error::qualified_name_undefined(name, id));
        }
        // A reference into another module is a dependency like a use
        if module != self.scope.module {
            self.graph.add_edge(self.scope.module, module, name.span)?;
        }
        Ok(())
    }
}

// == Definition heads

impl Walk<'_> {
    /// Checks that a definition head names a declaration of the current module.
    ///
    /// An undeclared name passes; elaboration reports it.
    fn check_owner(&self, namespace: Namespace, id: &Id) -> Result<(), ResolveError> {
        let owners = self.scope.decls.owners(namespace, id);
        if owners.is_empty() || owners.iter().any(|owner| owner.module == self.scope.module) {
            return Ok(());
        }
        let owner = &owners[0];
        Err(error::definition_outside_module(id, owner.module, &owner.span))
    }

    /// Checks that a type body does not complete another module's forward declaration.
    ///
    /// Without a forward `syntax t` of its own module,
    /// `syntax t = ...` declares a new type unless a used module leaves `t` without a body.
    fn check_typ_def(&self, id: &Id) -> Result<(), ResolveError> {
        let decls = &self.scope.decls;
        // A forward declaration of the current module is completed here
        if let Some(TypState::Completed) = decls.typ_state(self.scope.module, id) {
            return Ok(());
        }
        // A used module's type without a body cannot be completed here
        for (module, _) in &self.scope.uses {
            if let Some(TypState::Forward(span)) = decls.typ_state(*module, id) {
                return Err(error::definition_outside_module(id, *module, &span));
            }
        }
        Ok(())
    }
}

// == Rewriting

impl Walk<'_> {
    /// Resolves every definition of a file, each with its own locals.
    pub(super) fn file(&mut self, file_el: &mut File) -> Result<(), ResolveError> {
        for def in &mut file_el.defs {
            self.locals.clear();
            self.bases_qualified = IdSet::new();
            self.def(def)?;
        }
        Ok(())
    }

    fn plain_typ(&mut self, plain_typ: &mut PlainTyp) -> Result<(), ResolveError> {
        match &mut plain_typ.node {
            PlainTypKind::Bool | PlainTypKind::Num(_) | PlainTypKind::Text => Ok(()),
            PlainTypKind::Var(reference, targs) => {
                self.reference(Namespace::Typ, reference)?;
                targs.iter_mut().try_for_each(|targ| self.plain_typ(targ))
            }
            PlainTypKind::Paren(plain_typ) | PlainTypKind::Iter(plain_typ, _) => {
                self.plain_typ(plain_typ)
            }
            PlainTypKind::Tuple(plain_typs) => plain_typs
                .iter_mut()
                .try_for_each(|plain_typ| self.plain_typ(plain_typ)),
        }
    }

    fn typ(&mut self, typ: &mut Typ) -> Result<(), ResolveError> {
        match typ {
            Typ::Plain(plain_typ) => self.plain_typ(plain_typ),
            Typ::Notation(not_typ) => self.not_typ(not_typ),
        }
    }

    fn not_typ(&mut self, not_typ: &mut NotTyp) -> Result<(), ResolveError> {
        match &mut not_typ.node {
            NotTypKind::Atom(_) => Ok(()),
            NotTypKind::Seq(typs) => typs.iter_mut().try_for_each(|typ| self.typ(typ)),
            NotTypKind::Infix(typ_l, _, typ_r) => {
                self.typ(typ_l)?;
                self.typ(typ_r)
            }
            NotTypKind::Brack(_, typ, _) => self.typ(typ),
        }
    }

    fn def_typ(&mut self, def_typ: &mut DefTyp) -> Result<(), ResolveError> {
        match &mut def_typ.node {
            DefTypKind::Plain(plain_typ) => self.plain_typ(plain_typ),
            DefTypKind::Struct(fields) => fields.iter_mut().try_for_each(|field| {
                self.plain_typ(&mut field.typ)?;
                self.hints(&mut field.hints)
            }),
            DefTypKind::Variant(cases) => cases.iter_mut().try_for_each(|case| {
                self.typ(&mut case.typ)?;
                self.hints(&mut case.hints)
            }),
        }
    }

    fn hints(&mut self, hints: &mut [Hint]) -> Result<(), ResolveError> {
        hints
            .iter_mut()
            .try_for_each(|hint| self.exp(&mut hint.exp))
    }

    fn exp(&mut self, exp: &mut Exp) -> Result<(), ResolveError> {
        match &mut exp.node {
            ExpKind::Bool(_)
            | ExpKind::Num(..)
            | ExpKind::Text(_)
            | ExpKind::Eps
            | ExpKind::Atom(_)
            | ExpKind::Hole(_)
            | ExpKind::Latex(_) => Ok(()),
            // A bare variable may be a local binder, which elaboration resolves
            ExpKind::Id(reference @ Ref::Bare(_)) => {
                self.var(reference);
                Ok(())
            }
            ExpKind::Id(Ref::Qualified(name, id)) => {
                self.check_qualified(Namespace::Metavar, name, &id.strip_suffix())
            }
            ExpKind::Un(_, exp)
            | ExpKind::Arith(exp)
            | ExpKind::Len(exp)
            | ExpKind::Dot(exp, _)
            | ExpKind::Paren(exp)
            | ExpKind::Iter(exp, _)
            | ExpKind::Brack(_, exp, _) => self.exp(exp),
            ExpKind::Bin(exp_l, _, exp_r)
            | ExpKind::Cmp(exp_l, _, exp_r)
            | ExpKind::Cons(exp_l, exp_r)
            | ExpKind::Cat(exp_l, exp_r)
            | ExpKind::Idx(exp_l, exp_r)
            | ExpKind::Mem(exp_l, exp_r)
            | ExpKind::Infix(exp_l, _, exp_r)
            | ExpKind::Fuse(exp_l, _, exp_r) => {
                self.exp(exp_l)?;
                self.exp(exp_r)
            }
            ExpKind::Slice(exp_base, exp_idx, exp_len) => {
                self.exp(exp_base)?;
                self.exp(exp_idx)?;
                self.exp(exp_len)
            }
            ExpKind::List(exps) | ExpKind::Tuple(exps) | ExpKind::Seq(exps) => {
                exps.iter_mut().try_for_each(|exp| self.exp(exp))
            }
            ExpKind::Str(fields) => fields.iter_mut().try_for_each(|(_, exp)| self.exp(exp)),
            ExpKind::Upd(exp_base, path, exp_field) => {
                self.exp(exp_base)?;
                self.path(path)?;
                self.exp(exp_field)
            }
            ExpKind::Call(reference, targs, args) => {
                self.reference(Namespace::Func, reference)?;
                targs.iter_mut().try_for_each(|targ| self.plain_typ(targ))?;
                args.iter_mut().try_for_each(|arg| self.arg(arg))
            }
            ExpKind::Sub(exp, plain_typ) => {
                self.exp(exp)?;
                self.plain_typ(plain_typ)
            }
        }
    }

    fn path(&mut self, path: &mut Path) -> Result<(), ResolveError> {
        match &mut path.node {
            PathKind::Root => Ok(()),
            PathKind::Idx(path, exp) => {
                self.path(path)?;
                self.exp(exp)
            }
            PathKind::Slice(path, exp_idx, exp_len) => {
                self.path(path)?;
                self.exp(exp_idx)?;
                self.exp(exp_len)
            }
            PathKind::Dot(path, _) => self.path(path),
        }
    }

    fn arg(&mut self, arg: &mut Arg) -> Result<(), ResolveError> {
        match &mut arg.node {
            ArgKind::Exp(exp) => self.exp(exp),
            ArgKind::Def(reference) => self.reference(Namespace::Func, reference),
        }
    }

    fn params(&mut self, params: &mut [Param]) -> Result<(), ResolveError> {
        params
            .iter_mut()
            .try_for_each(|param| match &mut param.node {
                ParamKind::Exp(plain_typ) => self.plain_typ(plain_typ),
                ParamKind::Def(_, _, params_inner, plain_typ) => {
                    self.params(params_inner)?;
                    self.plain_typ(plain_typ)
                }
            })
    }

    fn prem(&mut self, prem: &mut Prem) -> Result<(), ResolveError> {
        match &mut prem.node {
            PremKind::Var(prem) => self.plain_typ(&mut prem.plain_typ),
            PremKind::Rule(RulePrem { rel, exp }) | PremKind::RuleNot(RuleNotPrem { rel, exp }) => {
                self.reference(Namespace::Rel, rel)?;
                self.exp(exp)
            }
            PremKind::If(IfPrem { exp }) | PremKind::Debug(DebugPrem { exp }) => self.exp(exp),
            PremKind::Else => Ok(()),
            PremKind::Iter(prem) => self.prem(&mut prem.prem),
        }
    }

    fn prems(&mut self, prems: &mut [Prem]) -> Result<(), ResolveError> {
        prems.iter_mut().try_for_each(|prem| self.prem(prem))
    }

    /// Resolves a function or table declaration's signature.
    fn signature(
        &mut self,
        tparams: &[TParam],
        params: &mut [Param],
        plain_typ: &mut PlainTyp,
    ) -> Result<(), ResolveError> {
        self.bind_tparams(tparams);
        self.bind_params(params);
        self.params(params)?;
        self.plain_typ(plain_typ)
    }

    fn def(&mut self, def: &mut Def) -> Result<(), ResolveError> {
        match &mut def.node {
            DefKind::ExternSyntax(def) => self.hints(&mut def.hints),
            DefKind::Syntax(_) | DefKind::Sep => Ok(()),
            // A type body completes only its own module's forward declaration
            DefKind::Typ(def) => {
                self.check_typ_def(&def.id)?;
                self.bind_tparams(&def.tparams);
                self.def_typ(&mut def.def_typ)?;
                self.hints(&mut def.hints)
            }
            DefKind::Var(def) => {
                self.plain_typ(&mut def.plain_typ)?;
                self.hints(&mut def.hints)
            }
            DefKind::ExternRel(ExternRelDef { not_typ, hints, .. })
            | DefKind::Rel(RelDef { not_typ, hints, .. }) => {
                self.not_typ(not_typ)?;
                self.hints(hints)
            }
            // Rules, table rows, and clauses extend their own module's declaration
            DefKind::RuleGroup(def) => {
                self.check_owner(Namespace::Rel, &def.relid)?;
                def.rules.iter_mut().try_for_each(|rule| {
                    self.enter_vars(rule.node.free_ids());
                    self.exp(&mut rule.node.exp)?;
                    self.prems(&mut rule.node.prems)
                })
            }
            DefKind::ExternDec(ExternDecDef { tparams, params, plain_typ, hints, .. })
            | DefKind::BuiltinDec(BuiltinDecDef { tparams, params, plain_typ, hints, .. })
            | DefKind::FuncDec(FuncDecDef { tparams, params, plain_typ, hints, .. }) => {
                self.signature(tparams, params, plain_typ)?;
                self.hints(hints)
            }
            DefKind::TableDec(def) => {
                self.signature(&[], &mut def.params, &mut def.plain_typ)?;
                self.hints(&mut def.hints)
            }
            DefKind::TableDef(def) => {
                self.check_owner(Namespace::Func, &def.id)?;
                def.rows.iter_mut().try_for_each(|row| {
                    self.enter_vars(row.node.free_ids());
                    self.exp(&mut row.node.exp_pattern)?;
                    self.exp(&mut row.node.exp_body)
                })
            }
            DefKind::FuncDef(def) => {
                self.check_owner(Namespace::Func, &def.id)?;
                self.bind_tparams(&def.tparams);
                self.bind_args(&def.args);
                self.enter_vars(def.free_ids());
                def.args.iter_mut().try_for_each(|arg| self.arg(arg))?;
                self.exp(&mut def.exp)?;
                self.prems(&mut def.prems)
            }
        }
    }
}
