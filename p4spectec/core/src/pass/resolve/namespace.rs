//! Names a module declares, one set per kind
//!
//! Each name is declared once per module and kind;
//! a meta-variable also must not reuse a type name.

use crate::lang::common::{Id, ds::set::IdSet, source::Span};

use crate::lang::el::ast as el;

use crate::phrase;

use super::{ResolveError, context::ModEnv, error};

/// Meta-variables predeclared in every scope.
const PRIMITIVES: [&str; 4] = ["bool", "nat", "int", "text"];

/// The top-level names of one module.
#[derive(Clone, Debug, Default)]
pub(super) struct Namespace {
    /// Types, from `syntax` and `extern syntax`.
    pub(super) types: IdSet,
    /// Meta-variables, from `var` and non-parametric types.
    pub(super) vars: IdSet,
    /// Relations, from `relation` and `extern relation`.
    pub(super) rels: IdSet,
    /// Functions, from every kind of `dec`.
    pub(super) funcs: IdSet,
}

impl Namespace {
    // == Constructors

    /// Creates an empty namespace.
    pub(super) fn new() -> Self {
        Self::default()
    }

    /// Creates a namespace with the primitive meta-variables
    /// `bool`, `nat`, `int` and `text`.
    pub(super) fn prelude() -> Self {
        let mut namespace = Self::new();
        for name in PRIMITIVES {
            let id = phrase!(node: name.into(), span: Span::default());
            namespace.vars.insert(id);
        }
        namespace
    }

    // == Adders

    /// Adds a `syntax` or `extern syntax` name.
    ///
    /// A non-parametric type also names a meta-variable, e.g. `syntax t`.
    pub(super) fn add_type(&mut self, id: Id, tparams: &[el::TParam]) -> Result<(), ResolveError> {
        if let Some(id_previous) = self.types.get(&id) {
            return Err(error::type_repeated(&id, id_previous));
        }
        // Any type name, parametric or not, must not reuse a meta-variable
        if let Some(id_previous) = self.vars.get(&id) {
            return Err(error::var_repeated(&id, id_previous));
        }
        if tparams.is_empty() {
            self.vars.insert(id.clone());
        }
        self.types.insert(id);
        Ok(())
    }

    /// Adds a `var` name.
    pub(super) fn add_var(&mut self, id: Id) -> Result<(), ResolveError> {
        if let Some(id_previous) = self.vars.get(&id).or_else(|| self.types.get(&id)) {
            return Err(error::var_repeated(&id, id_previous));
        }
        self.vars.insert(id);
        Ok(())
    }

    /// Adds a `relation` or `extern relation` name.
    pub(super) fn add_rel(&mut self, id: Id) -> Result<(), ResolveError> {
        if let Some(id_previous) = self.rels.get(&id) {
            return Err(error::rel_repeated(&id, id_previous));
        }
        self.rels.insert(id);
        Ok(())
    }

    /// Adds a `dec` name of any kind: plain, extern, builtin or table.
    pub(super) fn add_func(&mut self, id: Id) -> Result<(), ResolveError> {
        if let Some(id_previous) = self.funcs.get(&id) {
            return Err(error::func_repeated(&id, id_previous));
        }
        self.funcs.insert(id);
        Ok(())
    }
}

// == Loading namespaces

/// Adds the name a declaration introduces, if any.
fn load_def(namespace: &mut Namespace, def: &el::Def) -> Result<(), ResolveError> {
    match &def.node {
        el::DefKind::ExternSyntax(el::ExternSyntaxDef { id, .. }) => {
            namespace.add_type(id.clone(), &[])?;
        }
        el::DefKind::Syntax(el::SyntaxDef { id, tparams, .. }) => {
            namespace.add_type(id.clone(), tparams)?;
        }
        el::DefKind::Var(el::VarDef { id, .. }) => {
            namespace.add_var(id.clone())?;
        }
        el::DefKind::ExternRel(el::ExternRelDef { id, .. }) => {
            namespace.add_rel(id.clone())?;
        }
        el::DefKind::Rel(el::RelDef { id, .. }) => {
            namespace.add_rel(id.clone())?;
        }
        el::DefKind::ExternDec(el::ExternDecDef { id, .. }) => {
            namespace.add_func(id.clone())?;
        }
        el::DefKind::BuiltinDec(el::BuiltinDecDef { id, .. }) => {
            namespace.add_func(id.clone())?;
        }
        el::DefKind::TableDec(el::TableDecDef { id, .. }) => {
            namespace.add_func(id.clone())?;
        }
        el::DefKind::FuncDec(el::FuncDecDef { id, .. }) => {
            namespace.add_func(id.clone())?;
        }
        _ => {}
    }
    Ok(())
}

/// Adds the names a file declares to its module namespace.
fn load_file(namespace: &mut Namespace, file: &el::File) -> Result<(), ResolveError> {
    for def in &file.defs {
        load_def(namespace, def)?;
    }
    Ok(())
}

/// Collects the namespace of every module in one pass over the files.
pub(super) fn load_spec(spec: &el::Spec) -> Result<ModEnv, ResolveError> {
    let mut modenv = ModEnv::new();
    for file in spec.iter() {
        let namespace: &mut Namespace = modenv.entry(file.module.clone()).or_default();
        load_file(namespace, file)?;
    }
    Ok(modenv)
}
