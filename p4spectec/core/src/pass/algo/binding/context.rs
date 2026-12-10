//! State accumulated while analyzing bindings
//!
//! `Context` carries the free names of the construct under analysis,
//! the variables already bound (`venv`) with their dimensions,
//! and the type and meta-variable environments loaded from the specification.
//! Premises bind variables in order,
//! so `venv` grows as a premise list is analyzed.

use crate::lang::{
    common::{Name, ds::set::NameSet, source::Span},
    data::typ,
};

use crate::lang::il::ast;

use crate::runtime::{
    envs::algo::{MEnv, TDEnv, VEnv},
    typdef::TypeDef,
};

use crate::phrase;

/// Bindings and environments threaded through one binding analysis.
#[derive(Clone, Debug)]
pub struct Context {
    /// Free names of the construct under analysis.
    pub(crate) frees: NameSet,
    /// Variables bound so far, with their dimensions.
    pub(crate) venv: VEnv,
    /// Type definitions.
    pub(crate) tdenv: TDEnv,
    /// Meta-variable types, global to the spec.
    pub(crate) menv_global: MEnv,
    /// Meta-variable types local to the rule group or clause under analysis.
    pub(crate) menv_local: MEnv,
}

impl Context {
    // - Constructor

    /// Creates a context with the primitive meta-variables bound.
    pub fn new() -> Self {
        let mut menv_global = MEnv::new();
        for (name, typ) in [
            ("bool", typ::make::bool()),
            ("nat", typ::make::nat()),
            ("int", typ::make::int()),
            ("text", typ::make::text()),
        ] {
            let id = phrase!(node: name.into(), span: Span::default());
            let name = Name::Bare(id);
            menv_global.insert(name, typ);
        }
        Self {
            frees: NameSet::new(),
            venv: VEnv::new(),
            tdenv: TDEnv::new(),
            menv_global,
            menv_local: MEnv::new(),
        }
    }

    // - Adders

    pub fn add_free(&mut self, name: Name) {
        self.frees.insert(name);
    }

    pub fn add_frees(&mut self, names: &NameSet) {
        for name in names.iter() {
            self.add_free(name.clone());
        }
    }

    /// Adds the meta-variables a group or clause declares.
    pub fn add_metavars_local(&mut self, vars_local: &[ast::VarPrem]) {
        for var_prem in vars_local {
            self.menv_local
                .insert(Name::Bare(var_prem.id.clone()), var_prem.typ.clone());
        }
    }

    /// Records newly bound variables, keeping the first dimension seen.
    pub fn add_bounds(&mut self, venv: &VEnv) {
        for (id, dim) in venv.iter() {
            if !self.venv.contains_key(id) {
                self.venv.insert(id.clone(), dim.clone());
            }
        }
    }

    // - Definition loading

    /// Loads a type or meta-variable definition into the environments.
    pub fn load_def(&mut self, def_al: &ast::Def) {
        match &def_al.node {
            ast::DefKind::Typ(typ_def_al) => self.load_typ_def(typ_def_al),
            ast::DefKind::Var(var_def) => {
                let name = Name::Qualified(var_def.qid.clone());
                self.menv_global.insert(name, var_def.typ.clone());
            }
            _ => {}
        }
    }

    /// Stores an extern or defined type under its id.
    fn load_typ_def(&mut self, typ_def_al: &ast::TypDef) {
        match typ_def_al {
            ast::TypDef::Extern(extern_typ_al) => {
                self.tdenv
                    .insert(Name::Qualified(extern_typ_al.qid.clone()), TypeDef::Extern);
            }
            ast::TypDef::Defined(defined_typ_al) => {
                let typdef = TypeDef::Defined(
                    defined_typ_al.tparams.clone(),
                    Box::new(defined_typ_al.def_typ.clone()),
                );
                self.tdenv
                    .insert(Name::Qualified(defined_typ_al.qid.clone()), typdef);
            }
        }
    }

    /// Loads the type and meta-variable definitions of one module.
    fn load_module(&mut self, module_al: &ast::Module) {
        for def_al in &module_al.defs {
            self.load_def(def_al);
        }
    }

    /// Loads every type and meta-variable definition of the specification.
    pub fn load(&mut self, spec_al: &ast::Spec) {
        for module_al in spec_al {
            self.load_module(module_al);
        }
    }
}
