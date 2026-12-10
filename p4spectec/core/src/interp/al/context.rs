//! AL adapters for shared execution contexts
//!
//! `SpecEnv::load` prepares AL definitions into the shared environments.
//! `Context` retains the shared scope, binding, and iteration operations;
//! `FuncSignature` extracts types from prepared AL function definitions.

use crate::lang::common::Name;

use crate::lang::data::{
    frame::FrameLayout,
    notation::MixopArena,
    typ::{FuncTyp, make},
};

use crate::lang::al::{ast as source, prepared as ast};

use crate::runtime::envs::{
    elab::TDEnv,
    interp::shared::{HTDEnv, TypeDef},
};

use crate::interp::shared::{
    context::{self as shared, FuncSignature},
    error::Error,
    prepare::Prepare,
};

use super::prepare::PrepareContext;

// = Context aliases

/// Stores loaded AL definitions, prepared.
pub type SpecEnv = shared::Global<ast::RelDef, ast::MetaFuncDef>;

/// Holds local AL bindings over borrowed global definitions.
pub type Context<'global> = shared::Context<'global, ast::RelDef, ast::MetaFuncDef>;

// = Loading

impl SpecEnv {
    /// Loads a specification and prepares its definitions for slot execution,
    /// interning their notations into `arena_mixop`.
    ///
    /// Fails if the host has no type definition for a declared extern type;
    /// panics if a global definition is repeated.
    pub fn load(
        arena_mixop: &mut MixopArena,
        htdenv: HTDEnv,
        det: bool,
        tco: bool,
        spec: source::Spec,
    ) -> Result<Self, Error> {
        let mut loaded = Self::new(htdenv);
        let tdenv = loaded.load_typdefs(arena_mixop, &spec);
        loaded.check_htdenv(&tdenv)?;
        loaded.load_callables(arena_mixop, &tdenv, det, tco, spec);
        loaded.freeze();
        Ok(loaded)
    }

    /// Inserts prepared type definitions and returns their source forms.
    fn load_typdefs(&mut self, arena_mixop: &mut MixopArena, spec: &source::Spec) -> TDEnv {
        let mut tdenv = TDEnv::new();
        for def in spec.iter().flat_map(|module| &module.defs) {
            // Only types load in this pass
            let source::DefKind::Typ(typdef) = &def.node else {
                continue;
            };
            // Keep the source body for subtype checks
            let (qid, typdef_source, typdef) = match typdef {
                ast::TypDef::Extern(typdef) => {
                    (typdef.qid.clone(), TypeDef::Extern, TypeDef::Extern)
                }
                ast::TypDef::Defined(typdef) => {
                    let ast::DefinedTyp { qid, tparams, def_typ, .. } = typdef.as_ref();
                    let typdef_source =
                        TypeDef::Defined(tparams.clone(), Box::new(def_typ.clone()));
                    let def_typ = def_typ.clone().prepare(arena_mixop);
                    let def_typ = Box::new(def_typ);
                    let typdef = TypeDef::Defined(tparams.clone(), def_typ);
                    (qid.clone(), typdef_source, typdef)
                }
            };
            tdenv.insert(Name::Qualified(qid.clone()), typdef_source);
            self.insert_typdef(qid, typdef);
        }
        tdenv
    }

    /// Prepares relations and functions against the complete type definitions.
    fn load_callables(
        &mut self,
        arena_mixop: &mut MixopArena,
        tdenv: &TDEnv,
        det: bool,
        tco: bool,
        spec: source::Spec,
    ) {
        let mut layout = FrameLayout::default();
        let mut ctx = PrepareContext::new(arena_mixop, tdenv, &mut layout, det, tco);
        for def in spec.into_iter().flat_map(|module| module.defs) {
            match def.node {
                source::DefKind::Rel(rel) => {
                    // Each rule group of a relation is prepared into a callable with a frame layout
                    let rel = rel.prepare(&mut ctx);
                    let qid = match &rel {
                        ast::RelDef::Extern(rel) => &rel.qid,
                        ast::RelDef::Defined(rel) => &rel.qid,
                    };
                    self.insert_rel(qid.clone(), rel);
                }
                source::DefKind::MetaFunc(func) => {
                    // Prepare functions before sharing them with local bindings
                    let func = func.prepare(&mut ctx);
                    let qid = match &func {
                        ast::MetaFuncDef::Extern(func) => &func.qid,
                        ast::MetaFuncDef::Builtin(func) => &func.qid,
                        ast::MetaFuncDef::Table(func) => &func.qid,
                        ast::MetaFuncDef::Defined(func) => &func.qid,
                    };
                    self.insert_func(qid.clone(), func);
                }
                // Types loaded first; meta-variables carry no runtime state
                source::DefKind::Typ(_) | source::DefKind::Var(_) => {}
            }
        }
    }
}

// = Function signatures

impl FuncSignature for ast::MetaFuncDef {
    fn func_typ(&self) -> FuncTyp {
        fn param_typ(param: &ast::Param) -> ast::Typ {
            match &param.node {
                ast::ParamKind::Exp(typ) => typ.clone(),
                // A function parameter has a function type
                ast::ParamKind::Def(_, tparams, params, typ) => {
                    make::func(tparams.clone(), params.iter().map(param_typ).collect(), typ.clone())
                }
            }
        }
        // Read the signature without inspecting the callable body
        let (tparams, params, typ): (&[ast::TParam], &[ast::Param], &ast::Typ) = match self {
            ast::MetaFuncDef::Extern(func) => (&func.tparams, &func.params, &func.typ),
            ast::MetaFuncDef::Builtin(func) => (&func.tparams, &func.params, &func.typ),
            // Table functions have no type parameters
            ast::MetaFuncDef::Table(func) => (&[], &func.params, &func.typ),
            ast::MetaFuncDef::Defined(func) => (&func.tparams, &func.params, &func.typ),
        };
        // Preserve nested function parameters in the resulting type
        FuncTyp {
            tparams: tparams.to_vec(),
            typs_params: params.iter().map(param_typ).collect(),
            typ_ret: Box::new(typ.clone()),
        }
    }
}
