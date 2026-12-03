//! Definition and hint state for prose conversion
//!
//! `Context` holds the hint environment keyed by definition,
//! the meta-variable environment used to invent fresh expressions,
//! the module of the definitions being converted,
//! and the relation or function being converted as the namespace.

use crate::lang::{
    common::{ModId, QRef, source::Span},
    data::{notation::tree::Mixop, typ},
    hints::{alter, fields},
};

use crate::lang::il;

use crate::lang::sl::ast::{self as sl, FuncRef, Id, QId, TypRef};

use crate::lang::pl::annot::{Hints, HintsKind};

use crate::runtime::envs::{algo::MEnv, prosify::HEnv};

use super::{ProseError, error};

// == Context

#[derive(Debug)]
/// Hints and meta-variables collected from the whole specification.
pub(super) struct Context {
    /// The module whose definitions are being converted.
    id_module: ModId,
    /// The relation or function whose body is being converted.
    id_namespace: Option<QId>,
    /// Prose hints by case, function, and relation.
    henv: HEnv,
    /// Meta-variable types, seeded with the builtin types.
    menv: MEnv,
}

impl Context {
    // - Constructor

    /// Seeds the meta-variables with `bool`, `nat`, `int`, and `text`.
    fn init() -> Self {
        let mut menv = MEnv::new();
        for (text_name, typ) in [
            ("bool", typ::make::bool()),
            ("nat", typ::make::nat()),
            ("int", typ::make::int()),
            ("text", typ::make::text()),
        ] {
            let id = crate::phrase! { node: text_name.into(), span: Span::default() };
            menv.insert(QRef::Local(id), typ);
        }
        Self { id_module: ModId::default(), id_namespace: None, henv: HEnv::default(), menv }
    }

    // - Module and namespace

    /// Enters the module whose definitions are converted next.
    pub(super) fn enter_module(&mut self, id_module: ModId) {
        self.id_module = id_module;
    }

    /// Qualifies a declared name by the current module.
    pub(super) fn qualify(&self, id: &Id) -> QId {
        QId::new(self.id_module, id.clone())
    }

    /// Enters the definition whose body is converted next.
    pub(super) fn set_namespace(&mut self, id_namespace: QId) {
        self.id_namespace = Some(id_namespace);
    }

    /// The current definition; set before any body is converted.
    pub(super) fn namespace(&self) -> &QId {
        self.id_namespace
            .as_ref()
            .expect("relation conversion establishes its namespace")
    }

    // - Hint lookup

    /// The hints of a meta-function; a function parameter has none.
    pub(super) fn hints_func(&self, func_ref: &FuncRef) -> Option<&Hints> {
        match func_ref {
            QRef::Global(qid_func) => self.henv.get_func(qid_func),
            QRef::Local(_) => None,
        }
    }

    /// The hints of a relation.
    pub(super) fn hints_rel(&self, qid_rel: &QId) -> Option<&Hints> {
        self.henv.get_rel(qid_rel)
    }

    /// The hints of a variant case; a type parameter has none.
    pub(super) fn hints_case(&self, typ_ref: &TypRef, mixop: &Mixop) -> Option<&Hints> {
        match typ_ref {
            QRef::Global(qid_typ) => self.henv.get_case(qid_typ, mixop),
            QRef::Local(_) => None,
        }
    }

    // - Metavariables

    /// The meta-variable environment.
    pub(super) fn menv(&self) -> &MEnv {
        &self.menv
    }

    // - Adders

    /// Records a meta-variable from validated SL.
    fn add_metavar(&mut self, id_metavar: &Id, typ: il::ast::Typ) {
        // Elaboration rejects duplicates within a module
        let qref = QRef::Global(self.qualify(id_metavar));
        assert!(!self.menv.contains_key(&qref), "elaboration rejects duplicate meta-variables");
        self.menv.insert(qref, typ);
    }

    // - Hint loading

    /// Reads alteration hints while retaining their expression locations.
    fn load_alter_hints(hints: &mut Hints, hints_sl: &[sl::Hint]) {
        for sl::Hint { id: id_hint, exp: exp_hint } in hints_sl {
            let hint = match id_hint.node.as_ref() {
                "prose" => &mut hints.node.prose,
                "prose_in" => &mut hints.node.prose_in,
                "prose_out" => &mut hints.node.prose_out,
                "prose_true" => &mut hints.node.prose_true,
                "prose_false" => &mut hints.node.prose_false,
                _ => continue,
            };
            *hint = Some(alter::init(exp_hint));
        }
    }

    /// Reads field names and checks their count when a syntax case supplies it.
    fn load_field_hints(
        hints: &mut Hints,
        hints_sl: &[sl::Hint],
        num_fields: Option<usize>,
    ) -> Result<(), ProseError> {
        for sl::Hint { id: id_hint, exp: exp_hint } in hints_sl {
            // Other hints belong to their own loaders
            if id_hint.node.as_ref() != "prose_fields" {
                continue;
            }
            // Field hints require text names on every declaration kind
            let hint = fields::init(exp_hint)
                .map_err(|exp| error::field_hint_element_invalid(id_hint, exp, &hints.span))?;
            // Validate each case hint before a later hint can replace it
            if let Some(num_fields) = num_fields {
                fields::validate(&hint, num_fields).map_err(
                    |fields::FieldError::FieldCountMismatch { expected, actual }| {
                        error::field_hint_arity_mismatch(&hints.span, &hint, expected, actual)
                    },
                )?;
            }
            hints.node.prose_fields = Some(hint);
        }
        Ok(())
    }

    // - Definition loading

    /// Records what one definition contributes: meta-variables and hints.
    fn load_def(&mut self, def_sl: &sl::Def) -> Result<(), ProseError> {
        match &def_sl.node {
            sl::DefKind::Typ(def_typ_sl) => self.load_typ_def(def_typ_sl),
            sl::DefKind::Var(def_var_sl) => {
                self.load_var_def(def_var_sl);
                Ok(())
            }
            sl::DefKind::Rel(def_rel_sl) => self.load_rel_def(def_rel_sl),
            sl::DefKind::MetaFunc(def_func_sl) => self.load_func_def(def_func_sl),
        }
    }

    /// Records a type definition.
    fn load_typ_def(&mut self, def_typ_sl: &sl::TypDef) -> Result<(), ProseError> {
        match def_typ_sl {
            sl::TypDef::Extern(def_typ_sl) => {
                self.load_extern_typ_def(def_typ_sl);
                Ok(())
            }
            sl::TypDef::Defined(def_typ_sl) => self.load_defined_typ_def(def_typ_sl),
        }
    }

    /// An extern type names itself as a meta-variable.
    fn load_extern_typ_def(&mut self, def_typ_sl: &sl::ExternTyp) {
        let typ = crate::phrase! {
            node: il::ast::TypKind::Var(QRef::Global(self.qualify(&def_typ_sl.id)), Vec::new()),
            span: def_typ_sl.id.span,
        };
        self.add_metavar(&def_typ_sl.id, typ);
    }

    /// A monomorphic type names itself; each variant case adds its hints.
    fn load_defined_typ_def(&mut self, def_typ_sl: &sl::DefinedTyp) -> Result<(), ProseError> {
        // Only monomorphic types can be meta-variables
        if def_typ_sl.tparams.is_empty() {
            let typ = crate::phrase! {
                node: il::ast::TypKind::Var(
                    QRef::Global(self.qualify(&def_typ_sl.id)),
                    Vec::new(),
                ),
                span: def_typ_sl.id.span,
            };
            self.add_metavar(&def_typ_sl.id, typ);
        }
        // Only variant cases carry prose hints
        let il::ast::DefTypKind::Variant(cases) = &def_typ_sl.def_typ.node else {
            return Ok(());
        };
        for il::ast::TypCase { not_typ, hints: hints_sl, .. } in cases {
            let mut hints = crate::phrase! { node: HintsKind::default(), span: not_typ.span };
            Self::load_alter_hints(&mut hints, hints_sl);
            Self::load_field_hints(&mut hints, hints_sl, Some(not_typ.node.args().len()))?;
            self.henv.insert_case(
                &self.qualify(&def_typ_sl.id),
                not_typ.node.mixop().as_ref(),
                hints,
            );
        }
        Ok(())
    }

    /// A meta-variable declaration.
    fn load_var_def(&mut self, def_var_sl: &sl::VarDef) {
        self.add_metavar(&def_var_sl.id, def_var_sl.typ.clone());
    }

    /// A relation's hints, extern or defined.
    fn load_rel_def(&mut self, def_rel_sl: &sl::RelDef) -> Result<(), ProseError> {
        let (id_rel, hints_sl) = match def_rel_sl {
            sl::RelDef::Extern(def_rel_sl) => (&def_rel_sl.id, &def_rel_sl.hints),
            sl::RelDef::Defined(def_rel_sl) => (&def_rel_sl.id, &def_rel_sl.hints),
        };
        let mut hints = crate::phrase! { node: HintsKind::default(), span: id_rel.span };
        Self::load_alter_hints(&mut hints, hints_sl);
        Self::load_field_hints(&mut hints, hints_sl, None)?;
        self.henv.insert_rel(&self.qualify(id_rel), hints);
        Ok(())
    }

    /// A function's hints, whatever its kind.
    fn load_func_def(&mut self, def_func_sl: &sl::MetaFuncDef) -> Result<(), ProseError> {
        let (id_func, hints_sl) = match def_func_sl {
            sl::MetaFuncDef::Extern(def_func_sl) => (&def_func_sl.id, &def_func_sl.hints),
            sl::MetaFuncDef::Builtin(def_func_sl) => (&def_func_sl.id, &def_func_sl.hints),
            sl::MetaFuncDef::Table(def_func_sl) => (&def_func_sl.id, &def_func_sl.hints),
            sl::MetaFuncDef::Defined(def_func_sl) => (&def_func_sl.id, &def_func_sl.hints),
        };
        let mut hints = crate::phrase! { node: HintsKind::default(), span: id_func.span };
        Self::load_alter_hints(&mut hints, hints_sl);
        Self::load_field_hints(&mut hints, hints_sl, None)?;
        self.henv.insert_func(&self.qualify(id_func), hints);
        Ok(())
    }

    /// Builds the context from every definition in source order.
    pub(super) fn load(spec_sl: &sl::Spec) -> Result<Self, ProseError> {
        let mut ctx = Self::init();
        for module_sl in spec_sl {
            ctx.enter_module(module_sl.id);
            for def_sl in &module_sl.defs {
                ctx.load_def(def_sl)?;
            }
        }
        Ok(ctx)
    }
}
