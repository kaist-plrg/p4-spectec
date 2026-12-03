//! Loaded definitions, local bindings, and shared context access
//!
//! Stage-specific loaders prepare definitions into `Global<R, F>`,
//! which also keeps the host's type definitions for extern types.
//! A `Context` borrows those globals and owns persistent local bindings;
//! cloning preserves its scope, while `localize` starts a fresh one.
//! `ReadContext`, `WriteContext`, and `IterContext` serve shared evaluation;
//! `FuncSignature` reads function types from each stage's prepared syntax.

use std::rc::Rc;

use crate::lang::{
    common::{ds::map::FrozenQIdMap, source::Span},
    data::{
        arena::Arena,
        frame::{Frame, FrameLayout},
        value::{
            flat::{self as value, Value, ValueKind},
            host::HostTyp,
        },
        var::SlotIdx,
    },
    traits::print::Print,
};

use crate::lang::il::prepared as ast;

use crate::diagnostic::{Label, Report};

use crate::runtime::{
    envs::{
        elab::TDEnv,
        interp::shared::{FrozenTDEnv, HTDEnv, MicroTDEnv, TypeDef},
    },
    typdef,
};

use crate::interp::shared::{
    backtrack::{Backtrack, ok, unwrap_from_result},
    error::{self, EntityKind, Error},
};

// = Entry names

/// Reads an entry name as a qualified name, like `Typing.Program_ok`.
pub fn qid_of_name(kind: EntityKind, name: &str) -> Result<ast::QId, Error> {
    ast::QId::parse(name).ok_or_else(|| {
        let diagnostic = error::context::binding_undefined(kind, name.to_owned());
        Box::new(Report::from(diagnostic))
    })
}

// = Function signatures

/// Reads a function type from a stage-specific prepared definition.
pub trait FuncSignature {
    /// Extracts the type parameters, parameter types, and return type.
    fn func_typ(&self) -> ast::FuncTyp;
}

// = Context access

/// Read access to value, type, and function bindings.
pub trait ReadContext {
    // == Values

    /// Finds the value bound at `slot`, if any.
    fn find_value_at_slot(&self, slot: SlotIdx) -> Option<&Value>;

    // == Types

    /// Finds a type definition, a type parameter locally, if any.
    fn find_typdef_opt(&self, typ_ref: &ast::TypRef) -> Option<&TypeDef>;
    /// Finds a type parameter bound by the current call.
    fn find_typdef_local_opt(&self, id: &ast::Id) -> Option<&TypeDef>;
    /// Finds a type in either scope or reports the lookup location.
    fn find_typdef(&self, typ_ref: &ast::TypRef) -> Result<&TypeDef, Error>;
    /// Finds the host's definition of an extern type, if any.
    fn find_host_typdef_opt(&self, typ_ref: &ast::TypRef) -> Option<HostTyp>;

    // == Functions

    /// The function definition type this context stores.
    type Func;

    /// Finds a global function definition.
    fn find_func(&self, qid: &ast::QId) -> Result<&Rc<Self::Func>, Error>;
    /// Finds the function value bound to `id`, if `id` is a function parameter of this call.
    fn find_func_param_opt(&self, id: &ast::Id) -> Option<Value>;
    /// Finds the type of a global function.
    fn find_func_typ(&self, qid: &ast::QId) -> Result<ast::FuncTyp, Error>;

    /// Names the global definition a call refers to: a parameter's function value, or itself.
    fn resolve_func_id(&self, arena: &Arena, ref_func: &ast::FuncRef) -> ast::QId {
        let id = match ref_func {
            ast::FuncRef::Global(qid) => return qid.clone(),
            ast::FuncRef::Local(id) => id,
        };
        match self
            .find_func_param_opt(id)
            .map(|value| arena.value.kind(value.node))
        {
            Some(ValueKind::Func(qid_global)) => {
                let id_global = crate::phrase!(node: Rc::clone(&qid_global.id.node), span: id.span);
                ast::QId::new(qid_global.module, id_global)
            }
            _ => unreachable!("function parameter must hold a function value"),
        }
    }
}

/// Write access to type, value, and function bindings.
pub trait WriteContext: ReadContext + Clone {
    // == Types

    /// Binds a type definition, rejecting duplicates only in the local scope.
    fn add_typdef_local(&mut self, id: ast::Id, typdef: TypeDef) -> Result<(), Error>;

    // == Values

    /// Binds a value to a slot.
    fn add_value_at_slot(&mut self, slot: SlotIdx, value: Value);
    /// Drops every value binding.
    fn clear_value_bindings(&mut self);

    // == Functions

    /// Binds a function parameter to the function value it receives.
    fn add_func_param(&mut self, id: &ast::Id, value: Value);
}

/// Context operations used by shared iteration evaluation.
pub trait IterContext: WriteContext {
    // == Input values

    /// Finds the list values bound to `vars`, requiring equal lengths.
    fn find_list_values_by_var<'arena>(
        &self,
        arena: &'arena Arena,
        vars: &[ast::Var],
    ) -> Result<Vec<&'arena [Value]>, Error>;

    /// Finds the option values bound to `vars`, all present or all absent.
    fn find_opt_values_by_var(
        &self,
        arena: &Arena,
        vars: &[ast::Var],
    ) -> Result<Option<Vec<Value>>, Error>;

    // == Output bindings

    /// Appends the values bound to `vars` to their columns.
    fn collect_values_by_var(
        &self,
        vars: &[ast::Var],
        values_by_var: &mut [Vec<Value>],
    ) -> Backtrack<()>;

    /// Binds each variable to the list of its column.
    fn bind_list_values_by_var(
        &mut self,
        arena: &mut Arena,
        vars: &[ast::Var],
        values_by_var: Vec<Vec<Value>>,
    ) -> Backtrack<()>;

    /// Binds each variable to the option built from its column.
    fn bind_opt_values_by_var(
        &mut self,
        arena: &mut Arena,
        vars: &[ast::Var],
        values_by_var: Vec<Vec<Value>>,
    ) -> Backtrack<()>;
}

// = Global definitions

/// Stores type definitions and prepared relation and function definitions.
#[derive(Debug)]
pub struct Global<R, F> {
    tdenv: FrozenTDEnv,
    htdenv: HTDEnv,
    renv: FrozenQIdMap<R>,
    fenv: FrozenQIdMap<Rc<F>>,
}

impl<R, F> Global<R, F> {
    // == Constructors

    /// Creates empty environments for a stage-specific loader.
    pub(crate) fn new(htdenv: HTDEnv) -> Self {
        Self {
            tdenv: FrozenTDEnv::new(),
            htdenv,
            renv: FrozenQIdMap::new(),
            fenv: FrozenQIdMap::new(),
        }
    }

    // == Checks

    /// Checks that the host defines every extern type in `tdenv`.
    pub(crate) fn check_htdenv(&self, tdenv: &TDEnv) -> Result<(), Error> {
        for (typ_ref, typdef_source) in tdenv.iter() {
            // Values of this type would match nothing
            let name = typ_ref.to_string();
            if matches!(typdef_source, typdef::TypeDef::Extern) && !self.htdenv.contains(&name) {
                let diagnostic = error::context::extern_type_undefined(name)
                    .with_label(Label::primary(&typ_ref.id().span, ""));
                return Err(Box::new(Report::from(diagnostic)));
            }
        }
        Ok(())
    }

    // == Inserters

    // - Types

    /// Inserts a global type, panicking if its name is already defined.
    pub(crate) fn insert_typdef(&mut self, qid: ast::QId, typdef: TypeDef) {
        // Elaboration already rejects duplicate type names
        let name = qid.to_string();
        let typdef_prev = self.tdenv.insert(qid, typdef);
        assert!(typdef_prev.is_none(), "global type definitions must be unique: {name}");
    }

    // - Relations

    /// Inserts a prepared relation, panicking if its name is already defined.
    pub(crate) fn insert_rel(&mut self, qid: ast::QId, rel: R)
    where
        R: Clone,
    {
        // Elaboration already rejects duplicate relation names
        let name = qid.to_string();
        let rel_prev = self.renv.insert(qid, rel);
        assert!(rel_prev.is_none(), "global relation definitions must be unique: {name}");
    }

    // - Functions

    /// Inserts a prepared function, panicking if its name is already defined.
    pub(crate) fn insert_func(&mut self, qid: ast::QId, func: F) {
        // Elaboration already rejects duplicate function names
        let name = qid.to_string();
        let func_prev = self.fenv.insert(qid, Rc::new(func));
        assert!(func_prev.is_none(), "global function definitions must be unique: {name}");
    }

    // == Freezing

    /// Ends loading; later insertions panic.
    pub(crate) fn freeze(&mut self) {
        self.tdenv.freeze();
        self.renv.freeze();
        self.fenv.freeze();
    }
}

// = Local bindings

/// Holds type parameters and values of one call; function arguments are values too.
#[derive(Clone, Debug, Default)]
struct Local {
    /// Type parameters bound to their type arguments.
    tdenv: MicroTDEnv,
    /// Value slots of the current callable.
    frame: Frame,
}

// = Execution context

/// Combines borrowed global definitions with local bindings of one call.
#[derive(Debug)]
pub struct Context<'global, R, F> {
    global: &'global Global<R, F>,
    local: Local,
}

impl<R, F> Clone for Context<'_, R, F> {
    fn clone(&self) -> Self {
        Self { global: self.global, local: self.local.clone() }
    }
}

impl<'global, R, F: FuncSignature> Context<'global, R, F> {
    // == Constructors

    /// Creates a context with no local bindings.
    pub fn new(global: &'global Global<R, F>) -> Self {
        Self { global, local: Local::default() }
    }

    /// Starts a fresh local scope over the same globals.
    pub fn localize(&self) -> Self {
        Self::new(self.global)
    }

    /// Starts a fresh local scope with the callee's frame layout.
    pub fn localize_with_layout(&self, layout: &Rc<FrameLayout>) -> Self {
        Self {
            global: self.global,
            local: Local { tdenv: MicroTDEnv::new(), frame: Frame::new(Rc::clone(layout)) },
        }
    }

    /// Keeps this call's type parameters and starts a fresh frame with the layout.
    pub fn localize_frame(&self, layout: &Rc<FrameLayout>) -> Self {
        Self {
            global: self.global,
            local: Local { frame: Frame::new(Rc::clone(layout)), ..self.local.clone() },
        }
    }

    // == Finders

    // - Relations

    /// Finds a relation in the global definitions.
    pub fn find_rel_opt(&self, qid: &ast::QId) -> Option<&'global R> {
        self.global.renv.get(qid)
    }

    /// Finds a global relation or reports the lookup location.
    pub fn find_rel(&self, qid: &ast::QId) -> Result<&'global R, Error> {
        self.find_rel_opt(qid).ok_or_else(|| {
            let diagnostic =
                error::context::binding_undefined(EntityKind::Relation, qid.to_string())
                    .with_label(Label::primary(&qid.id.span, ""));
            Box::new(Report::from(diagnostic))
        })
    }

    // == Adders

    // - Types

    /// Binds a type parameter locally; the id must be new.
    pub fn add_typdef(&mut self, id: ast::Id, typdef: TypeDef) -> Result<(), Error> {
        if self.find_typdef_local_opt(&id).is_some() {
            let diagnostic =
                error::context::binding_repeated(EntityKind::Type, id.node.to_string())
                    .with_label(Label::primary(&id.span, ""));
            return Err(Box::new(Report::from(diagnostic)));
        }
        self.local.tdenv.insert(id, typdef);
        Ok(())
    }
}

// = Read access

impl<R, F: FuncSignature> ReadContext for Context<'_, R, F> {
    type Func = F;

    // == Finders

    // - Values

    fn find_value_at_slot(&self, slot: SlotIdx) -> Option<&Value> {
        self.local.frame.get(slot)
    }

    // - Types

    fn find_typdef_local_opt(&self, id: &ast::Id) -> Option<&TypeDef> {
        self.local.tdenv.get(id)
    }

    fn find_typdef_opt<'a>(&'a self, typ_ref: &ast::TypRef) -> Option<&'a TypeDef> {
        match typ_ref {
            ast::TypRef::Local(tparam) => self.find_typdef_local_opt(tparam),
            ast::TypRef::Global(qid) => self.global.tdenv.get(qid),
        }
    }

    fn find_typdef<'a>(&'a self, typ_ref: &ast::TypRef) -> Result<&'a TypeDef, Error> {
        self.find_typdef_opt(typ_ref).ok_or_else(|| {
            let diagnostic =
                error::context::binding_undefined(EntityKind::Type, typ_ref.to_string())
                    .with_label(Label::primary(&typ_ref.id().span, ""));
            Box::new(Report::from(diagnostic))
        })
    }

    fn find_host_typdef_opt(&self, typ_ref: &ast::TypRef) -> Option<HostTyp> {
        match typ_ref {
            ast::TypRef::Global(qid) => self.global.htdenv.find(&qid.to_string()),
            ast::TypRef::Local(_) => None,
        }
    }

    // - Functions

    fn find_func(&self, qid: &ast::QId) -> Result<&Rc<Self::Func>, Error> {
        self.global.fenv.get(qid).ok_or_else(|| {
            let diagnostic =
                error::context::binding_undefined(EntityKind::Function, qid.to_string())
                    .with_label(Label::primary(&qid.id.span, ""));
            Box::new(Report::from(diagnostic))
        })
    }

    fn find_func_param_opt(&self, id: &ast::Id) -> Option<Value> {
        let slot = self.local.frame.layout().find_func_slot(id)?;
        // A callable binds its function parameters before running its body
        let value = self
            .local
            .frame
            .get(slot)
            .expect("function parameter must be bound");
        Some(*value)
    }

    fn find_func_typ(&self, qid: &ast::QId) -> Result<ast::FuncTyp, Error> {
        Ok(self.find_func(qid)?.func_typ())
    }
}

// = Write access

impl<R, F: FuncSignature> WriteContext for Context<'_, R, F> {
    // == Adders

    // - Types

    fn add_typdef_local(&mut self, id: ast::Id, typdef: TypeDef) -> Result<(), Error> {
        // A type parameter may shadow a global definition
        if self.local.tdenv.contains_key(&id) {
            let diagnostic =
                error::context::binding_repeated(EntityKind::Type, id.node.to_string())
                    .with_label(Label::primary(&id.span, ""));
            return Err(Box::new(Report::from(diagnostic)));
        }
        self.local.tdenv.insert(id, typdef);
        Ok(())
    }

    // - Values

    fn add_value_at_slot(&mut self, slot: SlotIdx, value: Value) {
        self.local.frame.set(slot, value);
    }

    // - Functions

    fn add_func_param(&mut self, id: &ast::Id, value: Value) {
        let slot = self
            .local
            .frame
            .layout()
            .find_func_slot(id)
            .expect("function parameter must have a prepared slot");
        self.local.frame.set(slot, value);
    }

    // == Clearing

    fn clear_value_bindings(&mut self) {
        // Keep the layout, drop the values
        self.local.frame.clear();
    }
}

// = Iteration access

impl<R, F: FuncSignature> IterContext for Context<'_, R, F> {
    // == Finders

    // - Values

    fn find_list_values_by_var<'a>(
        &self,
        arena: &'a Arena,
        vars: &[ast::Var],
    ) -> Result<Vec<&'a [Value]>, Error> {
        let mut values_by_var = Vec::with_capacity(vars.len());
        for var in vars {
            // Every variable must be bound
            let value = self
                .find_value_at_slot(var.slot)
                .expect("value must be bound");
            // Each variable must hold a list
            let values = value::get::list(arena, value).expect("iteration input must be a list");
            values_by_var.push(values);
        }
        // No variables: nothing to iterate
        let Some(values) = values_by_var.first() else {
            return Ok(Vec::new());
        };
        // All lists must have the same length
        let len = values.len();
        for values in &values_by_var {
            if values.len() != len {
                return Err(Box::new(
                    error::context::iteration_length_mismatch(len, values.len()).into(),
                ));
            }
        }
        Ok(values_by_var)
    }

    fn find_opt_values_by_var(
        &self,
        arena: &Arena,
        vars: &[ast::Var],
    ) -> Result<Option<Vec<Value>>, Error> {
        let mut values = Vec::with_capacity(vars.len());
        for var in vars {
            // Every variable must be bound
            let value = self
                .find_value_at_slot(var.slot)
                .expect("value must be bound");
            // Each variable must hold an option
            let value = value::get::opt(arena, value).expect("iteration input must be an option");
            values.push(value);
        }
        // All present, all absent, or a mismatch
        if values.iter().all(|value| value.is_some()) {
            Ok(Some(values.into_iter().flatten().collect()))
        } else if values.iter().all(|value| value.is_none()) {
            Ok(None)
        } else {
            Err(Box::new(error::context::iteration_optionality_mismatch().into()))
        }
    }

    // == Collectors

    // - Values

    fn collect_values_by_var(
        &self,
        vars: &[ast::Var],
        values_by_var: &mut [Vec<Value>],
    ) -> Backtrack<()> {
        // Append this row's value of each variable
        for (var, values) in vars.iter().zip(values_by_var) {
            values.push(
                *self
                    .find_value_at_slot(var.slot)
                    .expect("value must be bound"),
            );
        }
        ok!(())
    }

    // == Adders

    // - Values

    fn bind_list_values_by_var(
        &mut self,
        arena: &mut Arena,
        vars: &[ast::Var],
        values_by_var: Vec<Vec<Value>>,
    ) -> Backtrack<()> {
        for (var, values) in vars.iter().zip(values_by_var) {
            let typ = Rc::clone(&var.typ);
            // Each variable becomes a list one iteration outward
            let value = value::make::list(arena, typ, values, Span::default());
            let value = unwrap_from_result!(value, &Span::default());
            self.add_value_at_slot(var.slot, value);
        }
        ok!(())
    }

    fn bind_opt_values_by_var(
        &mut self,
        arena: &mut Arena,
        vars: &[ast::Var],
        values_by_var: Vec<Vec<Value>>,
    ) -> Backtrack<()> {
        for (var, values) in vars.iter().zip(values_by_var) {
            let typ = Rc::clone(&var.typ);
            // Each variable becomes an option one iteration outward
            let value = value::make::opt(arena, typ, values.into_iter().next(), Span::default());
            let value = unwrap_from_result!(value, &Span::default());
            self.add_value_at_slot(var.slot, value);
        }
        ok!(())
    }
}
