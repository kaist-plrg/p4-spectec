//! Elaboration bindings and operation-local fresh state
//!
//! `Context` holds the type, meta-variable, relation, and function environments
//! built while walking definitions,
//! plus the free identifiers of the rule or clause under elaboration.
//!
//! A declaration registers an empty definition (`add_defined_rel`),
//! later definitions attach bodies to it (`add_defined_rule_group`),
//! and population takes the completed body back out (`take_defined_rel`).
//!
//! Lookups come in three forms:
//! `find_*_opt` returns an option,
//! `find_*` a located undefined error,
//! and `bound_*` a boolean.
//!
//! References arrive resolved, so `qref` reads the key of their environment:
//! a bare reference is a local binder, a qualified one a module's declaration.
//! `scope` resolves the meta-variable of a variable, which is not a reference.

use std::rc::Rc;

use crate::lang::{
    common::{
        Id, ModId, QId, QRef, TypRef,
        ds::{map::QRefMap, set::IdSet},
        source::Span,
    },
    data::typ,
    hints::input::InputHint,
};

use crate::lang::el::ast as el;

use crate::lang::il::ast;

use crate::runtime::{
    envs::elab::{FEnv, MEnv, REnv, TDEnv},
    typdef::TypeDef,
};

use crate::phrase;

use crate::pass::resolve::{FileScope, Namespace};

use super::error::{self, ElabError};

/// Bindings and fresh state threaded through one elaboration operation.
#[derive(Clone, Debug)]
pub(super) struct Context {
    /// Free identifiers of the rule or clause under elaboration.
    pub(super) frees: IdSet,
    /// Type definitions.
    pub(super) tdenv: TDEnv,
    /// Meta-variable types.
    pub(super) menv: MEnv,
    /// Relation definitions.
    pub(super) renv: REnv,
    /// Function definitions.
    pub(super) fenv: FEnv,
    /// The module, uses, and visible declarations of the file under elaboration.
    pub(super) scope: Rc<FileScope>,
}

/// Reads the environment key of a resolved reference.
///
/// After `resolve`, a bare reference is a local binder
/// and a qualified one names its module's declaration.
pub(super) fn qref(reference: &el::Ref) -> QRef {
    match reference {
        el::Ref::Bare(id) => QRef::Local(id.clone()),
        el::Ref::Qualified(..) => QRef::Global(qid(reference)),
    }
}

/// Reads the declaration a resolved reference names, for a namespace without locals.
///
/// Relations have no local binders, so `resolve` qualifies every reference to one.
pub(super) fn qid(reference: &el::Ref) -> QId {
    match reference {
        el::Ref::Qualified(module, id) => QId::new(ModId::from_name(module), id.clone()),
        el::Ref::Bare(_) => unreachable!("resolve qualifies every relation reference"),
    }
}

impl Context {
    // == Constructors

    /// Creates a context with the primitive meta-variables
    /// `bool`, `nat`, `int`, and `text` bound to their types.
    pub(super) fn new() -> Self {
        // Primitive types are predeclared meta-variables, local to every module
        let mut menv = MEnv::new();
        for (name, typ) in [
            ("bool", typ::make::bool()),
            ("nat", typ::make::nat()),
            ("int", typ::make::int()),
            ("text", typ::make::text()),
        ] {
            let id = phrase!(node: name.into(), span: Span::default());
            menv.insert(QRef::Local(id), typ);
        }
        Self {
            frees: IdSet::new(),
            tdenv: TDEnv::new(),
            menv,
            renv: REnv::new(),
            fenv: FEnv::new(),
            scope: Rc::new(FileScope::default()),
        }
    }

    // == Finders

    // - Type definitions

    pub(super) fn find_typdef_opt(&self, typ_ref: &TypRef) -> Option<&TypeDef> {
        self.tdenv.get(typ_ref)
    }

    pub(super) fn find_typdef(&self, typ_ref: &TypRef) -> Result<&TypeDef, ElabError> {
        self.find_typdef_opt(typ_ref)
            .ok_or_else(|| error::decl::type_undefined(typ_ref.id()))
    }

    // - Meta-variables

    pub(super) fn find_metavar_opt(&self, qref: &QRef) -> Option<&ast::Typ> {
        self.menv.get(qref)
    }

    // - Relations

    /// Finds a relation only when it is defined rather than extern.
    pub(super) fn find_defined_rel_opt(&self, qref: &QRef) -> Option<&ast::DefinedRel> {
        match self.renv.get(qref)? {
            ast::RelDef::Defined(defined_rel_il) => Some(defined_rel_il),
            ast::RelDef::Extern(_) => None,
        }
    }

    pub(super) fn find_defined_rel(&self, qref: &QRef) -> Result<&ast::DefinedRel, ElabError> {
        match self.renv.get(qref) {
            // Rules attach only to defined relations
            Some(ast::RelDef::Defined(rel_il)) => Ok(rel_il),
            // Extern declarations identify the reason rules are forbidden
            Some(ast::RelDef::Extern(rel_il)) => {
                Err(error::decl::relation_extern_rule_unsupported(qref.id(), &rel_il.id.span))
            }
            // Missing user names remain located errors
            None => Err(error::decl::relation_rule_undefined(qref.id())),
        }
    }

    /// Finds the notation type and input hint of any relation.
    pub(super) fn find_rel_signature_opt(&self, qref: &QRef) -> Option<(&ast::NotTyp, &InputHint)> {
        match self.renv.get(qref)? {
            ast::RelDef::Extern(extern_rel_il) => {
                Some((&extern_rel_il.not_typ, &extern_rel_il.input_hint))
            }
            ast::RelDef::Defined(defined_rel_il) => {
                Some((&defined_rel_il.not_typ, &defined_rel_il.input_hint))
            }
        }
    }

    pub(super) fn find_rel_signature(
        &self,
        qref: &QRef,
    ) -> Result<(&ast::NotTyp, &InputHint), ElabError> {
        self.find_rel_signature_opt(qref)
            .ok_or_else(|| error::decl::relation_undefined(qref.id()))
    }

    /// Finds the original identifier of a regular or otherwise rule group.
    fn find_rule_group_id(&self, relid: &QRef, groupid: &Id) -> Option<&Id> {
        let rel_il = self.find_defined_rel_opt(relid)?;
        rel_il
            .rule_groups
            .iter()
            .map(|group| &group.node.id)
            .chain(rel_il.else_group.iter().map(|group| &group.node.id))
            .find(|id| id.node == groupid.node)
    }

    // - Functions

    /// Finds a function only when it is a table function.
    pub(super) fn find_table_func_opt(&self, qref: &QRef) -> Option<&ast::TableFunc> {
        match self.fenv.get(qref)? {
            ast::MetaFuncDef::Table(table_func_il) => Some(table_func_il),
            _ => None,
        }
    }

    pub(super) fn find_table_func(&self, qref: &QRef) -> Result<&ast::TableFunc, ElabError> {
        match self.fenv.get_key_value(qref) {
            // Table declarations admit row definitions
            Some((_, ast::MetaFuncDef::Table(func_il))) => Ok(func_il),
            // A different function kind is present, so relate its declaration
            Some((key_previous, _)) => {
                Err(error::decl::function_table_required(qref.id(), &key_previous.id().span))
            }
            // A missing table has no related declaration
            None => Err(error::decl::function_table_undefined(qref.id())),
        }
    }

    /// Finds a function only when it is defined by clauses.
    pub(super) fn find_defined_func_opt(&self, qref: &QRef) -> Option<&ast::DefinedFunc> {
        match self.fenv.get(qref)? {
            ast::MetaFuncDef::Defined(defined_func_il) => Some(defined_func_il),
            _ => None,
        }
    }

    pub(super) fn find_defined_func(&self, qref: &QRef) -> Result<&ast::DefinedFunc, ElabError> {
        self.find_defined_func_opt(qref)
            .ok_or_else(|| error::decl::function_declaration_required(qref.id()))
    }

    /// Finds the declaration identifier and signature of any function.
    pub(super) fn find_func_signature_opt(
        &self,
        qref: &QRef,
    ) -> Option<(&Id, &[ast::TParam], &[ast::Param], &ast::Typ)> {
        let (key_declaration, func_il) = self.fenv.get_key_value(qref)?;
        let (tparams, params, typ_ret) = match func_il {
            ast::MetaFuncDef::Extern(func_il) => {
                (func_il.tparams.as_slice(), func_il.params.as_slice(), &func_il.typ)
            }
            ast::MetaFuncDef::Builtin(func_il) => {
                (func_il.tparams.as_slice(), func_il.params.as_slice(), &func_il.typ)
            }
            // Table functions take no type parameters
            ast::MetaFuncDef::Table(func_il) => (&[][..], func_il.params.as_slice(), &func_il.typ),
            ast::MetaFuncDef::Defined(func_il) => {
                (func_il.tparams.as_slice(), func_il.params.as_slice(), &func_il.typ)
            }
        };
        Some((key_declaration.id(), tparams, params, typ_ret))
    }

    /// Finds a signature or reports the undefined function at its use.
    pub(super) fn find_func_signature(
        &self,
        qref: &QRef,
    ) -> Result<(&Id, &[ast::TParam], &[ast::Param], &ast::Typ), ElabError> {
        self.find_func_signature_opt(qref)
            .ok_or_else(|| error::decl::function_undefined(qref.id()))
    }

    // == Modules

    /// Qualifies a declared name by the current module.
    pub(super) fn qualify(&self, id: &Id) -> QId {
        QId::new(self.scope.module, id.clone())
    }

    /// Resolves a meta-variable prefix, a local binder first.
    pub(super) fn resolve_metavar(&self, id: &Id) -> Result<QRef, ElabError> {
        let local = QRef::Local(id.clone());
        if self.menv.contains_key(&local) {
            return Ok(local);
        }
        self.scope
            .resolve_bare(Namespace::Metavar, id)
            .map(QRef::Global)
    }

    /// Finds the binding a new local binder would shadow:
    /// a local of the same name or a global the current module sees.
    pub(super) fn find_shadowed<'env, V>(
        &self,
        env: &'env QRefMap<V>,
        namespace: Namespace,
        id: &Id,
    ) -> Option<&'env QRef> {
        let local = QRef::Local(id.clone());
        if let Some((key, _)) = env.get_key_value(&local) {
            return Some(key);
        }
        let qid = self.scope.resolve_bare(namespace, id).ok()?;
        env.get_key_value(&QRef::Global(qid)).map(|(key, _)| key)
    }

    // == Adders

    // - Free variables

    pub(super) fn add_free(&mut self, id: Id) {
        self.frees.insert(id);
    }

    pub(super) fn add_frees(&mut self, ids: &IdSet) {
        for id in ids.iter().cloned() {
            self.add_free(id);
        }
    }

    pub(super) fn reset_frees(&mut self) {
        self.frees = IdSet::new();
    }

    // - Meta-variables

    /// Binds a meta-variable, global to the current module or local.
    pub(super) fn add_metavar(&mut self, qref: QRef, typ: ast::Typ) -> Result<(), ElabError> {
        let key_previous = match &qref {
            // A declaration clashes within its module and with the primitives
            QRef::Global(qid) => self
                .menv
                .get_key_value(&qref)
                .or_else(|| self.menv.get_key_value(&QRef::Local(qid.id.clone())))
                .map(|(key, _)| key),
            // A local binder clashes with what it would shadow
            QRef::Local(id) => self.find_shadowed(&self.menv, Namespace::Metavar, id),
        };
        // Keep the original binding for the related label
        if let Some(key_previous) = key_previous {
            return Err(error::decl::meta_variable_repeated(qref.id(), &key_previous.id().span));
        }
        self.menv.insert(qref, typ);
        Ok(())
    }

    // - Type definitions

    /// Declares a type of the current module.
    pub(super) fn add_typdef(&mut self, id: &Id, typdef: TypeDef) -> Result<(), ElabError> {
        let typ_ref = QRef::Global(self.qualify(id));
        if let Some((key_previous, _)) = self.tdenv.get_key_value(&typ_ref) {
            return Err(error::typ::type_declaration_repeated(id, &key_previous.id().span));
        }
        self.tdenv.insert(typ_ref, typdef);
        Ok(())
    }

    /// Binds a type parameter as a type and as a meta-variable of that type.
    pub(super) fn add_tparam(&mut self, tparam: ast::TParam) -> Result<(), ElabError> {
        if let Some(key_previous) = self.find_shadowed(&self.tdenv, Namespace::Typ, &tparam) {
            return Err(error::typ::type_parameter_repeated(&tparam, &key_previous.id().span));
        }
        if let Some(key_previous) = self.find_shadowed(&self.menv, Namespace::Metavar, &tparam) {
            return Err(error::typ::type_parameter_repeated(&tparam, &key_previous.id().span));
        }
        let typ_ref = QRef::Local(tparam.clone());
        let typ = typ::make::var(typ_ref.clone(), vec![]);
        self.tdenv.insert(typ_ref.clone(), TypeDef::Parameter);
        self.add_metavar(typ_ref, typ)
    }

    pub(super) fn add_tparams(&mut self, tparams: &[ast::TParam]) -> Result<(), ElabError> {
        for tparam in tparams {
            self.add_tparam(tparam.clone())?;
        }
        Ok(())
    }

    // - Relations

    pub(super) fn add_extern_rel(
        &mut self,
        extern_rel_il: ast::ExternRel,
    ) -> Result<(), ElabError> {
        let qref = QRef::Global(self.qualify(&extern_rel_il.id));
        if let Some((key_previous, _)) = self.renv.get_key_value(&qref) {
            return Err(error::decl::relation_extern_repeated(qref.id(), &key_previous.id().span));
        }
        self.renv
            .insert(qref, ast::RelDef::Extern(Box::new(extern_rel_il)));
        Ok(())
    }

    pub(super) fn add_defined_rel(
        &mut self,
        defined_rel_il: ast::DefinedRel,
    ) -> Result<(), ElabError> {
        let qref = QRef::Global(self.qualify(&defined_rel_il.id));
        if let Some((key_previous, _)) = self.renv.get_key_value(&qref) {
            return Err(error::decl::relation_repeated(qref.id(), &key_previous.id().span));
        }
        self.renv
            .insert(qref, ast::RelDef::Defined(Box::new(defined_rel_il)));
        Ok(())
    }

    /// Attaches an elaborated rule group to its defined relation.
    pub(super) fn add_defined_rule_group(
        &mut self,
        relid: &QRef,
        rule_group: ast::RuleGroup,
    ) -> Result<(), ElabError> {
        // [elab_rule_group] has already admitted a defined relation
        assert!(self.find_defined_rel_opt(relid).is_some());
        let groupid = &rule_group.node.id;
        if let Some(id_previous) = self.find_rule_group_id(relid, groupid) {
            return Err(error::decl::relation_rule_group_repeated(groupid, &id_previous.span));
        }
        let ast::RelDef::Defined(defined_rel_il) =
            self.renv.get_mut(relid).expect("defined relation")
        else {
            unreachable!("checked defined relation")
        };
        defined_rel_il.rule_groups.push(rule_group);
        Ok(())
    }

    /// Attaches the single otherwise group to its defined relation.
    pub(super) fn add_defined_else_group(
        &mut self,
        relid: &QRef,
        else_group: ast::ElseGroup,
    ) -> Result<(), ElabError> {
        // [elab_rule_group] has already admitted a defined relation
        assert!(self.find_defined_rel_opt(relid).is_some());
        let groupid = &else_group.node.id;
        if let Some(id_previous) = self.find_rule_group_id(relid, groupid) {
            return Err(error::decl::relation_rule_group_repeated(groupid, &id_previous.span));
        }
        let ast::RelDef::Defined(defined_rel_il) =
            self.renv.get_mut(relid).expect("defined relation")
        else {
            unreachable!("checked defined relation")
        };
        // A relation has at most one otherwise group
        if let Some(group_previous) = &defined_rel_il.else_group {
            return Err(error::decl::relation_otherwise_repeated(
                relid.id(),
                &else_group.span,
                &group_previous.span,
            ));
        }
        defined_rel_il.else_group = Some(else_group);
        Ok(())
    }

    // - Functions

    pub(super) fn add_extern_func(
        &mut self,
        extern_func_il: ast::ExternFunc,
    ) -> Result<(), ElabError> {
        let qref = QRef::Global(self.qualify(&extern_func_il.id));
        // Check the shared namespace before storing this declaration kind
        if let Some((key_previous, _)) = self.fenv.get_key_value(&qref) {
            return Err(error::decl::function_extern_repeated(qref.id(), &key_previous.id().span));
        }
        self.fenv
            .insert(qref, ast::MetaFuncDef::Extern(extern_func_il));
        Ok(())
    }

    pub(super) fn add_builtin_func(
        &mut self,
        builtin_func_il: ast::BuiltinFunc,
    ) -> Result<(), ElabError> {
        let qref = QRef::Global(self.qualify(&builtin_func_il.id));
        // Check the shared namespace before storing this declaration kind
        if let Some((key_previous, _)) = self.fenv.get_key_value(&qref) {
            return Err(error::decl::function_builtin_repeated(qref.id(), &key_previous.id().span));
        }
        self.fenv
            .insert(qref, ast::MetaFuncDef::Builtin(builtin_func_il));
        Ok(())
    }

    pub(super) fn add_table_func(
        &mut self,
        table_func_il: ast::TableFunc,
    ) -> Result<(), ElabError> {
        let qref = QRef::Global(self.qualify(&table_func_il.id));
        // Check the shared namespace before storing this declaration kind
        if let Some((key_previous, _)) = self.fenv.get_key_value(&qref) {
            return Err(error::decl::function_table_repeated(qref.id(), &key_previous.id().span));
        }
        self.fenv
            .insert(qref, ast::MetaFuncDef::Table(table_func_il));
        Ok(())
    }

    /// Binds a defined function, global to the current module or a parameter.
    pub(super) fn add_defined_func(
        &mut self,
        qref: QRef,
        defined_func_il: ast::DefinedFunc,
    ) -> Result<(), ElabError> {
        let key_previous = match &qref {
            // A declaration clashes within its module
            QRef::Global(_) => self.fenv.get_key_value(&qref).map(|(key, _)| key),
            // A parameter clashes with what it would shadow
            QRef::Local(id) => self.find_shadowed(&self.fenv, Namespace::Func, id),
        };
        if let Some(key_previous) = key_previous {
            return Err(error::decl::function_repeated(qref.id(), &key_previous.id().span));
        }
        self.fenv
            .insert(qref, ast::MetaFuncDef::Defined(Box::new(defined_func_il)));
        Ok(())
    }

    /// Stores the rows of a declared table function, which must still be empty.
    pub(super) fn add_table_func_rows(
        &mut self,
        qref: &QRef,
        table_rows: Vec<ast::TableRow>,
    ) -> Result<(), ElabError> {
        // [elab_table_def] has already admitted the table before elaborating rows
        let table_func_il = self
            .find_table_func_opt(qref)
            .expect("elaborated table declaration");
        // The later table identifier owns the failure, the earlier row is related
        if let Some(row_previous) = table_func_il.rows.first() {
            return Err(error::decl::table_row_repeated(qref.id(), &row_previous.span));
        }
        let ast::MetaFuncDef::Table(table_func_il) =
            self.fenv.get_mut(qref).expect("table function")
        else {
            unreachable!("checked table function")
        };
        table_func_il.rows = table_rows;
        Ok(())
    }

    /// Appends a clause to a declared function.
    pub(super) fn add_defined_func_clause(&mut self, qref: &QRef, clause: ast::Clause) {
        // [elab_clause] has already admitted the matching function declaration
        assert!(self.find_defined_func_opt(qref).is_some());
        let ast::MetaFuncDef::Defined(defined_func_il) =
            self.fenv.get_mut(qref).expect("defined function")
        else {
            unreachable!("checked defined function")
        };
        defined_func_il.clauses.push(clause);
    }

    /// Sets the single otherwise clause of a declared function.
    pub(super) fn add_defined_func_else_clause(
        &mut self,
        qref: &QRef,
        else_clause: ast::ElseClause,
    ) -> Result<(), ElabError> {
        // [elab_clause] has already admitted the matching function declaration
        assert!(self.find_defined_func_opt(qref).is_some());
        let ast::MetaFuncDef::Defined(defined_func_il) =
            self.fenv.get_mut(qref).expect("defined function")
        else {
            unreachable!("checked defined function")
        };
        // A function has at most one otherwise clause
        if let Some(clause_previous) = &defined_func_il.else_clause {
            return Err(error::decl::function_otherwise_repeated(
                qref.id(),
                &else_clause.span,
                &clause_previous.span,
            ));
        }
        defined_func_il.else_clause = Some(else_clause);
        Ok(())
    }

    // == Definition extraction

    // - Relations

    /// Removes a defined relation and returns it with its rule groups.
    pub(super) fn take_defined_rel(&mut self, qref: &QRef) -> ast::DefinedRel {
        // [elab_def] registers declarations before [populate_defs] consumes them
        let Some(ast::RelDef::Defined(defined_rel_il)) = self.renv.remove(qref) else {
            unreachable!("registered declaration")
        };
        *defined_rel_il
    }

    // - Functions

    /// Removes a table function and returns it with its collected rows.
    pub(super) fn take_table_func(&mut self, qref: &QRef) -> ast::TableFunc {
        // [elab_def] registers declarations before [populate_defs] consumes them
        let Some(ast::MetaFuncDef::Table(table_func_il)) = self.fenv.remove(qref) else {
            unreachable!("registered declaration")
        };
        table_func_il
    }

    /// Removes a defined function and returns it with its collected clauses.
    pub(super) fn take_defined_func(&mut self, qref: &QRef) -> ast::DefinedFunc {
        // [elab_def] registers declarations before [populate_defs] consumes them
        let Some(ast::MetaFuncDef::Defined(defined_func_il)) = self.fenv.remove(qref) else {
            unreachable!("registered declaration")
        };
        *defined_func_il
    }

    // == Updaters

    // - Type definitions

    /// Replaces the definition of an already-declared type.
    pub(super) fn update_typdef(&mut self, typ_ref: &TypRef, typdef: TypeDef) {
        // [elab_typ_def] first admits an existing type binding
        let typdef_stored = self
            .tdenv
            .get_mut(typ_ref)
            .expect("admitted type definition");
        *typdef_stored = typdef;
    }
}
