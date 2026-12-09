//! Elaboration bindings and operation-local fresh state
//!
//! `Context` holds the type, meta-variable, relation, and function environments
//! built while walking definitions,
//! plus the free names of the rule or clause under elaboration.
//! Definitions are keyed by qualified name, `A#t`;
//! type and function parameters, and premise variables, by bare name.
//!
//! A declaration registers an empty definition (`add_defined_rel`),
//! later definitions attach bodies to it (`add_defined_rule_group`),
//! and population takes the completed body back out (`take_defined_rel`).
//!
//! Lookups come in three forms:
//! `find_*_opt` returns an option,
//! `find_*` a located undefined error,
//! and `bound_*` a boolean.

use crate::lang::{
    common::{Id, ModId, Name, QId, ds::set::NameSet, source::Span},
    data::typ,
    hints::input::InputHint,
};

use crate::lang::il::ast;

use crate::runtime::{
    envs::elab::{FEnv, MEnv, REnv, TDEnv},
    functypdef::FuncTypeDef,
    typdef::TypeDef,
};

use crate::phrase;

use super::error::{self, ElabError};

/// Bindings and fresh state threaded through one elaboration operation.
#[derive(Clone, Debug)]
pub(super) struct Context {
    /// Module of the definition under elaboration, set per file.
    pub(super) modid_current: Option<ModId>,
    /// Free names of the rule or clause under elaboration.
    pub(super) frees: NameSet,
    /// Type definitions.
    pub(super) tdenv: TDEnv,
    /// Meta-variable types.
    pub(super) menv: MEnv,
    /// Relation definitions.
    pub(super) renv: REnv,
    /// Function definitions.
    pub(super) fenv: FEnv,
}

impl Context {
    // == Constructors

    /// Creates a context with the primitive meta-variables
    /// `bool`, `nat`, `int`, and `text` bound to their types.
    pub(super) fn new() -> Self {
        // Primitive types are predeclared meta-variables
        let mut menv = MEnv::new();
        for (name, typ) in [
            ("bool", typ::make::bool()),
            ("nat", typ::make::nat()),
            ("int", typ::make::int()),
            ("text", typ::make::text()),
        ] {
            let id = phrase!(node: name.into(), span: Span::default());
            menv.insert(Name::Bare(id), typ);
        }
        Self {
            modid_current: None,
            frees: NameSet::new(),
            tdenv: TDEnv::new(),
            menv,
            renv: REnv::new(),
            fenv: FEnv::new(),
        }
    }

    // == Names

    /// Qualifies a definition head with the current module: `t` in `A` is `A#t`.
    pub(super) fn qualify(&self, id: &Id) -> QId {
        let modid = self.modid_current.as_ref().expect("current module");
        QId::new(modid.clone(), id.clone())
    }

    // == Finders

    // - Type definitions

    pub(super) fn find_typdef_opt(&self, name: &Name) -> Option<&TypeDef> {
        self.tdenv.get(name)
    }

    pub(super) fn find_typdef(&self, name: &Name) -> Result<&TypeDef, ElabError> {
        self.find_typdef_opt(name)
            .ok_or_else(|| error::decl::type_undefined(name))
    }

    // - Meta-variables

    pub(super) fn find_metavar_opt(&self, name: &Name) -> Option<&ast::Typ> {
        self.menv.get(name)
    }

    // - Relations

    /// Finds a relation only when it is defined rather than extern.
    pub(super) fn find_defined_rel_opt(&self, name: &Name) -> Option<&ast::DefinedRel> {
        match self.renv.get(name)? {
            ast::RelDef::Defined(defined_rel_il) => Some(defined_rel_il),
            ast::RelDef::Extern(_) => None,
        }
    }

    pub(super) fn find_defined_rel(&self, name: &Name) -> Result<&ast::DefinedRel, ElabError> {
        match self.renv.get(name) {
            // Rules attach only to defined relations
            Some(ast::RelDef::Defined(rel_il)) => Ok(rel_il),
            // Extern declarations identify the reason rules are forbidden
            Some(ast::RelDef::Extern(rel_il)) => {
                Err(error::decl::relation_extern_rule_unsupported(name, &rel_il.qid.id.span))
            }
            // Missing user names remain located errors
            None => Err(error::decl::relation_rule_undefined(name)),
        }
    }

    /// Finds the notation type and input hint of any relation.
    pub(super) fn find_rel_signature_opt(&self, name: &Name) -> Option<(&ast::NotTyp, &InputHint)> {
        match self.renv.get(name)? {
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
        name: &Name,
    ) -> Result<(&ast::NotTyp, &InputHint), ElabError> {
        self.find_rel_signature_opt(name)
            .ok_or_else(|| error::decl::relation_undefined(name))
    }

    /// Finds the original identifier of a regular or otherwise rule group.
    fn find_rule_group_id(&self, name_rel: &Name, id_group: &Id) -> Option<&Id> {
        let rel_il = self.find_defined_rel_opt(name_rel)?;
        rel_il
            .rule_groups
            .iter()
            .map(|group| &group.node.id)
            .chain(rel_il.else_group.iter().map(|group| &group.node.id))
            .find(|id| id.node == id_group.node)
    }

    // - Functions

    /// Finds a function only when it is a table function.
    pub(super) fn find_table_func_opt(&self, name: &Name) -> Option<&ast::TableFunc> {
        match self.fenv.get(name)? {
            FuncTypeDef::Declared(ast::MetaFuncDef::Table(table_func_il)) => Some(table_func_il),
            _ => None,
        }
    }

    pub(super) fn find_table_func(&self, name: &Name) -> Result<&ast::TableFunc, ElabError> {
        match self.fenv.get_key_value(name) {
            // Table declarations admit row definitions
            Some((_, FuncTypeDef::Declared(ast::MetaFuncDef::Table(func_il)))) => Ok(func_il),
            // A different function kind is present, so relate its declaration
            Some((name_previous, _)) => {
                Err(error::decl::function_table_required(name, &name_previous.id().span))
            }
            // A missing table has no related declaration
            None => Err(error::decl::function_table_undefined(name)),
        }
    }

    /// Finds a function only when it is defined by clauses.
    pub(super) fn find_defined_func_opt(&self, name: &Name) -> Option<&ast::DefinedFunc> {
        match self.fenv.get(name)? {
            FuncTypeDef::Declared(ast::MetaFuncDef::Defined(defined_func_il)) => {
                Some(defined_func_il)
            }
            _ => None,
        }
    }

    pub(super) fn find_defined_func(&self, name: &Name) -> Result<&ast::DefinedFunc, ElabError> {
        self.find_defined_func_opt(name)
            .ok_or_else(|| error::decl::function_declaration_required(name))
    }

    /// Finds the declaration identifier and signature of any function.
    pub(super) fn find_func_signature_opt(
        &self,
        name: &Name,
    ) -> Option<(&Id, &[ast::TParam], &[ast::Param], &ast::Typ)> {
        let (name_declaration, functypdef) = self.fenv.get_key_value(name)?;
        let id_declaration = name_declaration.id();
        let (tparams, params, typ_ret) = match functypdef {
            FuncTypeDef::Parameter(tparams, params, typ_ret) => {
                (tparams.as_slice(), params.as_slice(), typ_ret)
            }
            FuncTypeDef::Declared(ast::MetaFuncDef::Extern(func_il)) => {
                (func_il.tparams.as_slice(), func_il.params.as_slice(), &func_il.typ)
            }
            FuncTypeDef::Declared(ast::MetaFuncDef::Builtin(func_il)) => {
                (func_il.tparams.as_slice(), func_il.params.as_slice(), &func_il.typ)
            }
            // Table functions take no type parameters
            FuncTypeDef::Declared(ast::MetaFuncDef::Table(func_il)) => {
                (&[][..], func_il.params.as_slice(), &func_il.typ)
            }
            FuncTypeDef::Declared(ast::MetaFuncDef::Defined(func_il)) => {
                (func_il.tparams.as_slice(), func_il.params.as_slice(), &func_il.typ)
            }
        };
        Some((id_declaration, tparams, params, typ_ret))
    }

    /// Finds a signature or reports the undefined function at its use.
    pub(super) fn find_func_signature(
        &self,
        name: &Name,
    ) -> Result<(&Id, &[ast::TParam], &[ast::Param], &ast::Typ), ElabError> {
        self.find_func_signature_opt(name)
            .ok_or_else(|| error::decl::function_undefined(name))
    }

    // == Adders

    // - Free variables

    pub(super) fn add_free(&mut self, name: Name) {
        self.frees.insert(name);
    }

    pub(super) fn add_frees(&mut self, names: &NameSet) {
        for name in names.iter().cloned() {
            self.add_free(name);
        }
    }

    pub(super) fn reset_frees(&mut self) {
        self.frees = NameSet::new();
    }

    // - Meta-variables

    pub(super) fn add_metavar(&mut self, name: Name, typ: ast::Typ) -> Result<(), ElabError> {
        // Keep the original binding for the related label
        if let Some((name_previous, _)) = self.menv.get_key_value(&name) {
            let span_previous = name_previous.id().span;
            return Err(error::decl::meta_variable_repeated(&name, &span_previous));
        }
        self.menv.insert(name, typ);
        Ok(())
    }

    // - Type definitions

    pub(super) fn add_typdef(&mut self, name: Name, typdef: TypeDef) -> Result<(), ElabError> {
        if let Some((name_previous, _)) = self.tdenv.get_key_value(&name) {
            let span_previous = name_previous.id().span;
            return Err(error::typ::type_declaration_repeated(&name, &span_previous));
        }
        self.tdenv.insert(name, typdef);
        Ok(())
    }

    /// Binds a type parameter as a type and as a meta-variable of that type.
    pub(super) fn add_tparam(&mut self, tparam: ast::TParam) -> Result<(), ElabError> {
        // Type parameters are bare names
        let name = Name::Bare(tparam.clone());
        if let Some((name_previous, _)) = self.tdenv.get_key_value(&name) {
            let span_previous = name_previous.id().span;
            return Err(error::typ::type_parameter_repeated(&tparam, &span_previous));
        }
        if let Some((name_previous, _)) = self.menv.get_key_value(&name) {
            let span_previous = name_previous.id().span;
            return Err(error::typ::type_parameter_repeated(&tparam, &span_previous));
        }
        let typ = typ::make::var(name.clone(), vec![]);
        self.add_typdef(name.clone(), TypeDef::Parameter)?;
        self.add_metavar(name, typ)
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
        name: Name,
        extern_rel_il: ast::ExternRel,
    ) -> Result<(), ElabError> {
        if let Some((name_previous, _)) = self.renv.get_key_value(&name) {
            let span_previous = name_previous.id().span;
            return Err(error::decl::relation_extern_repeated(&name, &span_previous));
        }
        self.renv
            .insert(name, ast::RelDef::Extern(Box::new(extern_rel_il)));
        Ok(())
    }

    pub(super) fn add_defined_rel(
        &mut self,
        name: Name,
        defined_rel_il: ast::DefinedRel,
    ) -> Result<(), ElabError> {
        if let Some((name_previous, _)) = self.renv.get_key_value(&name) {
            let span_previous = name_previous.id().span;
            return Err(error::decl::relation_repeated(&name, &span_previous));
        }
        self.renv
            .insert(name, ast::RelDef::Defined(Box::new(defined_rel_il)));
        Ok(())
    }

    /// Attaches an elaborated rule group to its defined relation.
    pub(super) fn add_defined_rule_group(
        &mut self,
        name_rel: &Name,
        rule_group: ast::RuleGroup,
    ) -> Result<(), ElabError> {
        // [elab_rule_group] has already admitted a defined relation
        assert!(self.find_defined_rel_opt(name_rel).is_some());
        let id_group = &rule_group.node.id;
        if let Some(id_previous) = self.find_rule_group_id(name_rel, id_group) {
            return Err(error::decl::relation_rule_group_repeated(id_group, &id_previous.span));
        }
        let ast::RelDef::Defined(defined_rel_il) =
            self.renv.get_mut(name_rel).expect("defined relation")
        else {
            unreachable!("checked defined relation")
        };
        defined_rel_il.rule_groups.push(rule_group);
        Ok(())
    }

    /// Attaches the single otherwise group to its defined relation.
    pub(super) fn add_defined_else_group(
        &mut self,
        name_rel: &Name,
        else_group: ast::ElseGroup,
    ) -> Result<(), ElabError> {
        // [elab_rule_group] has already admitted a defined relation
        assert!(self.find_defined_rel_opt(name_rel).is_some());
        let id_group = &else_group.node.id;
        if let Some(id_previous) = self.find_rule_group_id(name_rel, id_group) {
            return Err(error::decl::relation_rule_group_repeated(id_group, &id_previous.span));
        }
        let ast::RelDef::Defined(defined_rel_il) =
            self.renv.get_mut(name_rel).expect("defined relation")
        else {
            unreachable!("checked defined relation")
        };
        // A relation has at most one otherwise group
        if let Some(group_previous) = &defined_rel_il.else_group {
            return Err(error::decl::relation_otherwise_repeated(
                name_rel,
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
        name: Name,
        extern_func_il: ast::ExternFunc,
    ) -> Result<(), ElabError> {
        // Check the shared namespace before storing this declaration kind
        if let Some((name_previous, _)) = self.fenv.get_key_value(&name) {
            let span_previous = name_previous.id().span;
            return Err(error::decl::function_extern_repeated(&name, &span_previous));
        }
        self.fenv
            .insert(name, FuncTypeDef::Declared(ast::MetaFuncDef::Extern(extern_func_il)));
        Ok(())
    }

    pub(super) fn add_builtin_func(
        &mut self,
        name: Name,
        builtin_func_il: ast::BuiltinFunc,
    ) -> Result<(), ElabError> {
        // Check the shared namespace before storing this declaration kind
        if let Some((name_previous, _)) = self.fenv.get_key_value(&name) {
            let span_previous = name_previous.id().span;
            return Err(error::decl::function_builtin_repeated(&name, &span_previous));
        }
        self.fenv
            .insert(name, FuncTypeDef::Declared(ast::MetaFuncDef::Builtin(builtin_func_il)));
        Ok(())
    }

    pub(super) fn add_table_func(
        &mut self,
        name: Name,
        table_func_il: ast::TableFunc,
    ) -> Result<(), ElabError> {
        // Check the shared namespace before storing this declaration kind
        if let Some((name_previous, _)) = self.fenv.get_key_value(&name) {
            let span_previous = name_previous.id().span;
            return Err(error::decl::function_table_repeated(&name, &span_previous));
        }
        self.fenv
            .insert(name, FuncTypeDef::Declared(ast::MetaFuncDef::Table(table_func_il)));
        Ok(())
    }

    pub(super) fn add_defined_func(
        &mut self,
        name: Name,
        defined_func_il: ast::DefinedFunc,
    ) -> Result<(), ElabError> {
        // Check the shared namespace before storing this declaration kind
        if let Some((name_previous, _)) = self.fenv.get_key_value(&name) {
            let span_previous = name_previous.id().span;
            return Err(error::decl::function_repeated(&name, &span_previous));
        }
        self.fenv.insert(
            name,
            FuncTypeDef::Declared(ast::MetaFuncDef::Defined(Box::new(defined_func_il))),
        );
        Ok(())
    }

    /// Binds a function parameter of a defining clause, `def $g`, by bare name.
    pub(super) fn add_func_param(
        &mut self,
        id: Id,
        tparams: Vec<ast::TParam>,
        params: Vec<ast::Param>,
        typ_ret: ast::Typ,
    ) -> Result<(), ElabError> {
        let name = Name::Bare(id);
        // Check the shared namespace before storing this declaration kind
        if let Some((name_previous, _)) = self.fenv.get_key_value(&name) {
            let span_previous = name_previous.id().span;
            return Err(error::decl::function_repeated(&name, &span_previous));
        }
        self.fenv
            .insert(name, FuncTypeDef::Parameter(tparams, params, typ_ret));
        Ok(())
    }

    /// Stores the rows of a declared table function, which must still be empty.
    pub(super) fn add_table_func_rows(
        &mut self,
        name: &Name,
        table_rows: Vec<ast::TableRow>,
    ) -> Result<(), ElabError> {
        // [elab_table_def] has already admitted the table before elaborating rows
        let table_func_il = self
            .find_table_func_opt(name)
            .expect("elaborated table declaration");
        // The later table identifier owns the failure, the earlier row is related
        if let Some(row_previous) = table_func_il.rows.first() {
            return Err(error::decl::table_row_repeated(name, &row_previous.span));
        }
        let FuncTypeDef::Declared(ast::MetaFuncDef::Table(table_func_il)) =
            self.fenv.get_mut(name).expect("table function")
        else {
            unreachable!("checked table function")
        };
        table_func_il.rows = table_rows;
        Ok(())
    }

    /// Appends a clause to a declared function.
    pub(super) fn add_defined_func_clause(&mut self, name: &Name, clause: ast::Clause) {
        // [elab_clause] has already admitted the matching function declaration
        assert!(self.find_defined_func_opt(name).is_some());
        let FuncTypeDef::Declared(ast::MetaFuncDef::Defined(defined_func_il)) =
            self.fenv.get_mut(name).expect("defined function")
        else {
            unreachable!("checked defined function")
        };
        defined_func_il.clauses.push(clause);
    }

    /// Sets the single otherwise clause of a declared function.
    pub(super) fn add_defined_func_else_clause(
        &mut self,
        name: &Name,
        else_clause: ast::ElseClause,
    ) -> Result<(), ElabError> {
        // [elab_clause] has already admitted the matching function declaration
        assert!(self.find_defined_func_opt(name).is_some());
        let FuncTypeDef::Declared(ast::MetaFuncDef::Defined(defined_func_il)) =
            self.fenv.get_mut(name).expect("defined function")
        else {
            unreachable!("checked defined function")
        };
        // A function has at most one otherwise clause
        if let Some(clause_previous) = &defined_func_il.else_clause {
            return Err(error::decl::function_otherwise_repeated(
                name,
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
    pub(super) fn take_defined_rel(&mut self, name: &Name) -> ast::DefinedRel {
        // [elab_def] registers declarations before [populate_defs] consumes them
        let Some(ast::RelDef::Defined(defined_rel_il)) = self.renv.remove(name) else {
            unreachable!("registered declaration")
        };
        *defined_rel_il
    }

    // - Functions

    /// Removes a table function and returns it with its collected rows.
    pub(super) fn take_table_func(&mut self, name: &Name) -> ast::TableFunc {
        // [elab_def] registers declarations before [populate_defs] consumes them
        let Some(FuncTypeDef::Declared(ast::MetaFuncDef::Table(table_func_il))) =
            self.fenv.remove(name)
        else {
            unreachable!("registered declaration")
        };
        table_func_il
    }

    /// Removes a defined function and returns it with its collected clauses.
    pub(super) fn take_defined_func(&mut self, name: &Name) -> ast::DefinedFunc {
        // [elab_def] registers declarations before [populate_defs] consumes them
        let Some(FuncTypeDef::Declared(ast::MetaFuncDef::Defined(defined_func_il))) =
            self.fenv.remove(name)
        else {
            unreachable!("registered declaration")
        };
        *defined_func_il
    }

    // == Updaters

    // - Type definitions

    /// Replaces the definition of an already-declared type.
    pub(super) fn update_typdef(&mut self, name: &Name, typdef: TypeDef) {
        // [elab_typ_def] first admits an existing type binding
        let typdef_stored = self.tdenv.get_mut(name).expect("admitted type definition");
        *typdef_stored = typdef;
    }
}
