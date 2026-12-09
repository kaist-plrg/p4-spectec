//! Free names and dimension-aware variables shared across language stages
//!
//! `FreeNames` collects names, while `FreeVars` keeps type and iteration data.

use std::rc::Rc;

use crate::lang::{
    common::{ds::set::NameSet, source::NotePhrase},
    traits::eq::SyntaxEq,
};

use crate::lang::il::ast::Var;

// == Free names

/// Collects free term names from syntax.
pub trait FreeNames {
    /// Returns the free term names contained in `self`.
    fn free_names(&self) -> NameSet {
        let mut names_free = NameSet::new();
        self.free_names_into(&mut names_free);
        names_free
    }

    /// Adds the free term names contained in `self` to `names_free`.
    fn free_names_into(&self, names_free: &mut NameSet) {
        names_free.append(self.free_names());
    }
}

// - Text

impl FreeNames for String {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

impl FreeNames for str {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

// - Source annotations

impl<T: FreeNames, N, S> FreeNames for NotePhrase<T, N, S> {
    fn free_names_into(&self, names_free: &mut NameSet) {
        self.node.free_names_into(names_free);
    }
}

// - Containers

impl<T: FreeNames + ?Sized> FreeNames for Box<T> {
    fn free_names_into(&self, names_free: &mut NameSet) {
        self.as_ref().free_names_into(names_free);
    }
}

impl<T: FreeNames + ?Sized> FreeNames for Rc<T> {
    fn free_names_into(&self, names_free: &mut NameSet) {
        self.as_ref().free_names_into(names_free);
    }
}

impl<T: FreeNames> FreeNames for Option<T> {
    fn free_names_into(&self, names_free: &mut NameSet) {
        if let Some(value) = self {
            value.free_names_into(names_free);
        }
    }
}

impl<T: FreeNames> FreeNames for [T] {
    fn free_names_into(&self, names_free: &mut NameSet) {
        for item in self {
            item.free_names_into(names_free);
        }
    }
}

// == Free variables

/// Collects dimension-aware free variables from syntax.
pub trait FreeVars {
    /// Returns the free variables contained in `self`.
    fn free_vars(&self) -> Vec<Var>;

    /// Adds the free variables contained in `self` to `vars_free`.
    fn free_vars_into(&self, vars_free: &mut Vec<Var>) {
        for var in self.free_vars() {
            if !vars_free.iter().any(|var_free| var_free.syntax_eq(&var)) {
                vars_free.push(var);
            }
        }
    }
}

// - Containers

impl<T: FreeVars + ?Sized> FreeVars for Box<T> {
    fn free_vars(&self) -> Vec<Var> {
        self.as_ref().free_vars()
    }

    fn free_vars_into(&self, vars_free: &mut Vec<Var>) {
        self.as_ref().free_vars_into(vars_free);
    }
}

impl<T: FreeVars + ?Sized> FreeVars for Rc<T> {
    fn free_vars(&self) -> Vec<Var> {
        self.as_ref().free_vars()
    }

    fn free_vars_into(&self, vars_free: &mut Vec<Var>) {
        self.as_ref().free_vars_into(vars_free);
    }
}

impl<T: FreeVars> FreeVars for Option<T> {
    fn free_vars(&self) -> Vec<Var> {
        self.as_ref().map(FreeVars::free_vars).unwrap_or_default()
    }

    fn free_vars_into(&self, vars_free: &mut Vec<Var>) {
        if let Some(value) = self {
            value.free_vars_into(vars_free);
        }
    }
}

impl<T: FreeVars> FreeVars for [T] {
    fn free_vars(&self) -> Vec<Var> {
        let mut vars_free = Vec::new();
        self.free_vars_into(&mut vars_free);
        vars_free
    }

    fn free_vars_into(&self, vars_free: &mut Vec<Var>) {
        for item in self {
            item.free_vars_into(vars_free);
        }
    }
}
