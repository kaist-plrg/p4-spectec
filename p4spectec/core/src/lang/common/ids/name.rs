//! Names
//!
//! A `Name` refers either to a global definition by its `QId`
//! or to a local binder, such as a parameter or type parameter, by its `Id`.

use std::{cmp::Ordering, fmt};

use crate::lang::traits::{
    cmp::SyntaxCmp,
    eq::SyntaxEq,
    print::{Print, Printer},
};

use super::{id::Id, qid::QId};

/// A name of a global definition or a local binder.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Name {
    /// A definition in some module.
    Global(QId),
    /// A parameter or type parameter in scope.
    Local(Id),
}

impl Name {
    /// Returns the bare id, without the module.
    pub fn id(&self) -> &Id {
        match self {
            Name::Global(qid) => &qid.id,
            Name::Local(id) => id,
        }
    }
}

impl Print for Name {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        match self {
            Name::Global(qid) => qid.print(printer),
            Name::Local(id) => id.print(printer),
        }
    }
}

impl SyntaxEq for Name {
    fn syntax_eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Name::Global(qid_l), Name::Global(qid_r)) => qid_l.syntax_eq(qid_r),
            (Name::Local(id_l), Name::Local(id_r)) => id_l.syntax_eq(id_r),
            _ => false,
        }
    }
}

impl SyntaxCmp for Name {
    fn syntax_cmp(&self, other: &Self) -> Ordering {
        match (self, other) {
            (Name::Global(qid_l), Name::Global(qid_r)) => qid_l.syntax_cmp(qid_r),
            (Name::Local(id_l), Name::Local(id_r)) => id_l.syntax_cmp(id_r),
            // Globals sort before locals
            (Name::Global(_), Name::Local(_)) => Ordering::Less,
            (Name::Local(_), Name::Global(_)) => Ordering::Greater,
        }
    }
}
