//! Names
//!
//! A `Name` is a reference as written: with its module, as a `QId`,
//! or bare, as an `Id`.

use std::{cmp::Ordering, fmt};

use crate::lang::traits::{
    cmp::SyntaxCmp,
    eq::SyntaxEq,
    print::{Print, Printer},
};

use super::{id::Id, qid::QId};

/// A reference to a definition or a binder, as written.
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Name {
    /// Written with its module, `A#x`.
    Qualified(QId),
    /// Written without a module, `x`.
    Bare(Id),
}

impl Name {
    /// Returns the id of a bare name, `x` but not `A#x`.
    pub fn as_bare(&self) -> Option<&Id> {
        match self {
            Name::Qualified(_) => None,
            Name::Bare(id) => Some(id),
        }
    }

    /// Returns the qid of a qualified name, `A#x` but not `x`.
    pub fn as_qualified(&self) -> Option<&QId> {
        match self {
            Name::Qualified(qid) => Some(qid),
            Name::Bare(_) => None,
        }
    }

    /// Drops the id's suffix, keeping the module: `A#x_1` becomes `A#x`.
    pub fn strip_suffix(&self) -> Self {
        match self {
            Name::Qualified(qid) => {
                Name::Qualified(QId::new(qid.module.clone(), qid.id.strip_suffix()))
            }
            Name::Bare(id) => Name::Bare(id.strip_suffix()),
        }
    }

    /// Returns the bare id, without the module.
    pub fn id(&self) -> &Id {
        match self {
            Name::Qualified(qid) => &qid.id,
            Name::Bare(id) => id,
        }
    }

    /// Returns the bare id mutably, keeping the module.
    pub fn id_mut(&mut self) -> &mut Id {
        match self {
            Name::Qualified(qid) => &mut qid.id,
            Name::Bare(id) => id,
        }
    }
}

impl Print for Name {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        match self {
            Name::Qualified(qid) => qid.print(printer),
            Name::Bare(id) => id.print(printer),
        }
    }
}

impl SyntaxEq for Name {
    fn syntax_eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Name::Qualified(qid_l), Name::Qualified(qid_r)) => qid_l.syntax_eq(qid_r),
            (Name::Bare(id_l), Name::Bare(id_r)) => id_l.syntax_eq(id_r),
            _ => false,
        }
    }
}

impl SyntaxCmp for Name {
    fn syntax_cmp(&self, other: &Self) -> Ordering {
        match (self, other) {
            (Name::Qualified(qid_l), Name::Qualified(qid_r)) => qid_l.syntax_cmp(qid_r),
            (Name::Bare(id_l), Name::Bare(id_r)) => id_l.syntax_cmp(id_r),
            // Qualified names sort before bare ones
            (Name::Qualified(_), Name::Bare(_)) => Ordering::Less,
            (Name::Bare(_), Name::Qualified(_)) => Ordering::Greater,
        }
    }
}
