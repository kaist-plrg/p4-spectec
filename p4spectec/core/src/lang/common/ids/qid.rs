//! Qualified identifiers
//!
//! A `QId` names a global definition by its module and bare id:
//! `Typing.Cast` and `cast` print as `Typing.Cast.cast`.

use std::{cmp::Ordering, fmt};

use crate::lang::{
    common::ModId,
    traits::{
        cmp::SyntaxCmp,
        eq::SyntaxEq,
        print::{Print, Printer},
    },
};

use super::id::Id;

/// A global definition's name: its module and its id there.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct QId {
    /// The module that declares the definition.
    pub module: ModId,
    /// The id as declared, with the span of the reference.
    pub id: Id,
}

impl QId {
    /// Pairs a module with an id.
    pub fn new(module: ModId, id: Id) -> Self {
        Self { module, id }
    }
}

impl Print for QId {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        self.module.print(printer)?;
        printer.write(".")?;
        self.id.print(printer)
    }
}

impl SyntaxEq for QId {
    fn syntax_eq(&self, other: &Self) -> bool {
        self.module == other.module && self.id.syntax_eq(&other.id)
    }
}

impl SyntaxCmp for QId {
    fn syntax_cmp(&self, other: &Self) -> Ordering {
        // Module first, then the id within it
        self.module
            .cmp(&other.module)
            .then_with(|| self.id.syntax_cmp(&other.id))
    }
}
