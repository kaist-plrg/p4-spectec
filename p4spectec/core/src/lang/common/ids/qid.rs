//! Qualified identifiers
//!
//! A `QId` names a global definition by its module and bare id:
//! `Cast` and `cast` print as `Cast#cast`.

use std::{cmp::Ordering, fmt, str::FromStr};

use crate::lang::{
    common::source::Span,
    traits::{
        cmp::SyntaxCmp,
        eq::SyntaxEq,
        print::{Print, Printer},
    },
};

use super::{id::Id, modid::ModId};

/// A global definition's name: its module and its id there.
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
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

/// Parses `Cast#cast`, the printed form, with default spans.
impl FromStr for QId {
    type Err = String;

    fn from_str(text: &str) -> Result<Self, Self::Err> {
        let (module, id) = text
            .split_once('#')
            .filter(|(module, id)| !module.is_empty() && !id.is_empty())
            .ok_or_else(|| format!("expected `Module#name`, found `{text}`"))?;
        let module = crate::phrase!(node: module.into(), span: Span::default());
        let id = crate::phrase!(node: id.into(), span: Span::default());
        Ok(Self::new(module, id))
    }
}

/// Builds `Surface#p4program` from `qualify!(Surface # p4program)`.
///
/// Rust reserves `Surface#`, so `#` stands apart.
/// A string id, `qualify!(ValOps # "sizeof_maxSizeInBits'")`, allows primes.
#[macro_export]
macro_rules! qualify {
    ($module:ident # $id:ident) => {
        $crate::qualify!($module # stringify!($id))
    };
    ($module:ident # $id:expr) => {
        $crate::lang::common::QId::new(
            $crate::phrase! {
                node: stringify!($module).into(),
                span: $crate::lang::common::source::Span::default(),
            },
            $crate::phrase! {
                node: $id.into(),
                span: $crate::lang::common::source::Span::default(),
            },
        )
    };
}

impl Print for QId {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        self.module.print(printer)?;
        printer.write("#")?;
        self.id.print(printer)
    }
}

impl SyntaxEq for QId {
    fn syntax_eq(&self, other: &Self) -> bool {
        self.module.syntax_eq(&other.module) && self.id.syntax_eq(&other.id)
    }
}

impl SyntaxCmp for QId {
    fn syntax_cmp(&self, other: &Self) -> Ordering {
        // Module first, then the id within it
        self.module
            .syntax_cmp(&other.module)
            .then_with(|| self.id.syntax_cmp(&other.id))
    }
}
