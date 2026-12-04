//! Module paths
//!
//! A module path names a module by its dot-separated segments,
//! each an uppercase identifier: `Typing.Cast` is `[Typing, Cast]`.
//! The path keeps every segment's span, so diagnostics point at what was written.

use crate::lang::{
    common::source::Span,
    traits::{
        eq::SyntaxEq,
        print::{Print, Printer},
    },
};

use super::{id::Id, qid::ModId};

/// A module path, `A.B`, as written.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ModPath {
    /// The segments in order, each beginning with an uppercase letter.
    pub segments: Vec<Id>,
}

impl ModPath {
    /// Builds the path of `module`, each segment spanning `span`.
    ///
    /// Resolution writes `$Stdlib.find_map` for a bare `$find_map` this way.
    pub fn from_module(module: ModId, span: Span) -> Self {
        let segments = module
            .name()
            .split('.')
            .map(|segment| crate::phrase!(node: segment.into(), span: span))
            .collect();
        Self { segments }
    }

    /// Covers the segments, from the first to the last.
    pub fn span(&self) -> Span {
        Span::over_iter(self.segments.iter().map(|segment| segment.span))
    }
}

impl Print for ModPath {
    fn print(&self, printer: &mut Printer<'_>) -> std::fmt::Result {
        printer.separated(&self.segments, ".")
    }
}

impl SyntaxEq for ModPath {
    fn syntax_eq(&self, other: &Self) -> bool {
        self.segments.syntax_eq(&other.segments)
    }
}
