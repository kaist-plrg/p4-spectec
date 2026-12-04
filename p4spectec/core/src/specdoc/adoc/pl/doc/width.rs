//! Visible widths of prose before AsciiDoc markup
//!
//! ```text
//! Seq([Text("a "), Code(Token("bc"))])   -> 4
//! Fallthrough("t", Derived)              -> 0
//! ```

use crate::lang::common::ModId;

use super::doc::{Code, FallthroughLabel, Prose};

// == Visible widths
//
//   Seq([Text("a "), Code(Token("bc"))]).width(module)   -> 4
//   Fallthrough("t", Explicit("else")).width(module)     -> 8, counting the arrow label
//   Fallthrough("t", Derived).width(module)              -> 0

impl Prose {
    /// Measures prose before adding code and link markup, with names in `module`.
    pub fn width(&self, module: ModId) -> usize {
        match self {
            Prose::Text(text) => text.len(),
            Prose::Code(code) | Prose::PlainCode(code) => code.width(module),
            Prose::Link(_, prose) => prose.width(module),
            Prose::Fallthrough(_, FallthroughLabel::Derived) | Prose::Empty => 0,
            Prose::Fallthrough(_, FallthroughLabel::Explicit(text)) => text.len() + 4,
            Prose::Seq(proses) => proses.iter().map(|prose| prose.width(module)).sum(),
        }
    }
}

impl Code {
    /// Measures code before adding monospace and link markup, with names in `module`.
    pub fn width(&self, module: ModId) -> usize {
        match self {
            Code::Token(text) => text.len(),
            Code::Name(name) => name.text(module).len(),
            Code::Link(_, code) => code.width(module),
            Code::Seq(codes) => codes.iter().map(|code| code.width(module)).sum(),
            Code::Empty => 0,
        }
    }
}
