//! Visible widths of prose before AsciiDoc markup
//!
//! ```text
//! Seq([Text("a "), Code(Token("bc"))])   -> 4
//! Fallthrough("t", Derived)              -> 0
//! ```

use super::doc::{Code, FallthroughLabel, Prose};

// == Visible widths
//
//   Seq([Text("a "), Code(Token("bc"))]).width()   -> 4
//   Code(Role(Metavar, "bc")).width()              -> 2, without the role markup
//   Fallthrough("t", Explicit("else")).width()     -> 8, counting the arrow label
//   Fallthrough("t", Derived).width()              -> 0
//   HintName(link, "$A#f").width()                 -> 5, counting a space

impl Prose {
    /// Measures prose before adding code and link markup.
    pub fn width(&self) -> usize {
        match self {
            Prose::Text(text) => text.len(),
            Prose::Code(code) | Prose::PlainCode(code) => code.width(),
            Prose::Link(_, prose) => prose.width(),
            Prose::Fallthrough(_, FallthroughLabel::Derived) | Prose::Empty => 0,
            Prose::Fallthrough(_, FallthroughLabel::Explicit(text)) => text.len() + 4,
            Prose::HintName(_, name) => name.len() + 1,
            Prose::Seq(proses) => proses.iter().map(Prose::width).sum(),
        }
    }
}

impl Code {
    /// Measures code before adding monospace and link markup.
    pub fn width(&self) -> usize {
        match self {
            Code::Token(text) | Code::Role(_, text) => text.len(),
            Code::Link(_, code) => code.width(),
            Code::Seq(codes) => codes.iter().map(Code::width).sum(),
            Code::Empty => 0,
        }
    }
}
