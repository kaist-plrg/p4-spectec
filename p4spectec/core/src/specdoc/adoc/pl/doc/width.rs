//! Visible widths of prose before AsciiDoc markup
//!
//! ```text
//! Seq([Text("a "), Code(Token("bc"))])   -> 4
//! Fallthrough("t", Derived)              -> 0
//! ```

use crate::{lang::traits::print::Names, specdoc::anchor::AnchorContext};

use super::doc::{Code, FallthroughLabel, Prose};

// == Visible widths
//
//   Seq([Text("a "), Code(Token("bc"))]).width(ctx)   -> 4
//   Fallthrough("t", Explicit("else")).width(ctx)     -> 8, with the arrow
//   Fallthrough("t", Derived).width(ctx)              -> 0

impl Prose {
    /// Measures prose before adding code and link markup, with names in `module`.
    pub fn width(&self, anchor_ctx: &AnchorContext<'_>) -> usize {
        match self {
            Prose::Text(text) => text.len(),
            Prose::Code(code) | Prose::PlainCode(code) => code.width(anchor_ctx),
            Prose::Link(_, prose) => prose.width(anchor_ctx),
            // The name adds a space and two brackets
            Prose::Hint { link, prose, .. } => {
                let names = Names::Relative(anchor_ctx.module());
                let width_name = link.name(names).map_or(0, |name| name.len() + 3);
                prose.width(anchor_ctx) + width_name
            }
            Prose::Fallthrough(_, FallthroughLabel::Derived) | Prose::Empty => 0,
            Prose::Fallthrough(_, FallthroughLabel::Explicit(text)) => text.len() + 4,
            Prose::Seq(proses) => proses.iter().map(|prose| prose.width(anchor_ctx)).sum(),
        }
    }
}

impl Code {
    /// Measures code before adding monospace and link markup, with names in `module`.
    pub fn width(&self, anchor_ctx: &AnchorContext<'_>) -> usize {
        match self {
            Code::Token(text) => text.len(),
            Code::Name(name) => name.text(anchor_ctx).len(),
            Code::Link(_, code) => code.width(anchor_ctx),
            Code::Seq(codes) => codes.iter().map(|code| code.width(anchor_ctx)).sum(),
            Code::Empty => 0,
        }
    }
}
