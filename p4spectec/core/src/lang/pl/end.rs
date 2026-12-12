//! End steps closing definition and rule-group bodies
//!
//! ```text
//! [Let .., If .. { .. }, End(NoResult)]  -> ([Let .., If ..], Some(NoResult))
//! [Let .., Return ..]                    -> ([Let .., Return ..], None)
//! ```

use super::ast::{Block, End, Instr, InstrKind};

/// Splits off the end step that closes a definition or rule-group body.
pub fn split_end<Tier>(block: &Block<Tier>) -> (&[Instr<Tier>], Option<&End>) {
    match block.instrs.split_last() {
        Some((instr, instrs)) if let InstrKind::End(end) = &instr.node.node => (instrs, Some(end)),
        _ => (&block.instrs, None),
    }
}
