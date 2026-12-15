//! End steps closing definition and rule-group bodies
//!
//! ```text
//! [Let .., If .. { .. }, End(Unmatch)]   -> ([Let .., If ..], Some(Unmatch))
//! [Let .., Return ..]                    -> ([Let .., Return ..], None)
//! ```

use super::ast::{Block, End, Instr, InstrKind, Stage};

impl<Tier, P: Stage> Block<Tier, P> {
    /// Splits off the end step that closes a definition or rule-group body.
    pub fn split_end(&self) -> (&[Instr<Tier, P>], Option<&End>) {
        match self.instrs.split_last() {
            Some((instr, instrs)) if let InstrKind::End(end) = &instr.node.node => {
                (instrs, Some(end))
            }
            _ => (&self.instrs, None),
        }
    }

    /// Reports whether the block ends with an end step.
    pub fn has_end(&self) -> bool {
        self.split_end().1.is_some()
    }
}
