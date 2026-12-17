//! End steps closing definition and rule-group bodies
//!
//! ```text
//! [Let .., If .. { .. }, End(Unmatch)]   -> ([Let .., If ..], Some(Unmatch))
//! [Let .., Return ..]                    -> ([Let .., Return ..], None)
//! ```
//!
//! An end line reads after the definition whose body it closes:
//! a relation "yields no result", a function "does not return".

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

// == End line wording

/// Names the definition whose body an end step closes.
#[derive(Clone, Copy, Debug)]
pub enum EndOwner {
    /// A relation, or one of its rule groups.
    Rel,
    /// A function.
    Func,
}

impl EndOwner {
    /// Returns the clause that opens the end line.
    pub fn lead(self) -> &'static str {
        match self {
            EndOwner::Rel => "If the above yields no result",
            EndOwner::Func => "If the above does not return",
        }
    }

    /// Returns what follows when no step of the definition concludes.
    pub fn unmatch(self) -> &'static str {
        match self {
            EndOwner::Rel => "the relation does not hold",
            EndOwner::Func => "the function returns nothing",
        }
    }
}
