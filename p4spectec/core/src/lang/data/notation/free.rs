//! Free names of notation forms
//!
//! A mixop contains atoms and argument positions, but no identifiers.
//! A mixfix delegates free-identifier collection to its arguments.

use crate::lang::{common::ds::set::NameSet, traits::free::FreeNames};

use super::{Mixfix, tree::Mixop};

// - Mixops

impl FreeNames for Mixop {
    fn free_names(&self) -> NameSet {
        NameSet::new()
    }
}

// - Mixfix forms

impl<M, T: FreeNames> FreeNames for Mixfix<M, T> {
    fn free_names_into(&self, free: &mut NameSet) {
        self.args.as_slice().free_names_into(free);
    }
}
