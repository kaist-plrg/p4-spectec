//! Free identifiers of notation forms
//!
//! A mixop contains atoms and argument positions, but no identifiers.
//! A mixfix delegates free-identifier collection to its arguments.

use crate::lang::{common::ds::set::VarSet, traits::free::FreeIds};

use super::{Mixfix, tree::Mixop};

// - Mixops

impl FreeIds for Mixop {
    fn free_ids(&self) -> VarSet {
        VarSet::new()
    }
}

// - Mixfix forms

impl<M, T: FreeIds> FreeIds for Mixfix<M, T> {
    fn free_ids_into(&self, free: &mut VarSet) {
        self.args.as_slice().free_ids_into(free);
    }
}
