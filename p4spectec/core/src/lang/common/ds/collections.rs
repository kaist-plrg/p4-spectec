//! Syntax-key wrappers shared by language collections
//!
//! `ByKey` gives a key the `Eq`/`Ord` of its `SyntaxCmp`,
//! so two identifiers with different spans collide in a map or set.
//! Identifier keys also borrow and hash as their bare name, for lookups by name.
//! Qualified and name keys hash by module and id.

use std::{
    borrow::Borrow,
    cmp::Ordering,
    hash::{Hash, Hasher},
};

use crate::lang::{
    common::{Id, Name, QId},
    traits::cmp::SyntaxCmp,
};

/// A collection key compared by syntax.
#[repr(transparent)]
#[derive(Clone, Debug)]
pub(crate) struct ByKey<K: ?Sized>(pub(crate) K);

impl Borrow<str> for ByKey<Id> {
    fn borrow(&self) -> &str {
        &self.0.node
    }
}

impl Hash for ByKey<Id> {
    fn hash<H: Hasher>(&self, state: &mut H) {
        // Agree with `Borrow<str>`, so lookups by name find the key
        self.0.node.hash(state)
    }
}

impl Hash for ByKey<QId> {
    fn hash<H: Hasher>(&self, state: &mut H) {
        // Agree with `SyntaxCmp`, which ignores spans
        self.0.module.node.hash(state);
        self.0.id.node.hash(state)
    }
}

impl Hash for ByKey<Name> {
    fn hash<H: Hasher>(&self, state: &mut H) {
        // Agree with `SyntaxCmp`, which ignores spans
        match &self.0 {
            Name::Qualified(qid) => {
                qid.module.node.hash(state);
                qid.id.node.hash(state)
            }
            Name::Bare(id) => id.node.hash(state),
        }
    }
}

impl<K: SyntaxCmp + ?Sized> PartialEq for ByKey<K> {
    fn eq(&self, key_other: &Self) -> bool {
        self.cmp(key_other) == Ordering::Equal
    }
}

impl<K: SyntaxCmp + ?Sized> Eq for ByKey<K> {}

impl<K: SyntaxCmp + ?Sized> PartialOrd for ByKey<K> {
    fn partial_cmp(&self, key_other: &Self) -> Option<Ordering> {
        Some(self.cmp(key_other))
    }
}

impl<K: SyntaxCmp + ?Sized> Ord for ByKey<K> {
    fn cmp(&self, key_other: &Self) -> Ordering {
        self.0.syntax_cmp(&key_other.0)
    }
}
