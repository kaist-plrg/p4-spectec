//! Sets that compare syntax keys without source or analysis metadata
//!
//! `PhraseSet` is a persistent ordered set over `ByKey`;
//! inserting an equivalent key keeps the first one stored.
//! `IdSet` is the set of identifiers the `FreeIds` traversals collect.

use std::{
    collections::{BTreeMap, btree_map::Entry},
    rc::Rc,
};

use imbl::{GenericOrdSet, shared_ptr::RcK};

use crate::lang::{
    common::{Id, ModId, QRef},
    traits::cmp::SyntaxCmp,
};

use super::collections::ByKey;

/// The persistent set, shared through `Rc`.
type PersistentOrdSet<K> = GenericOrdSet<K, RcK>;

/// An ordered set that compares keys through `SyntaxCmp`
#[repr(transparent)]
#[derive(Clone, Debug)]
pub struct PhraseSet<K: SyntaxCmp> {
    /// Keys ordered by syntax.
    entries: PersistentOrdSet<ByKey<K>>,
}

impl<K: SyntaxCmp> PhraseSet<K> {
    /// Constructs an empty set.
    pub fn new() -> Self {
        Self { entries: PersistentOrdSet::new() }
    }

    /// Returns whether the set contains no keys.
    pub fn is_empty(&self) -> bool {
        self.entries.is_empty()
    }

    /// Returns the number of keys.
    pub fn len(&self) -> usize {
        self.entries.len()
    }

    /// Inserts a key; an equivalent stored key is kept instead.
    pub fn insert(&mut self, key: K) -> bool
    where
        K: Clone,
    {
        let key = ByKey(key);
        // The stored key wins over an equivalent newcomer
        if self.entries.contains(&key) { false } else { self.entries.insert(key).is_none() }
    }

    /// Moves every key from `set_other` into this set.
    ///
    /// The keys of the smaller set move into the larger one,
    /// so no key is cloned unless a tree is shared elsewhere;
    /// an equivalent key already stored here is kept either way.
    pub fn append(&mut self, set_other: Self)
    where
        K: Clone,
    {
        // Move in the other keys missing here
        if self.entries.len() >= set_other.entries.len() {
            for key in set_other.entries {
                if !self.entries.contains(&key) {
                    self.entries.insert(key);
                }
            }
            return;
        }
        // Move our keys into the larger set, replacing its equivalents
        let mut entries = set_other.entries;
        for key in std::mem::take(&mut self.entries) {
            entries.insert(key);
        }
        self.entries = entries;
    }

    /// Returns the union with `set_other`
    pub fn union(mut self, set_other: Self) -> Self
    where
        K: Clone,
    {
        self.append(set_other);
        self
    }

    /// Returns the intersection with `set_other`
    pub fn intersection(&self, set_other: &Self) -> Self
    where
        K: Clone,
    {
        let entries = set_other.entries.clone().intersection(self.entries.clone());
        Self { entries }
    }

    /// Returns the difference from `set_other`
    pub fn difference(&self, set_other: &Self) -> Self
    where
        K: Clone,
    {
        let entries = self
            .entries
            .clone()
            .relative_complement(set_other.entries.clone());
        Self { entries }
    }

    /// Iterates over stored keys in collection order.
    pub fn iter(&self) -> impl Iterator<Item = &K> {
        self.entries.iter().map(|key| &key.0)
    }
}

impl PhraseSet<Id> {
    /// Returns whether an equivalent key is present.
    pub fn contains(&self, key: &Id) -> bool {
        self.entries.contains(key.node.as_ref())
    }

    /// Removes and returns the stored key equivalent to `key`
    pub fn take(&mut self, key: &Id) -> Option<Id> {
        self.entries.remove(key.node.as_ref()).map(|key| key.0)
    }
}

impl PhraseSet<QRef> {
    /// Returns whether an equivalent key is present.
    pub fn contains(&self, key: &QRef) -> bool {
        self.entries.contains(&ByKey(key.clone()))
    }

    /// Removes and returns the stored key equivalent to `key`
    pub fn take(&mut self, key: &QRef) -> Option<QRef> {
        self.entries.remove(&ByKey(key.clone())).map(|key| key.0)
    }

    /// Returns the bases that variables of different modules share.
    ///
    /// `A#x_1`, `B#x`, `y` -> `x`; a local counts as a module of its own,
    /// and an anonymous `_` never collides.
    pub fn bases_colliding(&self) -> IdSet {
        let mut owners: BTreeMap<Rc<str>, Option<ModId>> = BTreeMap::new();
        let mut bases = IdSet::new();
        for var in self.iter() {
            let base = var.id().strip_suffix();
            if var.id().node.starts_with('_') {
                continue;
            }
            let owner = match var {
                QRef::Global(qid) => Some(qid.module),
                QRef::Local(_) => None,
            };
            match owners.entry(Rc::clone(&base.node)) {
                Entry::Vacant(entry) => {
                    entry.insert(owner);
                }
                Entry::Occupied(entry) if *entry.get() != owner => {
                    bases.insert(base);
                }
                Entry::Occupied(_) => {}
            }
        }
        bases
    }
}

impl<K: SyntaxCmp> Default for PhraseSet<K> {
    fn default() -> Self {
        Self::new()
    }
}

impl<K: SyntaxCmp> PartialEq for PhraseSet<K> {
    fn eq(&self, set_other: &Self) -> bool {
        self.entries == set_other.entries
    }
}

impl<K: SyntaxCmp> Eq for PhraseSet<K> {}

impl<K: SyntaxCmp + Clone> Extend<K> for PhraseSet<K> {
    fn extend<T: IntoIterator<Item = K>>(&mut self, keys: T) {
        for key in keys {
            self.insert(key);
        }
    }
}

impl<K: SyntaxCmp + Clone> FromIterator<K> for PhraseSet<K> {
    fn from_iter<T: IntoIterator<Item = K>>(keys: T) -> Self {
        let mut set = Self::new();
        set.extend(keys);
        set
    }
}

impl<K: SyntaxCmp + Clone, const N: usize> From<[K; N]> for PhraseSet<K> {
    fn from(keys: [K; N]) -> Self {
        keys.into_iter().collect()
    }
}

/// Set of source-annotated identifiers.
pub type IdSet = PhraseSet<Id>;

/// Set of source-annotated type identifiers.
pub type TIdSet = IdSet;

/// Set of variables.
pub type VarSet = PhraseSet<crate::lang::common::VarRef>;
