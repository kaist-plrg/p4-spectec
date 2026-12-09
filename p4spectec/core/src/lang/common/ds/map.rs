//! Maps that compare syntax keys without source or analysis metadata
//!
//! `PhraseMap` is a persistent ordered map over `ByKey`;
//! cloning shares structure, so environments can be forked cheaply.
//! `IdMap` keys by identifier and looks up by bare name.
//! `FrozenPhraseMap` is a hash map written until frozen and read after.
//! `MicroPhraseMap` is a shared slice for one or two bindings.

use std::{mem, rc::Rc};

use foldhash::fast::RandomState;
use hashbrown::HashMap;
use imbl::{GenericOrdMap, ordmap::Entry, shared_ptr::RcK};
use thiserror::Error;

use crate::lang::{
    common::{Id, Name, QId},
    traits::{cmp::SyntaxCmp, eq::SyntaxEq},
};

use super::{collections::ByKey, set::PhraseSet};

/// The persistent map, shared through `Rc`.
type PersistentOrdMap<K, V> = GenericOrdMap<K, V, RcK>;

/// A mismatch between the lengths of key and value lists.
#[derive(Clone, Copy, Debug, Error, PartialEq, Eq)]
#[error("arity mismatch: expected {expected}, got {actual}")]
pub struct ArityMismatch {
    /// Number of keys.
    pub expected: usize,
    /// Number of values.
    pub actual: usize,
}

impl ArityMismatch {
    /// Records the two lengths.
    pub const fn new(expected: usize, actual: usize) -> Self {
        Self { expected, actual }
    }
}

/// An ordered map that compares keys through `SyntaxCmp`
#[repr(transparent)]
#[derive(Clone, Debug)]
pub struct PhraseMap<K: SyntaxCmp, V> {
    /// Bindings ordered by key syntax.
    entries: PersistentOrdMap<ByKey<K>, V>,
}

impl<K: SyntaxCmp, V> PhraseMap<K, V> {
    /// Constructs an empty map.
    pub fn new() -> Self {
        Self { entries: PersistentOrdMap::new() }
    }

    /// Constructs a map from equally sized key and value lists.
    pub fn from_lists(keys: &[K], values: &[V]) -> Result<Self, ArityMismatch>
    where
        K: Clone,
        V: Clone,
    {
        // Unequal lists have no pairing
        if keys.len() != values.len() {
            let error = ArityMismatch::new(keys.len(), values.len());
            return Err(error);
        }

        let map = keys.iter().cloned().zip(values.iter().cloned()).collect();
        Ok(map)
    }

    /// Returns whether the map contains no bindings.
    pub fn is_empty(&self) -> bool {
        self.entries.is_empty()
    }

    /// Inserts a binding and returns the previous value.
    pub fn insert(&mut self, key: K, value: V) -> Option<V>
    where
        K: Clone,
        V: Clone,
    {
        self.entries.insert(ByKey(key), value)
    }

    /// Returns the entry for a key, for in-place update.
    pub(crate) fn entry(&mut self, key: K) -> Entry<'_, ByKey<K>, V, RcK>
    where
        K: Clone,
        V: Clone,
    {
        self.entries.entry(ByKey(key))
    }

    /// Iterates over bindings in collection order.
    pub fn iter(&self) -> impl Iterator<Item = (&K, &V)> {
        self.entries.iter().map(|(key, value)| (&key.0, value))
    }

    /// Iterates over keys in collection order.
    pub fn keys(&self) -> impl Iterator<Item = &K> {
        self.entries.keys().map(|key| &key.0)
    }

    /// Returns the set of stored keys.
    pub fn domain(&self) -> PhraseSet<K>
    where
        K: Clone,
    {
        self.keys().cloned().collect()
    }
}

impl<V> PhraseMap<Id, V> {
    /// Returns the value for an equivalent key.
    pub fn get(&self, key: &Id) -> Option<&V> {
        self.entries.get(key.node.as_ref())
    }

    /// Returns the stored identifier and value without replacing its source span.
    pub fn get_key_value(&self, key: &Id) -> Option<(&Id, &V)> {
        self.entries
            .get_key_value(key.node.as_ref())
            .map(|(key, value)| (&key.0, value))
    }

    /// Returns the mutable value for an equivalent key.
    pub fn get_mut(&mut self, key: &Id) -> Option<&mut V>
    where
        V: Clone,
    {
        self.entries.get_mut(key.node.as_ref())
    }

    /// Returns whether an equivalent key is present.
    pub fn contains_key(&self, key: &Id) -> bool {
        self.entries.contains_key(key.node.as_ref())
    }

    /// Removes and returns the value for an equivalent key.
    pub fn remove(&mut self, key: &Id) -> Option<V>
    where
        V: Clone,
    {
        self.entries.remove(key.node.as_ref())
    }

    /// Removes and returns the stored key and value for an equivalent key.
    pub fn remove_entry(&mut self, key: &Id) -> Option<(Id, V)>
    where
        V: Clone,
    {
        self.entries
            .remove_with_key(key.node.as_ref())
            .map(|(key, value)| (key.0, value))
    }
}

impl<V> PhraseMap<Name, V> {
    /// Returns the value for an equivalent key.
    pub fn get(&self, key: &Name) -> Option<&V> {
        self.entries.get(&ByKey(key.clone()))
    }

    /// Returns the stored name and value without replacing its source span.
    pub fn get_key_value(&self, key: &Name) -> Option<(&Name, &V)> {
        self.entries
            .get_key_value(&ByKey(key.clone()))
            .map(|(key, value)| (&key.0, value))
    }

    /// Returns the mutable value for an equivalent key.
    pub fn get_mut(&mut self, key: &Name) -> Option<&mut V>
    where
        V: Clone,
    {
        self.entries.get_mut(&ByKey(key.clone()))
    }

    /// Returns whether an equivalent key is present.
    pub fn contains_key(&self, key: &Name) -> bool {
        self.entries.contains_key(&ByKey(key.clone()))
    }

    /// Removes and returns the value for an equivalent key.
    pub fn remove(&mut self, key: &Name) -> Option<V>
    where
        V: Clone,
    {
        self.entries.remove(&ByKey(key.clone()))
    }
}

impl<K: SyntaxCmp, V> Default for PhraseMap<K, V> {
    fn default() -> Self {
        Self::new()
    }
}

impl<K: SyntaxCmp + Clone, V: Clone> Extend<(K, V)> for PhraseMap<K, V> {
    fn extend<T: IntoIterator<Item = (K, V)>>(&mut self, bindings: T) {
        for (key, value) in bindings {
            self.insert(key, value);
        }
    }
}

impl<K: SyntaxCmp + Clone, V: Clone> FromIterator<(K, V)> for PhraseMap<K, V> {
    fn from_iter<T: IntoIterator<Item = (K, V)>>(bindings: T) -> Self {
        let mut map = Self::new();
        map.extend(bindings);
        map
    }
}

/// Map keyed by source-annotated identifiers.
pub type IdMap<V> = PhraseMap<Id, V>;

/// Map keyed by names, qualified or bare.
pub type NameMap<V> = PhraseMap<Name, V>;

/// A hash map that compares keys through `SyntaxCmp`, written until frozen and read after.
#[derive(Clone, Debug)]
pub struct FrozenPhraseMap<K: SyntaxCmp, V> {
    /// Bindings hashed by key syntax.
    entries: HashMap<ByKey<K>, V, RandomState>,
    /// Whether insertion has ended.
    frozen: bool,
}

impl<K: SyntaxCmp, V> FrozenPhraseMap<K, V> {
    /// Constructs an empty map open to insertion.
    pub fn new() -> Self {
        Self { entries: HashMap::default(), frozen: false }
    }

    /// Ends insertion.
    pub fn freeze(&mut self) {
        self.frozen = true;
    }
}

impl<V> FrozenPhraseMap<Id, V> {
    /// Returns the value for an equivalent key, panicking until frozen.
    pub fn get(&self, key: &Id) -> Option<&V> {
        assert!(self.frozen, "unfrozen map cannot look up {}", key.node);
        self.entries.get(key.node.as_ref())
    }

    /// Returns whether an equivalent key is present, panicking until frozen.
    pub fn contains_key(&self, key: &Id) -> bool {
        assert!(self.frozen, "unfrozen map cannot look up {}", key.node);
        self.entries.contains_key(key.node.as_ref())
    }

    /// Inserts a binding and returns the previous value, panicking once frozen.
    pub fn insert(&mut self, key: Id, value: V) -> Option<V> {
        assert!(!self.frozen, "frozen map cannot bind {}", key.node);
        self.entries.insert(ByKey(key), value)
    }
}

impl<V> FrozenPhraseMap<Name, V> {
    /// Returns the value for an equivalent key, panicking until frozen.
    pub fn get(&self, key: &Name) -> Option<&V> {
        assert!(self.frozen, "unfrozen map cannot look up {key:?}");
        self.entries.get(&ByKey(key.clone()))
    }

    /// Returns whether an equivalent key is present, panicking until frozen.
    pub fn contains_key(&self, key: &Name) -> bool {
        assert!(self.frozen, "unfrozen map cannot look up {key:?}");
        self.entries.contains_key(&ByKey(key.clone()))
    }

    /// Inserts a binding and returns the previous value, panicking once frozen.
    pub fn insert(&mut self, key: Name, value: V) -> Option<V> {
        assert!(!self.frozen, "frozen map cannot bind {key:?}");
        self.entries.insert(ByKey(key), value)
    }
}

impl<V> FrozenPhraseMap<QId, V> {
    /// Returns the value for an equivalent key, panicking until frozen.
    pub fn get(&self, key: &QId) -> Option<&V> {
        assert!(self.frozen, "unfrozen map cannot look up {key:?}");
        self.entries.get(&ByKey(key.clone()))
    }

    /// Returns whether an equivalent key is present, panicking until frozen.
    pub fn contains_key(&self, key: &QId) -> bool {
        assert!(self.frozen, "unfrozen map cannot look up {key:?}");
        self.entries.contains_key(&ByKey(key.clone()))
    }

    /// Inserts a binding and returns the previous value, panicking once frozen.
    pub fn insert(&mut self, key: QId, value: V) -> Option<V> {
        assert!(!self.frozen, "frozen map cannot bind {key:?}");
        self.entries.insert(ByKey(key), value)
    }
}

impl<K: SyntaxCmp, V> Default for FrozenPhraseMap<K, V> {
    fn default() -> Self {
        Self::new()
    }
}

/// Hash map keyed by source-annotated identifiers.
pub type FrozenIdMap<V> = FrozenPhraseMap<Id, V>;

/// Hash map keyed by names, qualified or bare.
pub type FrozenNameMap<V> = FrozenPhraseMap<Name, V>;

/// Hash map keyed by qualified names.
pub type FrozenQIdMap<V> = FrozenPhraseMap<QId, V>;

/// A map of a few bindings that compares keys through `SyntaxEq`, shared when cloned.
///
/// Lookup scans the bindings and insertion copies them, so it suits one or two bindings.
#[derive(Clone, Debug)]
pub struct MicroPhraseMap<K: SyntaxEq, V> {
    /// Bindings in insertion order, absent until the first insertion.
    entries: Option<Rc<[(K, V)]>>,
}

impl<K: SyntaxEq, V> MicroPhraseMap<K, V> {
    /// Constructs an empty map.
    pub fn new() -> Self {
        Self { entries: None }
    }

    /// Returns the value for an equivalent key.
    pub fn get(&self, key: &K) -> Option<&V> {
        self.entries
            .as_ref()?
            .iter()
            .find_map(|(key_entry, value)| key_entry.syntax_eq(key).then_some(value))
    }

    /// Returns whether an equivalent key is present.
    pub fn contains_key(&self, key: &K) -> bool {
        self.get(key).is_some()
    }

    /// Inserts a binding and returns the previous value.
    pub fn insert(&mut self, key: K, value: V) -> Option<V>
    where
        K: Clone,
        V: Clone,
    {
        let mut entries = self.entries.as_deref().unwrap_or_default().to_vec();
        let value_prev = match entries
            .iter_mut()
            .find(|(key_entry, _)| key_entry.syntax_eq(&key))
        {
            Some((_, value_entry)) => Some(mem::replace(value_entry, value)),
            None => {
                entries.push((key, value));
                None
            }
        };
        self.entries = Some(entries.into());
        value_prev
    }
}

impl<K: SyntaxEq, V> Default for MicroPhraseMap<K, V> {
    fn default() -> Self {
        Self::new()
    }
}

/// Map of a few bindings keyed by source-annotated identifiers.
pub type MicroIdMap<V> = MicroPhraseMap<Id, V>;
