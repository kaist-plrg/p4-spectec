//! Memoized successful pure calls
//!
//! Memo keys belong to the shared execution arena.
//! Evaluation entries retain memo tables within one program.
//! Clear or reset drops the tables; reset runners before resetting arena values.
//! RunnerContext records effects independently of memoization.

use std::{
    hash::{Hash, Hasher},
    rc::Rc,
};

use foldhash::fast::RandomState;
use hashbrown::{Equivalent, HashMap};
use smallvec::SmallVec;

use crate::lang::{
    common::QId,
    data::{
        arena::Arena,
        intern::CanonId,
        value::flat::{Value, ValueKind},
    },
};

// = Call identity

/// A call identified by its qualified name and canonical argument values.
#[derive(Debug, PartialEq, Eq, Hash)]
pub(crate) struct CallKey {
    module: Rc<str>,
    id: Rc<str>,
    values: SmallVec<[CanonId<ValueKind>; 4]>,
}

impl CallKey {
    /// Builds the key; type arguments and annotations never distinguish calls.
    pub(crate) fn new(arena: &Arena, qid: &QId, values: &[Value]) -> Self {
        Self {
            module: Rc::clone(&qid.module.node),
            id: Rc::clone(&qid.id.node),
            values: values
                .iter()
                .map(|value| arena.value.canon_id(value.node))
                .collect(),
        }
    }
}

/// A borrowed call lookup that canonicalizes arguments without allocating.
struct CallQuery<'a> {
    arena: &'a Arena,
    qid: &'a QId,
    values: &'a [Value],
}

impl Hash for CallQuery<'_> {
    fn hash<H: Hasher>(&self, hasher: &mut H) {
        // Match CallKey's derived hash, including the argument slice length
        self.qid.module.node.hash(hasher);
        self.qid.id.node.hash(hasher);
        self.values.len().hash(hasher);
        for value in self.values {
            self.arena.value.canon_id(value.node).hash(hasher);
        }
    }
}

impl Equivalent<CallKey> for CallQuery<'_> {
    fn equivalent(&self, key: &CallKey) -> bool {
        self.qid.module.node == key.module
            && self.qid.id.node == key.id
            && self.values.len() == key.values.len()
            && self
                .values
                .iter()
                .zip(&key.values)
                .all(|(value, id)| self.arena.value.canon_id(value.node) == *id)
    }
}

// = Call cache

/// Memoized pure call results.
#[derive(Default)]
pub struct Cache {
    /// Function results by call.
    pub(crate) funcs: HashMap<CallKey, Value, RandomState>,
    /// Relation outputs by call.
    pub(crate) rels: HashMap<CallKey, Vec<Value>, RandomState>,
}

impl Cache {
    /// Looks up a function without allocating an owned call key.
    pub(crate) fn find_func(&self, arena: &Arena, qid: &QId, values: &[Value]) -> Option<&Value> {
        self.funcs.get(&CallQuery { arena, qid, values })
    }

    /// Looks up a relation without allocating an owned call key.
    pub(crate) fn find_rel(
        &self,
        arena: &Arena,
        qid: &QId,
        values: &[Value],
    ) -> Option<&Vec<Value>> {
        self.rels.get(&CallQuery { arena, qid, values })
    }

    // - Lifecycle

    /// Drops memoized results.
    pub(crate) fn clear(&mut self) {
        self.funcs.clear();
        self.rels.clear();
    }
}
