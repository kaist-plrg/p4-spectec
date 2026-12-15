//! Prose rendering hints indexed by their definition
//!
//! Variant cases, meta-functions, and relations each own a `Hints`;
//! conversion looks them up by name when it meets a reference.

use std::collections::BTreeMap;

use crate::lang::data::notation::tree::Mixop;

use crate::lang::{
    sl::ast::{Name, QId},
    traits::print::Print,
};

use crate::lang::pl::annot::Hints;

#[derive(Clone, Debug, Eq, Ord, PartialEq, PartialOrd)]
/// What a hint set belongs to.
enum HintKey {
    /// A variant case: type name and mixfix operator.
    Case(String, Mixop),
    /// A meta-function.
    Func(String),
    /// A relation.
    Rel(String),
}

#[derive(Debug, Default)]
/// Prose hints by definition.
pub struct HEnv(BTreeMap<HintKey, Hints>);

impl HEnv {
    /// Records the hints of a variant case.
    pub fn insert_case(&mut self, name_typ: &Name, mixop: &Mixop, hints: Hints) {
        let key = HintKey::Case(Print::to_string(name_typ), mixop.clone());
        self.0.insert(key, hints);
    }

    /// Records the hints of a meta-function.
    pub fn insert_func(&mut self, qid_func: &QId, hints: Hints) {
        let key = HintKey::Func(Print::to_string(qid_func));
        self.0.insert(key, hints);
    }

    /// Records the hints of a relation.
    pub fn insert_rel(&mut self, qid_rel: &QId, hints: Hints) {
        let key = HintKey::Rel(Print::to_string(qid_rel));
        self.0.insert(key, hints);
    }

    /// The located hints of a variant case, if any.
    pub fn get_case(&self, name_typ: &Name, mixop: &Mixop) -> Option<&Hints> {
        let key = HintKey::Case(Print::to_string(name_typ), mixop.clone());
        self.0.get(&key)
    }

    /// The located hints of a meta-function, if any.
    pub fn get_func(&self, qid_func: &QId) -> Option<&Hints> {
        let key = HintKey::Func(Print::to_string(qid_func));
        self.0.get(&key)
    }

    /// The located hints of a relation, if any.
    pub fn get_rel(&self, qid_rel: &QId) -> Option<&Hints> {
        let key = HintKey::Rel(Print::to_string(qid_rel));
        self.0.get(&key)
    }
}
