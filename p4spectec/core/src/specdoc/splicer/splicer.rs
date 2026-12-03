//! Typed splice stores and the common marker rendering procedure
//!
//! `func::Prose` implements `Kind`: it selects and renders function definitions.
//! `Splicer<func::Prose>` owns that kind's store, usage flags, and parsed requests.
//! The driver keeps it beside other kinds as `Box<dyn Splice>`.
//! For `${func-prose: M.f M.f}`, one request retains both keys;
//! rendering selects the same definition twice with distinct original positions.

use std::collections::BTreeMap;

use crate::lang::{
    common::{Id, ModPath, source::Phrase},
    traits::print::Print,
};

use crate::lang::el::ast as el;

use crate::lang::pl::ast as pl;

use crate::diagnostic::Report;

use super::super::anchor::AnchorContext;

use super::{
    anchor::{Decls, Targets},
    error::{self, Error},
    parser,
    source::Source,
};

// == Splice key and values

/// Parses and labels the keys accepted by a marker.
pub(super) trait Key: Ord {
    fn to_string(&self) -> String;

    fn to_anchor(&self, _anchor_ctx: &AnchorContext<'_>) -> String {
        self.to_string()
    }

    fn parse(source: &mut Source<'_>) -> Result<Vec<Phrase<Self>>, Error>
    where
        Self: Sized;
}

/// A declaration named by its module and identifier, `Typing.Cast.Cast_impl`.
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub(super) struct QName {
    pub(super) module: String,
    pub(super) id: String,
}

impl QName {
    pub(super) fn new(path: &ModPath, id: &Id) -> Self {
        Self { module: path.to_string(), id: id.node.to_string() }
    }
}

impl Key for QName {
    fn to_string(&self) -> String {
        format!("{}.{}", self.module, self.id)
    }

    // Anchors keep the bare identifier
    fn to_anchor(&self, _anchor_ctx: &AnchorContext<'_>) -> String {
        self.id.clone()
    }

    fn parse(source: &mut Source<'_>) -> Result<Vec<Phrase<Self>>, Error> {
        parser::parse_qnames(source)
    }
}

/// The module of each function and relation, from the file declaring it.
///
/// PL keeps no files, so PL definitions take their module from here.
pub(super) struct Modules {
    funcs: BTreeMap<String, String>,
    rels: BTreeMap<String, String>,
}

impl Modules {
    /// Collects the declaring module of every function and relation.
    pub(super) fn collect(spec_el: &el::Spec) -> Self {
        let mut modules = Self { funcs: BTreeMap::new(), rels: BTreeMap::new() };
        for file_el in spec_el {
            let module = file_el.path.to_string();
            for def_el in &file_el.defs {
                // Only declarations name a module; bodies follow them
                let (names, id) = match &def_el.node {
                    el::DefKind::ExternRel(def) => (&mut modules.rels, &def.id),
                    el::DefKind::Rel(def) => (&mut modules.rels, &def.id),
                    el::DefKind::ExternDec(def) => (&mut modules.funcs, &def.id),
                    el::DefKind::BuiltinDec(def) => (&mut modules.funcs, &def.id),
                    el::DefKind::TableDec(def) => (&mut modules.funcs, &def.id),
                    el::DefKind::FuncDec(def) => (&mut modules.funcs, &def.id),
                    _ => continue,
                };
                names.insert(id.node.to_string(), module.clone());
            }
        }
        modules
    }

    /// Qualifies a function declared in EL.
    pub(super) fn func(&self, id: &Id) -> QName {
        QName { module: self.funcs[id.node.as_ref()].clone(), id: id.node.to_string() }
    }

    /// Qualifies a relation declared in EL.
    pub(super) fn rel(&self, id: &Id) -> QName {
        QName { module: self.rels[id.node.as_ref()].clone(), id: id.node.to_string() }
    }
}

/// Supplies kind-specific operations while `Splicer` owns the mutable state.
pub(super) trait Kind<'spec> {
    type Key: Key;
    type Value;
    const NAME: &'static str;
    const PREFIX: &'static str;
    const SUFFIX: &'static str;

    fn init(
        spec_el: &'spec el::Spec,
        spec_pl: &'spec pl::Spec,
        modules: &Modules,
    ) -> BTreeMap<Self::Key, Self::Value>;

    fn render(
        anchor_ctx: &mut AnchorContext<'_>,
        warnings: &mut Vec<Report>,
        values: &[&Self::Value],
    ) -> Result<String, Error>;

    fn anchor(_anchor_ctx: &AnchorContext<'_>, _name: &str) -> Option<String> {
        None
    }

    fn collect_link_targets(
        _targets: &mut Targets,
        _warnings: &mut Vec<Report>,
        _decls: &Decls,
        _keys: &[Phrase<Self::Key>],
    ) {
    }
}

// == Splice lookups

struct Entry<Value> {
    used: bool,
    data: Value,
}
struct Store<Key, Value> {
    entries: BTreeMap<Key, Entry<Value>>,
}

impl<Key: Ord, Value> Store<Key, Value> {
    fn init(values: BTreeMap<Key, Value>) -> Self {
        let entries = values
            .into_iter()
            .map(|(key, data)| (key, Entry { used: false, data }))
            .collect();
        Self { entries }
    }

    fn cardinal(&self) -> usize {
        self.entries.len()
    }

    fn unused(&self) -> Vec<&Key> {
        self.entries
            .iter()
            .filter_map(|(key, entry)| (!entry.used).then_some(key))
            .collect()
    }
}

// == Splicer

/// Lets the driver invoke different kinds through one `dyn Splice` interface.
///
/// `parse` returns an index into this splicer's requests; the driver retains it
/// in a marker and supplies it to target collection and rendering.
pub(super) trait Splice {
    fn name(&self) -> &'static str;

    fn parse(&mut self, source: &mut Source<'_>) -> Result<usize, Error>;

    fn render(
        &mut self,
        anchor_ctx: &mut AnchorContext<'_>,
        warnings: &mut Vec<Report>,
        idx_request: usize,
    ) -> Result<String, Error>;

    fn collect_link_targets(
        &self,
        targets: &mut Targets,
        warnings: &mut Vec<Report>,
        decls: &Decls,
        idx_request: usize,
    );

    fn warn_unused(&self, warnings: &mut Vec<Report>);
}

/// Retains the parsed keys for one marker occurrence.
///
/// `${func-prose: M.f M.g}` stores both located keys here; the skeleton holds only
/// the request index, so target collection and rendering reuse the same parse.
struct Request<Key> {
    keys: Vec<Phrase<Key>>,
}

/// Owns a kind-specific store and its usage flags.
pub(super) struct Splicer<'spec, SpliceKind: Kind<'spec>> {
    store: Store<SpliceKind::Key, SpliceKind::Value>,
    requests: Vec<Request<SpliceKind::Key>>,
}

impl<'spec, SpliceKind: Kind<'spec>> Splicer<'spec, SpliceKind> {
    /// Builds a store from the EL and PL specifications.
    pub(super) fn new(
        spec_el: &'spec el::Spec,
        spec_pl: &'spec pl::Spec,
        modules: &Modules,
    ) -> Self {
        let store = Store::init(SpliceKind::init(spec_el, spec_pl, modules));
        Self { store, requests: Vec::new() }
    }
}

impl<'spec, SpliceKind: Kind<'spec>> Splice for Splicer<'spec, SpliceKind> {
    fn name(&self) -> &'static str {
        SpliceKind::NAME
    }

    fn parse(&mut self, source: &mut Source<'_>) -> Result<usize, Error> {
        let keys = SpliceKind::Key::parse(source)?;
        let idx_request = self.requests.len();
        self.requests.push(Request { keys });
        Ok(idx_request)
    }

    fn render(
        &mut self,
        anchor_ctx: &mut AnchorContext<'_>,
        warnings: &mut Vec<Report>,
        idx_request: usize,
    ) -> Result<String, Error> {
        let keys = &self.requests[idx_request].keys;
        // Finish mutable usage updates before selections borrow definition data
        for key in keys {
            if let Some(entry) = self.store.entries.get_mut(&key.node) {
                entry.used = true;
            } else {
                warnings.push(error::key_not_found(
                    &key.span,
                    SpliceKind::NAME,
                    &key.node.to_string(),
                ));
            }
        }
        let mut headers = String::new();
        let mut values = Vec::with_capacity(keys.len());
        // Preserve repetitions while declaring each destination once
        for key in keys {
            let Some(entry) = self.store.entries.get(&key.node) else {
                continue;
            };
            values.push(&entry.data);
            if let Some(anchor) = SpliceKind::anchor(anchor_ctx, &key.node.to_anchor(anchor_ctx))
                && anchor_ctx.claim_anchor(&anchor)
            {
                // Keep raw HTML anchors out of the PDF backend, which prints them verbatim
                if headers.is_empty() {
                    headers.push_str("ifdef::backend-html5[]\n++++\n");
                }
                headers.push_str(&format!("<span id=\"{anchor}\"></span>\n"));
            }
        }
        if !headers.is_empty() {
            headers.push_str("++++\nendif::[]\n");
        }
        let text = SpliceKind::render(anchor_ctx, warnings, &values)?;
        Ok(format!("{headers}{}{text}{}", SpliceKind::PREFIX, SpliceKind::SUFFIX))
    }

    fn collect_link_targets(
        &self,
        targets: &mut Targets,
        warnings: &mut Vec<Report>,
        decls: &Decls,
        idx_request: usize,
    ) {
        SpliceKind::collect_link_targets(
            targets,
            warnings,
            decls,
            &self.requests[idx_request].keys,
        );
    }

    /// Collects unused totals and sorted key notes, including empty stores.
    fn warn_unused(&self, warnings: &mut Vec<Report>) {
        let keys = self
            .store
            .unused()
            .iter()
            .map(|key| key.to_string())
            .collect::<Vec<_>>();
        warnings.push(error::keys_unused(SpliceKind::NAME, self.store.cardinal(), &keys));
    }
}
