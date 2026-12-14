//! Link resolution and declared destinations for a document batch
//!
//! Callers supply type, function, and relation lookups after collecting document titles
//! Group and otherwise destinations are derived from qualified names
//! One context tracks emitted destinations across all fragments in the batch
//! and numbers alternative blocks so their arm anchors stay distinct
//!
//! Names come printed, `Cast#f`; anchors write them `Cast.f`,
//! since an AsciiDoc or HTML id holds no `#`.

use std::collections::BTreeSet;

// == Definitions

/// Identifies a function or relation destination.
#[derive(Clone, Copy, Debug)]
pub enum DefKind {
    /// Identifies a function.
    Func,
    /// Identifies a relation.
    Rel,
}

// == Presentations

/// Selects the presentation of a function or relation title.
#[derive(Clone, Copy)]
pub enum Presentation {
    /// Selects a prose title.
    Prose,
    /// Selects a mathematical title.
    Latex,
}

impl Presentation {
    /// Returns the title namespace component.
    pub fn name(self) -> &'static str {
        match self {
            Self::Prose => "prose",
            Self::Latex => "latex",
        }
    }
}

// == Anchor context

/// Resolves document links and tracks destinations already declared.
pub struct AnchorContext<'a> {
    typ: &'a dyn Fn(&str) -> Option<String>,
    func: &'a dyn Fn(Presentation, &str) -> Option<String>,
    rel: &'a dyn Fn(Presentation, &str) -> Option<String>,
    counter_blocks: usize,
    emitted: BTreeSet<String>,
}

impl Default for AnchorContext<'_> {
    /// Starts a document batch with no resolved links or declared destinations.
    fn default() -> Self {
        Self::new(&|_| None, &|_, _| None, &|_, _| None)
    }
}

impl<'a> AnchorContext<'a> {
    /// Starts a document batch with supplied lookups and no declared destinations.
    pub fn new(
        typ: &'a dyn Fn(&str) -> Option<String>,
        func: &'a dyn Fn(Presentation, &str) -> Option<String>,
        rel: &'a dyn Fn(Presentation, &str) -> Option<String>,
    ) -> Self {
        Self { typ, func, rel, counter_blocks: 0, emitted: BTreeSet::new() }
    }

    /// Writes a printed qualified name as an anchor id.
    /// anchor_id("Cast#f")   -> "Cast.f"
    fn anchor_id(name: &str) -> String {
        name.replace('#', ".")
    }

    /// Resolves a syntax definition, `IR#typeIR` as `IR.typeIR`.
    pub fn typ(&self, name: &str) -> Option<String> {
        (self.typ)(name).map(|anchor| Self::anchor_id(&anchor))
    }

    /// Resolves a function title, `Cast#f`, without a leading hash.
    pub fn func(&self, presentation: Presentation, name: &str) -> Option<String> {
        (self.func)(presentation, name).map(|anchor| Self::anchor_id(&anchor))
    }

    /// Resolves a relation title, `Cast#R`, without a leading hash.
    pub fn rel(&self, presentation: Presentation, name: &str) -> Option<String> {
        (self.rel)(presentation, name).map(|anchor| Self::anchor_id(&anchor))
    }

    /// Returns a rule-group anchor, sanitizing path separators.
    pub fn group(&self, name_rel: &str, id_group: &str) -> String {
        let id_rel_sanitized = Self::anchor_id(name_rel).replace('/', "-");
        let id_group_sanitized = id_group.replace('/', "-");
        format!("{id_rel_sanitized}-{id_group_sanitized}")
    }

    /// Returns the anchor of an otherwise block.
    pub fn otherwise(&self, def_kind: DefKind, name_def: &str) -> String {
        let prefix = match def_kind {
            DefKind::Func => "func",
            DefKind::Rel => "rel",
        };
        format!("{prefix}:{}-else", Self::anchor_id(name_def))
    }

    /// Allocates the anchor prefix of an alternative block, distinct within the batch.
    pub fn block_fresh(&mut self) -> String {
        self.counter_blocks += 1;
        format!("bk-{}", self.counter_blocks)
    }

    /// Returns the anchor of an ordered arm within an alternative block.
    pub fn arm(&self, anchor_block: &str, idx: usize) -> String {
        let num = idx + 1;
        format!("{anchor_block}-arm-{num}")
    }

    /// Registers a destination and reports whether this is its first declaration.
    pub fn claim_anchor(&mut self, anchor: &str) -> bool {
        self.emitted.insert(anchor.to_owned())
    }
}
