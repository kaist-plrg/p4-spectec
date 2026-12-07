//! Link resolution and declared destinations for a document batch
//!
//! Callers supply function and relation lookups after collecting document titles
//! Group and otherwise destinations are derived from qualified definition names
//! One context tracks emitted destinations across all fragments in the batch,
//! numbers alternative blocks so their arm anchors stay distinct,
//! and holds the module and qualified variable bases of the definition rendered

use std::collections::BTreeSet;

use crate::lang::common::{
    ModId,
    ds::set::{IdSet, VarSet},
};

// == Definitions

/// Writes a qualified name as an anchor, which cannot hold `#`.
///
///   Cast#cast_type   -> Cast.cast_type
pub fn anchor_name(name: &str) -> String {
    name.replace('#', ".")
}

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
    func: &'a dyn Fn(Presentation, &str) -> Option<String>,
    rel: &'a dyn Fn(Presentation, &str) -> Option<String>,
    counter_blocks: usize,
    emitted: BTreeSet<String>,
    module: ModId,
    bases_qualified: IdSet,
}

impl Default for AnchorContext<'_> {
    /// Starts a document batch with no resolved links or declared destinations.
    fn default() -> Self {
        Self::new(&|_, _| None, &|_, _| None)
    }
}

impl<'a> AnchorContext<'a> {
    /// Starts a document batch with supplied lookups and no declared destinations.
    pub fn new(
        func: &'a dyn Fn(Presentation, &str) -> Option<String>,
        rel: &'a dyn Fn(Presentation, &str) -> Option<String>,
    ) -> Self {
        Self {
            func,
            rel,
            counter_blocks: 0,
            emitted: BTreeSet::new(),
            module: ModId::default(),
            bases_qualified: IdSet::new(),
        }
    }

    /// Enters the module of the definition rendered next.
    pub fn enter(&mut self, module: ModId) {
        self.module = module;
        self.bases_qualified = IdSet::new();
    }

    /// Qualifies the bases that variables of different modules share in `vars`.
    pub fn enter_vars(&mut self, vars: &VarSet) {
        self.bases_qualified = vars.bases_colliding();
    }

    /// Returns the variable bases written with their module.
    pub fn bases_qualified(&self) -> &IdSet {
        &self.bases_qualified
    }

    /// Returns the module of the definition being rendered.
    pub fn module(&self) -> ModId {
        self.module
    }

    /// Qualifies a name declared in the module of the definition being rendered.
    pub fn qualify(&self, id: &str) -> String {
        format!("{}.{id}", self.module)
    }

    /// Resolves a function title by qualified name, without a leading hash.
    pub fn func(&self, presentation: Presentation, name: &str) -> Option<String> {
        (self.func)(presentation, name)
    }

    /// Resolves a relation title by qualified name, without a leading hash.
    pub fn rel(&self, presentation: Presentation, name: &str) -> Option<String> {
        (self.rel)(presentation, name)
    }

    /// Returns a rule-group anchor of a qualified relation, sanitizing path separators.
    pub fn group(&self, id_rel: &str, id_group: &str) -> String {
        let id_rel_sanitized = anchor_name(id_rel).replace('/', "-");
        let id_group_sanitized = id_group.replace('/', "-");
        format!("{id_rel_sanitized}-{id_group_sanitized}")
    }

    /// Returns the anchor of an otherwise block of a qualified definition.
    pub fn otherwise(&self, def_kind: DefKind, id_def: &str) -> String {
        let prefix = match def_kind {
            DefKind::Func => "func",
            DefKind::Rel => "rel",
        };
        format!("{prefix}:{id_def}-else")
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
