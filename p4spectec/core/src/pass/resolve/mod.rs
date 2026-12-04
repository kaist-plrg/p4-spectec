//! Name resolution of elaboration-language specifications
//!
//! `resolve` checks every file's header and replaces each reference
//! with the declaration it names, before elaboration starts:
//! a local binder first, then the current module, then the file's uses in order.
//!
//! ```text
//! mod Typing, use Stdlib:   $find_map(m, k)   -> $Stdlib.find_map(m, k)
//! def $f(def $g) = $g(1):   $g(1)             -> $g(1), a local stays `Local`
//! ```
//!
//! A file may use only modules declared by earlier files,
//! never its own and each at most once,
//! and its uses and written modules must keep the module graph acyclic.
//! Declarations are collected from the whole specification first,
//! so resolution never depends on the order of definitions.

use std::{
    collections::{BTreeMap, BTreeSet},
    rc::Rc,
};

use crate::lang::{
    common::{
        ModId,
        source::{Phrase, Span},
    },
    el::ast as el,
};

mod error;
mod scope;
mod walk;

pub use error::ResolveError;
pub use scope::{FileScope, Namespace};

use scope::Decls;
use walk::Walk;

// == Resolution

/// A resolved specification, with the scope each file's names were read in.
///
/// Every global reference of `spec` is `Global`;
/// a `Local` reference is a local binder.
#[derive(Debug)]
pub struct Resolution {
    pub spec: el::Spec,
    /// One scope per file, in the order of `spec`.
    pub scopes: Vec<Rc<FileScope>>,
}

/// Checks the header of every file and resolves its references, in order.
pub fn resolve(mut spec_el: el::Spec) -> Result<Resolution, ResolveError> {
    let decls = Rc::new(Decls::collect(&spec_el));
    let mut graph = ModuleGraph::default();
    let mut scopes = Vec::new();
    for file_el in &mut spec_el {
        // Open the module, then check its uses in order
        let module = graph.enter(&file_el.module);
        let mut uses = Vec::new();
        for use_el in &file_el.uses {
            let used = graph.add_use(module, &uses, &use_el.module)?;
            uses.push((used, use_el.module.span));
        }
        // Resolve every reference of the file in its scope
        let scope = Rc::new(FileScope { module, uses, decls: Rc::clone(&decls) });
        Walk::new(&scope, &mut graph).file(file_el)?;
        scopes.push(scope);
    }
    Ok(Resolution { spec: spec_el, scopes })
}

// == Module graph

/// Modules seen so far and the dependencies between them.
#[derive(Debug, Default)]
struct ModuleGraph {
    /// Each module to the modules it depends on, with where each edge is written.
    edges: BTreeMap<ModId, Vec<(ModId, Span)>>,
}

impl ModuleGraph {
    /// Opens a file declaring `module`, which becomes a known module.
    fn enter(&mut self, module: &Phrase<ModId>) -> ModId {
        self.edges.entry(module.node).or_default();
        module.node
    }

    /// Adds a use of `module_use` after checking it names an earlier module.
    ///
    /// `uses` are the modules the file already uses.
    fn add_use(
        &mut self,
        module: ModId,
        uses: &[(ModId, Span)],
        module_use: &Phrase<ModId>,
    ) -> Result<ModId, ResolveError> {
        let used = module_use.node;
        // A file cannot use its own module
        if used == module {
            return Err(error::use_self(module_use));
        }
        // A file uses each module at most once
        if let Some((_, span_previous)) = uses.iter().find(|(module_used, _)| *module_used == used)
        {
            return Err(error::use_repeated(module_use, span_previous));
        }
        // Only modules declared by earlier files can be used
        if !self.edges.contains_key(&used) {
            return Err(error::module_undefined(used, &module_use.span));
        }
        self.add_edge(module, used, module_use.span)?;
        Ok(used)
    }

    /// Adds the edge `from -> to` unless it closes a cycle.
    fn add_edge(&mut self, from: ModId, to: ModId, span: Span) -> Result<(), ResolveError> {
        // An edge is kept once, where it is first written
        if self.edges[&from].iter().any(|(target, _)| *target == to) {
            return Ok(());
        }
        // An existing path back from the target closes a cycle
        if let Some(mut chain) = self.find_chain(to, from, &mut BTreeSet::new()) {
            chain.insert(0, (to, span));
            return Err(error::module_cycle(from, &chain));
        }
        self.edges.entry(from).or_default().push((to, span));
        Ok(())
    }

    /// Finds the edges of a path from `from` to `to`, in order.
    fn find_chain(
        &self,
        from: ModId,
        to: ModId,
        visited: &mut BTreeSet<ModId>,
    ) -> Option<Vec<(ModId, Span)>> {
        if from == to {
            return Some(Vec::new());
        }
        // Each module is searched once
        if !visited.insert(from) {
            return None;
        }
        for (next, span) in self.edges.get(&from)? {
            if let Some(mut chain) = self.find_chain(*next, to, visited) {
                chain.insert(0, (*next, *span));
                return Some(chain);
            }
        }
        None
    }
}
