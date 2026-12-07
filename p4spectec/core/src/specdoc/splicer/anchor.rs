//! Declared function and relation targets in skeleton documents
//!
//! Target collection precedes rendering across every input file.
//! Only title markers for declared EL identifiers create reference destinations.

use std::collections::BTreeSet;

use crate::lang::common::{ModId, source::Phrase};

use crate::lang::el::ast as el;

use crate::diagnostic::Report;

use super::super::anchor::{Presentation, anchor_name};

use super::{
    error,
    splicer::{Key, QName},
};

// == Anchor targets

/// Declared functions and relations by qualified name.
#[derive(Default)]
pub(super) struct Decls {
    funcs: BTreeSet<QName>,
    rels: BTreeSet<QName>,
}

/// Title targets of one presentation by qualified name, as anchors name them.
#[derive(Default)]
struct TargetIds {
    funcs: BTreeSet<String>,
    // Function bodies, linked where no title is spliced
    func_bodies: BTreeSet<String>,
    rels: BTreeSet<String>,
}

#[derive(Default)]
/// Holds declared title targets for both presentations.
pub(super) struct Targets {
    prose: TargetIds,
    latex: TargetIds,
}

// == EL declarations

impl Decls {
    /// Collects declarations that may own a title marker.
    pub(super) fn collect_from_el(spec_el: &el::Spec) -> Self {
        let mut decls = Self::default();
        // Collect title-bearing declarations in source order
        for file_el in spec_el {
            let module = ModId::from_name(&file_el.module);
            for def in &file_el.defs {
                match &def.node {
                    // Relation declarations supply relation title targets
                    el::DefKind::ExternRel(rel) => {
                        decls.rels.insert(QName::new(module, &rel.id));
                    }
                    // Defined relations use the same reference namespace
                    el::DefKind::Rel(rel) => {
                        decls.rels.insert(QName::new(module, &rel.id));
                    }
                    // Function declarations supply function title targets
                    el::DefKind::ExternDec(func) => {
                        decls.funcs.insert(QName::new(module, &func.id));
                    }
                    // Builtin functions may also receive document titles
                    el::DefKind::BuiltinDec(func) => {
                        decls.funcs.insert(QName::new(module, &func.id));
                    }
                    // Defined functions are indexed by their declaration
                    el::DefKind::FuncDec(func) => {
                        decls.funcs.insert(QName::new(module, &func.id));
                    }
                    // Other definitions do not declare title targets
                    _ => {}
                }
            }
        }
        decls
    }
}

// == Skeleton targets and renderer lookups

impl Targets {
    /// Adds declared targets and warns about duplicate title occurrences.
    fn add_ids(
        ids_target: &mut BTreeSet<String>,
        warnings: &mut Vec<Report>,
        name: &str,
        qnames_declared: &BTreeSet<QName>,
        qnames: &[Phrase<QName>],
    ) {
        // Ignore undeclared names, retaining duplicate-target diagnostics
        for qname in qnames {
            if qnames_declared.contains(&qname.node) && !ids_target.insert(qname.node.to_string()) {
                warnings.push(error::target_duplicate(&qname.span, name, &qname.node.to_string()));
            }
        }
    }

    fn decls(&self, presentation: Presentation) -> &TargetIds {
        match presentation {
            Presentation::Prose => &self.prose,
            Presentation::Latex => &self.latex,
        }
    }

    fn decls_mut(&mut self, presentation: Presentation) -> &mut TargetIds {
        match presentation {
            Presentation::Prose => &mut self.prose,
            Presentation::Latex => &mut self.latex,
        }
    }

    /// Registers declared function titles and reports repeated destinations.
    pub(super) fn add_funcs(
        &mut self,
        warnings: &mut Vec<Report>,
        presentation: Presentation,
        name: &str,
        decls: &Decls,
        keys: &[Phrase<QName>],
    ) {
        Self::add_ids(&mut self.decls_mut(presentation).funcs, warnings, name, &decls.funcs, keys);
    }

    /// Registers declared function bodies and reports repeated destinations.
    pub(super) fn add_func_bodies(
        &mut self,
        warnings: &mut Vec<Report>,
        name: &str,
        decls: &Decls,
        keys: &[Phrase<QName>],
    ) {
        let ids = &mut self.prose.func_bodies;
        Self::add_ids(ids, warnings, name, &decls.funcs, keys);
    }

    /// Registers declared relation titles and reports repeated destinations.
    pub(super) fn add_rels(
        &mut self,
        warnings: &mut Vec<Report>,
        presentation: Presentation,
        name: &str,
        decls: &Decls,
        keys: &[Phrase<QName>],
    ) {
        Self::add_ids(&mut self.decls_mut(presentation).rels, warnings, name, &decls.rels, keys);
    }

    /// Resolves a declared function title in one presentation.
    pub(super) fn func(&self, presentation: Presentation, name: &str) -> Option<String> {
        let ids = self.decls(presentation);
        (ids.funcs.contains(name) || ids.func_bodies.contains(name))
            .then(|| format!("function_{}_{}", presentation.name(), anchor_name(name)))
    }

    /// Resolves a declared relation title in one presentation.
    pub(super) fn rel(&self, presentation: Presentation, name: &str) -> Option<String> {
        self.decls(presentation)
            .rels
            .contains(name)
            .then(|| format!("relation_{}_{}", presentation.name(), anchor_name(name)))
    }
}
