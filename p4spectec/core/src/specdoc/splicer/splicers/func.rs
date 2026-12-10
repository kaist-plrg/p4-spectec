//! Function body splices
//!
//! Initialization selects definitions in source order.
//! The generic splicer owns wrappers, anchors, and usage accounting.

use std::collections::BTreeMap;

use crate::lang::el::ast as el;

use crate::lang::pl::ast as pl;

use crate::lang::traits::print::Print;

use crate::diagnostic::Report;

use super::super::super::{adoc, anchor::AnchorContext, collisions::Collisions, latex};

use super::super::{
    config::{
        PREFIX_LATEX, PREFIX_PROSE, PREFIX_SOURCE, SUFFIX_LATEX, SUFFIX_PROSE, SUFFIX_SOURCE,
    },
    error::Error,
    splicer::Kind,
};

// == Splice initialization

/// Collects clauses for each function while preserving their source order.
fn init_from_el(spec_el: &el::Spec) -> BTreeMap<String, Vec<(&el::ModId, &el::Def)>> {
    let mut defs: BTreeMap<String, Vec<(&el::ModId, &el::Def)>> = BTreeMap::new();
    // Append clauses to the function selected by their qualified name
    for file_el in spec_el {
        for def_el in &file_el.defs {
            if let el::DefKind::FuncDef(def) = &def_el.node {
                let qid = el::QId::new(file_el.module.clone(), def.id.clone());
                defs.entry(qid.to_string())
                    .or_default()
                    .push((&file_el.module, def_el));
            }
        }
    }
    defs
}

/// Selects the annotated PL definitions indexed by this marker.
fn init_from_pl(spec_pl: &pl::Spec) -> BTreeMap<String, &pl::Def> {
    spec_pl
        .iter()
        .flat_map(|module_pl| &module_pl.defs)
        .filter_map(|def_pl| match &def_pl.node.node {
            pl::DefKind::MetaFunc(pl::MetaFuncDef::Defined(func)) => {
                Some((func.qid.to_string(), def_pl))
            }
            _ => None,
        })
        .collect()
}

// == Source splicer

/// Renders source fragments for this definition kind.
pub(in super::super) struct Source;

impl<'spec> Kind<'spec> for Source {
    type Key = String;
    type Value = Vec<(&'spec el::ModId, &'spec el::Def)>;
    const NAME: &'static str = "func-source";
    const PREFIX: &'static str = PREFIX_SOURCE;
    const SUFFIX: &'static str = SUFFIX_SOURCE;

    fn init(
        spec_el: &'spec el::Spec,
        _spec_pl: &'spec pl::Spec,
    ) -> BTreeMap<Self::Key, Self::Value> {
        init_from_el(spec_el)
    }

    fn render(
        _anchor_ctx: &mut AnchorContext<'_>,
        collisions: &Collisions,
        _warnings: &mut Vec<Report>,
        values: &[&Self::Value],
    ) -> Result<String, Error> {
        Ok(values
            .iter()
            .flat_map(|defs| defs.iter())
            .map(|(module, def)| adoc::el::render_def(collisions, module, def))
            .collect::<Vec<_>>()
            .join("\n\n"))
    }
}

// == LaTeX splicer

/// Renders LaTeX fragments for this definition kind.
pub(in super::super) struct Latex;

impl<'spec> Kind<'spec> for Latex {
    type Key = String;
    type Value = Vec<(&'spec el::ModId, &'spec el::Def)>;
    const NAME: &'static str = "func-latex";
    const PREFIX: &'static str = PREFIX_LATEX;
    const SUFFIX: &'static str = SUFFIX_LATEX;

    fn init(
        spec_el: &'spec el::Spec,
        _spec_pl: &'spec pl::Spec,
    ) -> BTreeMap<Self::Key, Self::Value> {
        init_from_el(spec_el)
    }

    fn render(
        anchor_ctx: &mut AnchorContext<'_>,
        collisions: &Collisions,
        _warnings: &mut Vec<Report>,
        values: &[&Self::Value],
    ) -> Result<String, Error> {
        latex::render_defs(
            anchor_ctx,
            collisions,
            values.iter().flat_map(|defs| defs.iter().copied()),
        )
    }
}

// == Prose splicer

/// Renders prose fragments for this definition kind.
pub(in super::super) struct Prose;

impl<'spec> Kind<'spec> for Prose {
    type Key = String;
    type Value = &'spec pl::Def;
    const NAME: &'static str = "func-prose";
    const PREFIX: &'static str = PREFIX_PROSE;
    const SUFFIX: &'static str = SUFFIX_PROSE;

    fn init(
        _spec_el: &'spec el::Spec,
        spec_pl: &'spec pl::Spec,
    ) -> BTreeMap<Self::Key, Self::Value> {
        init_from_pl(spec_pl)
    }

    fn render(
        anchor_ctx: &mut AnchorContext<'_>,
        collisions: &Collisions,
        warnings: &mut Vec<Report>,
        values: &[&Self::Value],
    ) -> Result<String, Error> {
        Ok(values
            .iter()
            .filter_map(|value| adoc::pl::render_def(anchor_ctx, collisions, warnings, value))
            .collect::<Vec<_>>()
            .join("\n\n"))
    }
}
