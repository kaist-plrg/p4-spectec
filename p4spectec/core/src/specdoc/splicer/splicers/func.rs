//! Function body splices
//!
//! Initialization selects definitions in source order.
//! The generic splicer owns wrappers, anchors, and usage accounting.

use std::collections::BTreeMap;

use crate::lang::common::{ModId, source::Phrase};

use crate::lang::el::ast as el;

use crate::lang::pl::ast as pl;

use crate::diagnostic::Report;

use super::super::super::{
    adoc,
    anchor::{AnchorContext, Presentation},
    latex,
};

use super::super::{
    config::{
        PREFIX_LATEX, PREFIX_PROSE, PREFIX_SOURCE, SUFFIX_LATEX, SUFFIX_PROSE, SUFFIX_SOURCE,
    },
    anchor::{Decls, Targets},
    error::Error,
    splicer::{Kind, QName},
};

// == Splice initialization

/// Collects clauses for each function while preserving their source order.
fn init_from_el(spec_el: &el::Spec) -> BTreeMap<QName, Vec<&el::Def>> {
    let mut defs: BTreeMap<QName, Vec<&el::Def>> = BTreeMap::new();
    // Append clauses to the function selected by their module and identifier
    for file_el in spec_el {
        for def_el in &file_el.defs {
            let el::DefKind::FuncDef(def) = &def_el.node else {
                continue;
            };
            defs.entry(QName::new(ModId::from_name(&file_el.module), &def.id))
                .or_default()
                .push(def_el);
        }
    }
    defs
}

/// Selects the annotated PL definitions indexed by this marker.
fn init_from_pl(spec_pl: &pl::Spec) -> BTreeMap<QName, &pl::Def> {
    spec_pl
        .iter()
        .flat_map(|module_pl| {
            module_pl
                .defs
                .iter()
                .map(move |def_pl| (module_pl.id, def_pl))
        })
        .filter_map(|(module, def_pl)| match &def_pl.node.node {
            pl::DefKind::MetaFunc(pl::MetaFuncDef::Defined(func)) => {
                Some((QName::new(module, &func.id), def_pl))
            }
            _ => None,
        })
        .collect()
}

// == Source splicer

/// Renders source fragments for this definition kind.
pub(in super::super) struct Source;

impl<'spec> Kind<'spec> for Source {
    type Key = QName;
    type Value = Vec<&'spec el::Def>;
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
        _warnings: &mut Vec<Report>,
        values: &[(ModId, &Self::Value)],
    ) -> Result<String, Error> {
        Ok(values
            .iter()
            .flat_map(|(module, value)| value.iter().map(|def| adoc::el::render_def(*module, def)))
            .collect::<Vec<_>>()
            .join("\n\n"))
    }
}

// == LaTeX splicer

/// Renders LaTeX fragments for this definition kind.
pub(in super::super) struct Latex;

impl<'spec> Kind<'spec> for Latex {
    type Key = QName;
    type Value = Vec<&'spec el::Def>;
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
        _warnings: &mut Vec<Report>,
        values: &[(ModId, &Self::Value)],
    ) -> Result<String, Error> {
        latex::render_defs(
            anchor_ctx,
            values
                .iter()
                .flat_map(|(module, value)| value.iter().map(|def| (*module, *def))),
        )
    }
}

// == Prose splicer

/// Renders prose fragments for this definition kind.
pub(in super::super) struct Prose;

impl<'spec> Kind<'spec> for Prose {
    type Key = QName;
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
        warnings: &mut Vec<Report>,
        values: &[(ModId, &Self::Value)],
    ) -> Result<String, Error> {
        Ok(values
            .iter()
            .filter_map(|(module, value)| {
                adoc::pl::render_def(anchor_ctx, warnings, *module, value)
            })
            .collect::<Vec<_>>()
            .join("\n\n"))
    }

    fn anchor(anchor_ctx: &AnchorContext<'_>, name: &str) -> Option<String> {
        anchor_ctx.func(Presentation::Prose, name)
    }

    fn collect_link_targets(
        targets: &mut Targets,
        warnings: &mut Vec<Report>,
        decls: &Decls,
        keys: &[Phrase<Self::Key>],
    ) {
        targets.add_func_bodies(warnings, Self::NAME, decls, keys);
    }
}
