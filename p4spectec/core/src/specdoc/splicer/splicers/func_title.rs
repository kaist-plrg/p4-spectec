//! Function title splices
//!
//! Initialization selects definitions in source order.
//! The generic splicer owns wrappers, anchors, and usage accounting.

use std::{collections::BTreeMap, iter};

use crate::lang::common::source::Phrase;

use crate::lang::el::ast as el;

use crate::lang::pl::ast as pl;

use crate::lang::traits::print::Print;

use crate::diagnostic::Report;

use super::super::super::{
    adoc,
    anchor::{AnchorContext, Presentation},
    collisions::Collisions,
    latex,
};

use super::super::{
    anchor::{Decls, Targets},
    config::{PREFIX_LATEX, PREFIX_SOURCE, SUFFIX_LATEX, SUFFIX_PROSE, SUFFIX_SOURCE},
    error::Error,
    splicer::Kind,
};

// == Splice initialization

/// Selects the EL definitions indexed by this marker.
fn init_from_el(spec_el: &el::Spec) -> BTreeMap<String, (&el::ModId, &el::Def)> {
    spec_el
        .iter()
        .flat_map(|file_el| iter::repeat(&file_el.module).zip(&file_el.defs))
        .filter_map(|(module, def_el)| {
            let id = match &def_el.node {
                el::DefKind::ExternDec(def) => &def.id,
                el::DefKind::BuiltinDec(def) => &def.id,
                el::DefKind::FuncDec(def) => &def.id,
                _ => return None,
            };
            let qid = el::QId::new(module.clone(), id.clone());
            Some((qid.to_string(), (module, def_el)))
        })
        .collect()
}

/// Selects the annotated PL definitions indexed by this marker.
fn init_from_pl(spec_pl: &pl::Spec) -> BTreeMap<String, &pl::Def> {
    spec_pl
        .iter()
        .flat_map(|module_pl| &module_pl.defs)
        .filter_map(|def_pl| match &def_pl.node.node {
            pl::DefKind::MetaFunc(pl::MetaFuncDef::Extern(func)) => {
                Some((func.qid.to_string(), def_pl))
            }
            pl::DefKind::MetaFunc(pl::MetaFuncDef::Builtin(func)) => {
                Some((func.qid.to_string(), def_pl))
            }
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
    type Value = (&'spec el::ModId, &'spec el::Def);
    const NAME: &'static str = "func-title-source";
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
    type Value = (&'spec el::ModId, &'spec el::Def);
    const NAME: &'static str = "func-title-latex";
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
        latex::render_defs(anchor_ctx, collisions, values.iter().copied().copied())
    }

    fn anchor(anchor_ctx: &AnchorContext<'_>, name: &str) -> Option<String> {
        anchor_ctx.func(Presentation::Latex, name)
    }

    fn collect_link_targets(
        targets: &mut Targets,
        warnings: &mut Vec<Report>,
        decls: &Decls,
        keys: &[Phrase<Self::Key>],
    ) {
        targets.add_funcs(warnings, Presentation::Latex, Self::NAME, decls, keys);
    }
}

// == Prose splicer

/// Renders prose fragments for this definition kind.
pub(in super::super) struct Prose;

impl<'spec> Kind<'spec> for Prose {
    type Key = String;
    type Value = &'spec pl::Def;
    const NAME: &'static str = "func-title-prose";
    const PREFIX: &'static str = "[.sidebar-title.prose-algorithm]\n****\n";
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
            .filter_map(|value| adoc::pl::render_def_title(anchor_ctx, collisions, warnings, value))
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
        targets.add_funcs(warnings, Presentation::Prose, Self::NAME, decls, keys);
    }
}
