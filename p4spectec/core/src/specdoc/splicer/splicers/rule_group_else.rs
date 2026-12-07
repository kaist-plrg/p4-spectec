//! Relation else prose splices
//!
//! Initialization selects definitions in source order.
//! The generic splicer owns wrappers, anchors, and usage accounting.

use std::collections::BTreeMap;

use crate::lang::{common::ModId, traits::free::FreeIds};

use crate::lang::el::ast as el;

use crate::lang::pl::ast as pl;

use crate::diagnostic::Report;

use super::super::super::{adoc::pl::Renderer, anchor::AnchorContext};

use super::super::{
    config::{PREFIX_PROSE, SUFFIX_PROSE},
    error::Error,
    splicer::{Kind, QName},
};

// == Splice initialization

/// Selects relations with a nonempty otherwise block.
fn init_from_pl(spec_pl: &pl::Spec) -> BTreeMap<QName, (&pl::Id, &pl::DispatchBlock)> {
    spec_pl
        .iter()
        .flat_map(|module_pl| {
            module_pl
                .defs
                .iter()
                .map(move |def_pl| (module_pl.id, def_pl))
        })
        .filter_map(|(module, def_pl)| match &def_pl.node.node {
            pl::DefKind::Rel(pl::RelDef::Defined(rel)) => rel
                .block_else_opt
                .as_ref()
                .filter(|block| !block.instrs.is_empty())
                .map(|block| (QName::new(module, &rel.id), (&rel.id, block))),
            _ => None,
        })
        .collect()
}

// == Prose splicer

/// Renders prose fragments for this definition kind.
pub(in super::super) struct Prose;

impl<'spec> Kind<'spec> for Prose {
    type Key = QName;
    type Value = (&'spec pl::Id, &'spec pl::DispatchBlock);
    const NAME: &'static str = "rulegroup-prose-else";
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
            .map(|(module, value)| {
                let (id_rel, block_else) = value;
                let mut renderer =
                    Renderer::new(anchor_ctx, warnings, *module, &block_else.free_ids());
                renderer.render_rulegroup_else(id_rel, block_else)
            })
            .collect::<Vec<_>>()
            .join("\n\n"))
    }
}
