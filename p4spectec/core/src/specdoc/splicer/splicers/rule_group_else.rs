//! Relation else prose splices
//!
//! Initialization selects definitions in source order.
//! The generic splicer owns wrappers, anchors, and usage accounting.

use std::collections::BTreeMap;

use crate::lang::el::ast as el;

use crate::lang::pl::ast as pl;

use crate::lang::traits::print::Print;

use crate::diagnostic::Report;

use super::super::super::{adoc::pl::Renderer, anchor::AnchorContext, collisions::Collisions};

use super::super::{
    config::{PREFIX_PROSE, SUFFIX_PROSE},
    error::Error,
    splicer::Kind,
};

// == Splice initialization

/// Selects relations with a nonempty otherwise block,
/// each with the declarations of its relation.
fn init_from_pl(
    spec_pl: &pl::Spec,
) -> BTreeMap<String, (&pl::QId, &[pl::VarDecl], &pl::DispatchBlock)> {
    spec_pl
        .iter()
        .flat_map(|module_pl| &module_pl.defs)
        .filter_map(|def_pl| match &def_pl.node.node {
            pl::DefKind::Rel(pl::RelDef::Defined(rel)) => rel
                .block_else_opt
                .as_ref()
                .filter(|block| !block.instrs.is_empty())
                .map(|block| (rel.qid.to_string(), (&rel.qid, rel.vars_local.as_slice(), block))),
            _ => None,
        })
        .collect()
}

// == Prose splicer

/// Renders prose fragments for this definition kind.
pub(in super::super) struct Prose;

impl<'spec> Kind<'spec> for Prose {
    type Key = String;
    type Value = (&'spec pl::QId, &'spec [pl::VarDecl], &'spec pl::DispatchBlock);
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
        collisions: &Collisions,
        warnings: &mut Vec<Report>,
        values: &[&Self::Value],
    ) -> Result<String, Error> {
        Ok(values
            .iter()
            .map(|value| {
                let (qid_rel, vars_local, block_else) = value;
                let mut renderer = Renderer::new(anchor_ctx, collisions, warnings);
                renderer.render_rulegroup_else(qid_rel, vars_local, block_else)
            })
            .collect::<Vec<_>>()
            .join("\n\n"))
    }
}
