//! Relation dispatch prose splices
//!
//! Initialization selects definitions in source order.
//! The generic splicer owns wrappers, anchors, and usage accounting.

use std::collections::BTreeMap;

use crate::lang::el::ast as el;

use crate::lang::pl::ast as pl;

use crate::diagnostic::Report;

use super::super::super::{adoc::pl::Renderer, anchor::AnchorContext};

use super::super::{
    config::{PREFIX_PROSE, SUFFIX_PROSE},
    error::Error,
    splicer::{Kind, Modules, QName},
};

// == Splice initialization

/// Selects the annotated PL definitions indexed by this marker.
fn init_from_pl<'spec>(
    spec_pl: &'spec pl::Spec,
    modules: &Modules,
) -> BTreeMap<QName, &'spec pl::DefinedRel> {
    spec_pl
        .iter()
        .flat_map(|module_pl| &module_pl.defs)
        .filter_map(|def_pl| match &def_pl.node.node {
            pl::DefKind::Rel(pl::RelDef::Defined(rel)) => Some((modules.rel(&rel.id), rel)),
            _ => None,
        })
        .collect()
}

// == Prose splicer

/// Renders prose fragments for this definition kind.
pub(in super::super) struct Prose;

impl<'spec> Kind<'spec> for Prose {
    type Key = QName;
    type Value = &'spec pl::DefinedRel;
    const NAME: &'static str = "rulegroup-dispatch-prose";
    const PREFIX: &'static str = PREFIX_PROSE;
    const SUFFIX: &'static str = SUFFIX_PROSE;

    fn init(
        _spec_el: &'spec el::Spec,
        spec_pl: &'spec pl::Spec,
        modules: &Modules,
    ) -> BTreeMap<Self::Key, Self::Value> {
        init_from_pl(spec_pl, modules)
    }

    fn render(
        anchor_ctx: &mut AnchorContext<'_>,
        warnings: &mut Vec<Report>,
        values: &[&Self::Value],
    ) -> Result<String, Error> {
        Ok(values
            .iter()
            .map(|value| {
                let mut renderer = Renderer::new(anchor_ctx, warnings);
                renderer.render_defined_rel_def_dispatch(value)
            })
            .collect::<Vec<_>>()
            .join("\n\n"))
    }
}
