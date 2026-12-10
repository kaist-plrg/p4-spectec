//! Relation rule-group splices
//!
//! Initialization selects definitions in source order.
//! The generic splicer owns wrappers, anchors, and usage accounting.

use std::{collections::BTreeMap, iter};

use crate::lang::el::ast as el;

use crate::lang::pl::{ast as pl, rule_group};

use crate::lang::traits::print::Print;

use crate::diagnostic::Report;

use super::super::super::{
    adoc::{self, pl::Renderer},
    anchor::AnchorContext,
    collisions::Collisions,
    latex,
};

use super::super::{
    config::{
        PREFIX_LATEX, PREFIX_PROSE, PREFIX_SOURCE, SUFFIX_LATEX, SUFFIX_PROSE, SUFFIX_SOURCE,
    },
    error::Error,
    parser, source,
    splicer::{Key, Kind},
};

// == Splice initialization

/// Selects the EL definitions indexed by this marker.
fn init_from_el(spec_el: &el::Spec) -> BTreeMap<(String, String), (&el::ModId, &el::Def)> {
    spec_el
        .iter()
        .flat_map(|file_el| iter::repeat(&file_el.module).zip(&file_el.defs))
        .filter_map(|(module, def_el)| match &def_el.node {
            el::DefKind::RuleGroup(def) => {
                let qid_rel = el::QId::new(module.clone(), def.id_rel.clone());
                Some(((qid_rel.to_string(), def.id_group.node.to_string()), (module, def_el)))
            }
            _ => None,
        })
        .collect()
}

/// Collects groups from each relation's main dispatch tree,
/// each with the declarations of its relation.
fn init_from_pl(
    spec_pl: &pl::Spec,
) -> BTreeMap<(String, String), (&[pl::VarDecl], rule_group::RuleGroup<'_>)> {
    let mut groups = BTreeMap::new();
    // Otherwise groups have their own marker and stay outside this store
    for def_pl in spec_pl.iter().flat_map(|module_pl| &module_pl.defs) {
        if let pl::DefKind::Rel(pl::RelDef::Defined(rel)) = &def_pl.node.node {
            for group in rule_group::collect_rule_groups(&rel.block) {
                let key = (rel.qid.to_string(), group.id_group.node.to_string());
                groups.insert(key, (rel.vars_local.as_slice(), group));
            }
        }
    }
    groups
}

// == Splice key

impl Key for (String, String) {
    fn to_string(&self) -> String {
        format!("{}/{}", self.0, self.1)
    }

    fn to_anchor(&self, anchor_ctx: &AnchorContext<'_>) -> String {
        anchor_ctx.group(&self.0, &self.1)
    }

    fn parse(
        source: &mut source::Source<'_>,
    ) -> Result<Vec<crate::lang::common::source::Phrase<Self>>, Error> {
        Ok(vec![parser::parse_id_with_sub(source)?])
    }
}

// == Source splicer

/// Renders source fragments for this definition kind.
pub(in super::super) struct Source;

impl<'spec> Kind<'spec> for Source {
    type Key = (String, String);
    type Value = (&'spec el::ModId, &'spec el::Def);
    const NAME: &'static str = "rulegroup-source";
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
    type Key = (String, String);
    type Value = (&'spec el::ModId, &'spec el::Def);
    const NAME: &'static str = "rulegroup-latex";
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
}

// == Prose splicer

/// Renders prose fragments for this definition kind.
pub(in super::super) struct Prose;

impl<'spec> Kind<'spec> for Prose {
    type Key = (String, String);
    type Value = (&'spec [pl::VarDecl], rule_group::RuleGroup<'spec>);
    const NAME: &'static str = "rulegroup-prose";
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
            .map(|(vars_local, group)| {
                let mut renderer = Renderer::new(anchor_ctx, collisions, warnings);
                renderer.render_rulegroup(
                    group.hints,
                    group.qid_rel,
                    group.rel_signature,
                    group.exps_input,
                    vars_local,
                    group.block,
                )
            })
            .collect::<Vec<_>>()
            .join("\n\n"))
    }

    fn anchor(_anchor_ctx: &AnchorContext<'_>, name: &str) -> Option<String> {
        Some(name.to_owned())
    }
}
