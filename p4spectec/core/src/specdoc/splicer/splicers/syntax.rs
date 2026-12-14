//! Syntax source splices
//!
//! Initialization selects definitions in source order.
//! The generic splicer owns wrappers, anchors, and usage accounting.

use std::{collections::BTreeMap, iter};

use crate::lang::common::source::Phrase;

use crate::lang::el::ast as el;

use crate::lang::pl::ast as pl;

use crate::lang::traits::print::Print;

use crate::diagnostic::Report;

use super::super::super::{adoc, anchor::AnchorContext, collisions::Collisions};

use super::super::{
    anchor::{Decls, Targets},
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
                el::DefKind::ExternSyntax(def) => &def.id,
                el::DefKind::Syntax(def) => &def.id,
                _ => return None,
            };
            let qid = el::QId::new(module.clone(), id.clone());
            Some((qid.to_string(), (module, def_el)))
        })
        .collect()
}

// == Source splicer

/// Renders source fragments for this definition kind.
pub(in super::super) struct Source;

impl<'spec> Kind<'spec> for Source {
    type Key = String;
    type Value = (&'spec el::ModId, &'spec el::Def);
    const NAME: &'static str = "syntax";
    const PREFIX: &'static str = "[source,bison]\n----\n";
    const SUFFIX: &'static str = "\n----";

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

    fn anchor(anchor_ctx: &AnchorContext<'_>, name: &str) -> Option<String> {
        anchor_ctx.typ(name)
    }

    fn collect_link_targets(
        targets: &mut Targets,
        _warnings: &mut Vec<Report>,
        _decls: &Decls,
        keys: &[Phrase<Self::Key>],
    ) {
        targets.add_typs(keys);
    }
}
