//! Metavariable reference splices
//!
//! `${var: IR#typeIR}` stands inline in running text
//! and renders the metavariable as prose code.
//! A syntax definition names a metavariable of its own type,
//! and a `var` definition declares one.

use std::{collections::BTreeMap, iter};

use crate::lang::el::ast as el;

use crate::lang::pl::ast as pl;

use crate::lang::traits::print::Print;

use crate::diagnostic::Report;

use super::super::super::{adoc, anchor::AnchorContext, collisions::Collisions};

use super::super::{error::Error, splicer::Kind};

// == Splice initialization

/// Selects the metavariables that syntax and `var` definitions name.
fn init_from_el(spec_el: &el::Spec) -> BTreeMap<String, el::QId> {
    spec_el
        .iter()
        .flat_map(|file_el| iter::repeat(&file_el.module).zip(&file_el.defs))
        .filter_map(|(module, def_el)| {
            let id = match &def_el.node {
                el::DefKind::ExternSyntax(def) => &def.id,
                el::DefKind::Syntax(def) => &def.id,
                el::DefKind::Var(def) => &def.id,
                _ => return None,
            };
            let qid = el::QId::new(module.clone(), id.clone());
            Some((qid.to_string(), qid))
        })
        .collect()
}

// == Prose splicer

/// Renders inline metavariable references.
pub(in super::super) struct Prose;

impl<'spec> Kind<'spec> for Prose {
    type Key = String;
    type Value = el::QId;
    const NAME: &'static str = "var";
    const PREFIX: &'static str = "";
    const SUFFIX: &'static str = "";
    // A reference in running text does not present the definition
    const REPORTS_UNUSED: bool = false;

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
            .map(|qid_var| adoc::pl::render_var(collisions, qid_var))
            .collect::<Vec<_>>()
            .join(", "))
    }
}
