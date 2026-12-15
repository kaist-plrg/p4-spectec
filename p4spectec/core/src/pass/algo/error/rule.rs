//! Relation input hints and shared rule input diagnostics
//!
//! Invalid hints and terminal overlap failures become reports at rule boundaries.

use crate::lang::{
    common::source::Span, hints::input::InputError, il::ast::VarPrem, traits::print::Print,
};

use crate::diagnostic::Label;

use super::{AlgoError, cause};

const RELATION_INPUT_HINT_INVALID: &str = "algo/relation-input-hint-invalid";

/// Reports an invalid relation input hint in directly supplied IL.
pub(crate) fn relation_input_hint_invalid(error: InputError, span: Span) -> AlgoError {
    cause(
        RELATION_INPUT_HINT_INVALID,
        format!("invalid relation input hint: {error}"),
        vec![Label::primary(&span, "")],
        vec![],
    )
}

const RULE_INPUT_MISMATCH: &str = "algo/rule-input-mismatch";

/// Reports input templates that cannot overlap in directly supplied IL.
pub(crate) fn rule_input_mismatch(span: &Span) -> AlgoError {
    cause(
        RULE_INPUT_MISMATCH,
        "cannot anti-unify rule inputs",
        vec![Label::primary(span, "")],
        vec![],
    )
}

const VAR_PREM_TYPE_MISMATCH: &str = "algo/var-prem-type-mismatch";

/// Reports one variable declared with two types in one input match,
/// `scope` naming what shares it, as `the rules of rule group `R/g``.
pub(crate) fn var_prem_type_mismatch(
    scope: &str,
    var_prem: &VarPrem,
    var_prem_other: &VarPrem,
) -> AlgoError {
    cause(
        VAR_PREM_TYPE_MISMATCH,
        format!(
            "variable `{}` is declared as `{}` and `{}` across {scope}",
            Print::to_string(&var_prem.id),
            Print::to_string(&var_prem.typ),
            Print::to_string(&var_prem_other.typ)
        ),
        vec![
            Label::primary(&var_prem.id.span, ""),
            Label::secondary(&var_prem_other.id.span, "declared here first"),
        ],
        vec!["These share one input match, so they share declarations.".to_owned()],
    )
}
