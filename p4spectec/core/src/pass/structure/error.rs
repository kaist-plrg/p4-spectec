//! Reports for source-reachable structuring limitations
//!
//! Validated AL establishes the internal shape and binding invariants.
//! Type operations can still fail on validated inputs.

use crate::lang::{common::source::Span, il::ast::VarPrem, traits::print::Print};

use crate::diagnostic::{Diagnostic, Label, Report, Severity};

use crate::runtime::ops::typ::TypeError;

/// Names a structuring report without adding a wrapper.
pub type StructureError = Box<Report>;

/// Creates a structuring diagnostic at the operation's source location.
fn cause(code: &str, message: impl Into<String>, span: &Span) -> StructureError {
    Box::new(
        Diagnostic::new(
            "structure",
            Severity::Error,
            Some(code.to_owned()),
            message,
            vec![Label::primary(span, "")],
            vec![],
        )
        .into(),
    )
}

const TYPE_OPERATION_INVALID: &str = "structure/type-operation-invalid";

/// Promotes a type operation failure without losing its original location.
pub(super) fn type_operation_invalid(error: TypeError) -> StructureError {
    cause(TYPE_OPERATION_INVALID, format!("type operation failed: {}", error.kind), &error.span)
}

const VAR_PREM_TYPE_MISMATCH: &str = "structure/var-prem-type-mismatch";

/// Reports one variable declared with two types in one body,
/// `scope` naming what merged into it, as `the clauses of function `$f``.
pub(super) fn var_prem_type_mismatch(
    scope: &str,
    var_prem: &VarPrem,
    var_prem_other: &VarPrem,
) -> StructureError {
    Box::new(
        Diagnostic::new(
            "structure",
            Severity::Error,
            Some(VAR_PREM_TYPE_MISMATCH.to_owned()),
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
            vec!["These merge into one body, so they share declarations.".to_owned()],
        )
        .into(),
    )
}
