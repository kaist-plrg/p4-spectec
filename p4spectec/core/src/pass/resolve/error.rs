//! Structured diagnostics authored by resolution
//!
//! Each constructor owns one stable `resolve/...` code;
//! its primary label points at the offending module reference.

use crate::lang::common::ModId;

use crate::diagnostic::{Diagnostic, Label, Report, Severity};

/// Names a resolution failure without adding a wrapper.
pub type ResolveError = Box<Report>;

/// Creates a resolution error diagnostic.
fn cause(
    code: &str,
    message: impl Into<String>,
    labels: Vec<Label>,
    notes: Vec<String>,
) -> ResolveError {
    let diagnostic =
        Diagnostic::new("resolve", Severity::Error, Some(code.to_owned()), message, labels, notes);
    Box::new(diagnostic.into())
}

const USE_UNKNOWN: &str = "resolve/use-unknown";

/// Reports a reference to a module no file declares.
pub(super) fn use_unknown(modid: &ModId) -> ResolveError {
    let message = format!("module `{}` is unknown", modid.node);
    cause(USE_UNKNOWN, message, vec![Label::primary(&modid.span, "")], Vec::new())
}

const USE_SELF: &str = "resolve/use-self";

/// Reports a module that refers to itself, by `use` or by `M#x`.
pub(super) fn use_self(modid: &ModId) -> ResolveError {
    let message = format!("module `{}` cannot use itself", modid.node);
    cause(USE_SELF, message, vec![Label::primary(&modid.span, "")], Vec::new())
}

const USE_CYCLE: &str = "resolve/use-cycle";

/// Reports a reference that closes a cycle of module dependencies.
pub(super) fn use_cycle(modid_from: &ModId, modid_to: &ModId) -> ResolveError {
    let message = format!(
        "module `{}` cannot use module `{}` because it would create a cycle",
        modid_from.node, modid_to.node
    );
    cause(
        USE_CYCLE,
        message,
        vec![Label::primary(&modid_to.span, ""), Label::secondary(&modid_from.span, "")],
        Vec::new(),
    )
}

const USE_DUPLICATE: &str = "resolve/use-duplicate";

/// Reports a file that opens the same module twice.
pub(super) fn use_duplicate(modid_from: &ModId, modid_to: &ModId) -> ResolveError {
    let message = format!(
        "module `{}` cannot use module `{}` because it already uses it",
        modid_from.node, modid_to.node
    );
    cause(
        USE_DUPLICATE,
        message,
        vec![Label::primary(&modid_to.span, ""), Label::secondary(&modid_from.span, "")],
        Vec::new(),
    )
}
