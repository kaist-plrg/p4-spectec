//! Structured diagnostics authored by name resolution
//!
//! Each constructor owns one stable `resolve/...` code:
//! module headers and uses, the module graph they form,
//! the module a definition head names, and the names a reference can see.

use crate::lang::{
    common::{Id, ModId, ModPath, source::Span},
    traits::print::Print,
};

use crate::diagnostic::{Diagnostic, Label, Report, Severity};

use super::scope::Namespace;

/// Names a structured name-resolution failure without adding a wrapper.
pub type ResolveError = Box<Report>;

/// Creates a boxed error report.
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

// == Module

const MODULE_UNDEFINED: &str = "resolve/module-undefined";

/// Reports a module that no earlier file declares.
pub(super) fn module_undefined(path: &ModPath) -> ResolveError {
    let message = format!("module `{}` is undefined", path.to_string());
    let labels = vec![Label::primary(&path.span(), "no earlier file declares this module")];
    cause(MODULE_UNDEFINED, message, labels, Vec::new())
}

const MODULE_CYCLE: &str = "resolve/module-cycle";

/// Reports a dependency that closes a cycle, labeling each edge in order.
///
/// The first edge of `cycle` leaves `module`; each later one leaves the previous target.
pub(super) fn module_cycle(module: ModId, cycle: &[(ModId, Span)]) -> ResolveError {
    let mut labels = Vec::new();
    let mut source = module;
    for (idx, (target, span)) in cycle.iter().enumerate() {
        let text = format!("`{source}` depends on `{target}`");
        labels.push(match idx {
            0 => Label::primary(span, text),
            _ => Label::secondary(span, text),
        });
        source = *target;
    }
    let message = format!("module `{module}` depends on itself");
    cause(MODULE_CYCLE, message, labels, Vec::new())
}

// == Use

const USE_REPEATED: &str = "resolve/use-repeated";

/// Reports a module used twice in one file.
pub(super) fn use_repeated(path: &ModPath, span_previous: &Span) -> ResolveError {
    let labels =
        vec![Label::primary(&path.span(), ""), Label::secondary(span_previous, "first use")];
    let message = format!("module `{}` is already used", path.to_string());
    cause(USE_REPEATED, message, labels, Vec::new())
}

const USE_SELF: &str = "resolve/use-self";

/// Reports a file that uses its own module.
pub(super) fn use_self(path: &ModPath) -> ResolveError {
    let message = format!("module `{}` cannot use itself", path.to_string());
    cause(USE_SELF, message, vec![Label::primary(&path.span(), "")], Vec::new())
}

// == Definition

const DEFINITION_OUTSIDE_MODULE: &str = "resolve/definition-outside-module";

/// Reports a definition head naming a declaration of another module.
pub(super) fn definition_outside_module(
    id: &Id,
    module: ModId,
    span_declaration: &Span,
) -> ResolveError {
    let labels = vec![
        Label::primary(&id.span, "defined outside its module"),
        Label::secondary(span_declaration, format!("declared in module `{module}`")),
    ];
    let message = format!("`{}` belongs to module `{module}`", id.node);
    cause(DEFINITION_OUTSIDE_MODULE, message, labels, Vec::new())
}

// == Name

const NAME_NOT_VISIBLE: &str = "resolve/name-not-visible";

/// Reports a bare name declared in a module the file neither is nor uses.
pub(super) fn name_not_visible(
    namespace: Namespace,
    id: &Id,
    module: ModId,
    span_declaration: &Span,
) -> ResolveError {
    let labels = vec![
        Label::primary(&id.span, ""),
        Label::secondary(span_declaration, format!("declared in module `{module}`")),
    ];
    let message = format!("`{}` is not visible here", id.node);
    // Meta-variables can only be opened by a use
    let note = match namespace {
        Namespace::Metavar => format!("add `use {module}`"),
        Namespace::Func => format!("add `use {module}` or write `${module}.{}`", id.node),
        Namespace::Typ | Namespace::Rel => {
            format!("add `use {module}` or write `{module}.{}`", id.node)
        }
    };
    cause(NAME_NOT_VISIBLE, message, labels, vec![note])
}

const QUALIFIED_NAME_UNDEFINED: &str = "resolve/qualified-name-undefined";

/// Reports a qualified name its module does not declare.
pub(super) fn qualified_name_undefined(path: &ModPath, id: &Id) -> ResolveError {
    let message = format!("module `{}` does not declare `{}`", path.to_string(), id.node);
    cause(QUALIFIED_NAME_UNDEFINED, message, vec![Label::primary(&id.span, "")], Vec::new())
}
