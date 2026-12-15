//! Structured diagnostics authored by resolution
//!
//! Each constructor owns one stable `resolve/...` code;
//! its primary label points at the offending module reference.

use crate::lang::{
    common::{Id, ModId, QId, source::Span},
    traits::print::Print,
};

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

// == Module references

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

/// Reports a reference that closes a cycle of module dependencies,
/// labeling each edge of the existing `path` back to `modid_from`.
pub(super) fn use_cycle(modid_from: &ModId, modid_to: &ModId, path: &[ModId]) -> ResolveError {
    let message = format!(
        "module `{}` cannot use module `{}` because it would create a cycle",
        modid_from.node, modid_to.node
    );
    let uses = |modid_from: &ModId, modid_to: &ModId| {
        format!("`{}` uses `{}`", modid_from.node, modid_to.node)
    };
    let mut labels = vec![Label::primary(&modid_to.span, uses(modid_from, modid_to))];
    let mut modid_prev = modid_to;
    for modid_next in path {
        labels.push(Label::secondary(&modid_next.span, uses(modid_prev, modid_next)));
        modid_prev = modid_next;
    }
    cause(USE_CYCLE, message, labels, Vec::new())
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

// == Names

/// Builds an error for a name no module declares;
/// `modid` is the module a qualified name `M#x` points to.
fn undefined(code: &str, kind: &str, id: &Id, modid: Option<&ModId>) -> ResolveError {
    let message = match modid {
        Some(modid) => format!("{} `{}#{}` is undefined", kind, modid.node, id.node),
        None => format!("{} `{}` is undefined", kind, id.node),
    };
    cause(code, message, vec![Label::primary(&id.span, "")], Vec::new())
}

const TYPE_UNDEFINED: &str = "resolve/type-undefined";

/// Reports an undeclared type, bare or qualified.
pub(super) fn type_undefined(id: &Id, modid: Option<&ModId>) -> ResolveError {
    undefined(TYPE_UNDEFINED, "type", id, modid)
}

const VAR_UNDEFINED: &str = "resolve/var-undefined";

/// Reports an undeclared meta-variable, bare or qualified.
pub(super) fn var_undefined(id: &Id, modid: Option<&ModId>) -> ResolveError {
    undefined(VAR_UNDEFINED, "meta-variable", id, modid)
}

const REL_UNDEFINED: &str = "resolve/rel-undefined";

/// Reports an undeclared relation, bare or qualified.
pub(super) fn rel_undefined(id: &Id, modid: Option<&ModId>) -> ResolveError {
    undefined(REL_UNDEFINED, "relation", id, modid)
}

const FUNC_UNDEFINED: &str = "resolve/func-undefined";

/// Reports an undeclared function, bare or qualified.
pub(super) fn func_undefined(id: &Id, modid: Option<&ModId>) -> ResolveError {
    undefined(FUNC_UNDEFINED, "function", id, modid)
}

// == Declarations

/// Builds a repeat error that relates the first declaration.
fn repeated(code: &str, kind: &str, id: &Id, id_previous: &Id) -> ResolveError {
    let message = format!("{} `{}` was already declared", kind, id.node);
    let labels = vec![
        Label::primary(&id.span, ""),
        Label::secondary(&id_previous.span, "first declared here"),
    ];
    cause(code, message, labels, Vec::new())
}

const TYPE_REPEATED: &str = "resolve/type-repeated";

/// Reports a type declared twice in one module.
pub(super) fn type_repeated(id: &Id, id_previous: &Id) -> ResolveError {
    repeated(TYPE_REPEATED, "type", id, id_previous)
}

const VAR_REPEATED: &str = "resolve/var-repeated";

/// Reports a meta-variable that reuses a meta-variable or type name.
pub(super) fn var_repeated(id: &Id, id_previous: &Id) -> ResolveError {
    repeated(VAR_REPEATED, "meta-variable", id, id_previous)
}

const REL_REPEATED: &str = "resolve/rel-repeated";

/// Reports a relation declared twice in one module.
pub(super) fn rel_repeated(id: &Id, id_previous: &Id) -> ResolveError {
    repeated(REL_REPEATED, "relation", id, id_previous)
}

const FUNC_REPEATED: &str = "resolve/func-repeated";

/// Reports a function declared twice in one module.
pub(super) fn func_repeated(id: &Id, id_previous: &Id) -> ResolveError {
    repeated(FUNC_REPEATED, "function", id, id_previous)
}

// == Function parameters

const FUNC_PARAM_QUALIFIED: &str = "resolve/func-param-qualified";

/// Reports a clause head argument `$A#g`, which must be a bare `$g`.
pub(super) fn func_param_qualified(qid: &QId) -> ResolveError {
    let message = format!("function parameter `{}` cannot be qualified", Print::to_string(qid));
    cause(FUNC_PARAM_QUALIFIED, message, vec![Label::primary(&qid.id.span, "")], Vec::new())
}

// == Extensions

/// Builds an error for a definition extending a name
/// that its own module does not declare.
fn extension_undeclared(code: &str, kind: &str, id: &Id, modid: &ModId) -> ResolveError {
    let message = format!("{} `{}` is not declared in module `{}`", kind, id.node, modid.node);
    cause(code, message, vec![Label::primary(&id.span, "")], Vec::new())
}

const REL_EXTENSION_UNDECLARED: &str = "resolve/rel-extension-undeclared";

/// Reports rules for a relation the module does not declare.
pub(super) fn rel_extension_undeclared(id: &Id, modid: &ModId) -> ResolveError {
    extension_undeclared(REL_EXTENSION_UNDECLARED, "relation", id, modid)
}

const FUNC_EXTENSION_UNDECLARED: &str = "resolve/func-extension-undeclared";

/// Reports clauses or rows for a function the module does not declare.
pub(super) fn func_extension_undeclared(id: &Id, modid: &ModId) -> ResolveError {
    extension_undeclared(FUNC_EXTENSION_UNDECLARED, "function", id, modid)
}

// == Variable premises

const VAR_PREM_ITERATED: &str = "resolve/var-iterated";

/// Reports a variable premise under an iteration, as `-- (var x : t)*`.
pub(super) fn var_prem_iterated(span: &Span) -> ResolveError {
    cause(
        VAR_PREM_ITERATED,
        "cannot iterate a `var` premise",
        vec![Label::primary(span, "")],
        vec!["A variable premise declares its variable once for the rule.".to_owned()],
    )
}
