//! Invocation and evaluation frames
//!
//! Frame messages are formatted only after evaluation fails.

use crate::lang::traits::print::Print;

use crate::lang::il::ast::{Name, QId, Typ};

/// Describes a function invocation, including supplied type arguments.
pub fn message_func_invocation(name: &Name, targs: &[Typ]) -> String {
    // Omit the angle brackets for monomorphic calls
    if targs.is_empty() {
        return format!("while invoking ${}", Print::to_string(name));
    }
    // Format instantiated arguments only on the failure path
    format!(
        "while invoking ${}<{}>",
        Print::to_string(name),
        targs
            .iter()
            .map(Print::to_string)
            .collect::<Vec<_>>()
            .join(", ")
    )
}

/// Describes a relation invocation.
pub fn message_rel_invocation(qid: &QId) -> String {
    format!("while invoking {}", Print::to_string(qid))
}
