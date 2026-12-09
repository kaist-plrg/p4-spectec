//! Type lookup and operation diagnostics during algorithmic conversion
//!
//! Constructors preserve locations from type operations and directly supplied IL.

use crate::lang::{common::Name, traits::print::Print};

use crate::diagnostic::Label;

use crate::runtime::ops::typ::TypeError;

use super::{AlgoError, cause};

const TYPE_OPERATION_INVALID: &str = "algo/type-operation-invalid";

/// Promotes a terminal type operation failure at its original location.
pub(crate) fn type_operation_invalid(error: TypeError) -> AlgoError {
    cause(
        TYPE_OPERATION_INVALID,
        format!("type operation failed: {}", error.kind),
        vec![Label::primary(&error.span, "")],
        vec![],
    )
}

const TYPE_UNDEFINED: &str = "algo/type-undefined";

/// Reports a missing type in directly supplied IL.
pub(crate) fn type_undefined(name: &Name) -> AlgoError {
    cause(
        TYPE_UNDEFINED,
        format!("type `{}` is not defined", Print::to_string(name)),
        vec![Label::primary(&name.id().span, "")],
        vec![],
    )
}
