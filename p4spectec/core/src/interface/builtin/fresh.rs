//! Fresh-type-id builtin
//!
//! `fresh_typeId` names fresh types `FRESH__0`, `FRESH__1`, ...
//! and returns the first name absent from its bound set;
//! for example, `$fresh_typeId({FRESH__0, T})` yields `FRESH__1`.

use std::collections::HashSet;

use crate::lang::{
    common::source::Span,
    data::{
        arena::Arena,
        value::flat::{self as value, Value},
    },
    il::ast::Typ,
};

use super::{BuiltinError, extract};

/// `dec $fresh_typeId(bound) : typeId`, a type id not in the bound set.
pub fn fresh_type_id(
    arena: &mut Arena,
    targs: &[Typ],
    values: &[Value],
) -> Result<Value, BuiltinError> {
    extract::zero(targs)?;
    let value_set = extract::one(values)?;
    // Collect the bound type ids from the list inside the set case
    let value_case = value::get::case(arena, value_set)?;
    let value_list = extract::one(value_case.args())?;
    let values_elem = value::get::list(arena, value_list)?;
    let texts = values_elem
        .iter()
        .map(|value_elem| value::get::text(arena, value_elem))
        .collect::<Result<HashSet<&str>, _>>()?;
    // Take the first name not bound; the bound set is finite
    let type_id = (0_u64..)
        .map(|idx| format!("FRESH__{idx}"))
        .find(|type_id| !texts.contains(type_id.as_str()))
        .expect("a finite set misses some fresh name");
    let value = value::make::text(arena, type_id, Span::default())?;
    Ok(value)
}
