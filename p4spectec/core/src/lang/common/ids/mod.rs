//! Identifiers
//!
//! `Id` for terms and `TId` for types; both are spanned strings.
//! `QId` names a global definition by its module and id;
//! `Name` is a `QId` or an `Id`, as the reference is written.

pub mod id;
pub mod name;
pub mod qid;
pub mod tid;
