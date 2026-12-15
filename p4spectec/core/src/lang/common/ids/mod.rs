//! Identifiers
//!
//! `Id` for terms, `TId` for types and `ModId` for modules;
//! all are spanned strings.
//! `QId` names a global definition by its module and id;
//! `Name` is a `QId` or an `Id`, as the reference is written.

pub mod id;
pub mod modid;
pub mod name;
pub mod qid;
pub mod tid;
