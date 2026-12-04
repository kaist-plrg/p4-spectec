//! Data shared by the language representations
//!
//! Identifiers, module names, iteration markers, source spans,
//! primitive values, notation atoms,
//! and the syntax-keyed collections built on them.

pub mod ds;
pub mod ids;
pub mod iter;
pub mod module;
pub mod notation;
pub mod prim;
pub mod source;

pub use ids::{id::Id, name::Name, qid::QId, tid::TId};
pub use iter::Iter;
pub use module::ModId;
