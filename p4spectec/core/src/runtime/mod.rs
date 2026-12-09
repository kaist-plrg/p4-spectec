//! Environments and operations shared by language passes and interpreters
//!
//! `dim`, `typdef`, and `functypdef` are the static shapes passes track;
//! `envs` groups environments by consumer;
//! `ops` implements type and value operations over them.

pub mod dim;
pub mod envs;
pub mod functypdef;
pub mod ops;
pub mod typdef;
