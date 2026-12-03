//! Lift nested calls into explicit SL let instructions

mod context;
mod lift;
mod transform;

use crate::lang::sl::ast as sl;
use crate::runtime::envs::algo::MEnv;

/// Lifts nested calls in a structured-language specification.
pub(super) fn expand_spec(menv: &MEnv, spec_sl: sl::Spec) -> sl::Spec {
    transform::expand_spec(menv, spec_sl)
}
