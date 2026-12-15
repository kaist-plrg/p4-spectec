//! Dispatch of specification builtin calls to their Rust implementations
//!
//! Construction installs the standard entries in specification order
//! and then applies interface-specific overrides.
//! Invocation resolves one name and calls its implementation;
//! for example, `sum_nat` dispatches to `nats::sum_nat`.
//! Every builtin is pure, so a successful result may be memoized.

use crate::runner::{Eval, SideEffect};

use foldhash::fast::RandomState;
use hashbrown::HashMap;

use crate::lang::data::{arena::Arena, value::flat::Value};

use crate::lang::il::ast::{Id, Typ};

use super::{BuiltinError, fresh, ints, lists, maps, nats, numerics, sets, texts};

// == Extensibility point: extra or override builtins per interface

/// A builtin body: arena, type arguments, values in; a value out.
pub type BuiltinImpl = Box<dyn FnMut(&mut Arena, &[Typ], &[Value]) -> Result<Value, BuiltinError>>;

// == Builtin registry

/// The builtin table of one interface.
pub struct Builtins {
    /// Entries by the specification's builtin name.
    funcs: HashMap<String, BuiltinImpl, RandomState>,
}

impl Default for Builtins {
    fn default() -> Self {
        Self::new()
    }
}

impl Builtins {
    /// The standard builtins alone.
    pub fn new() -> Self {
        Self::with_extensions([])
    }

    /// The standard builtins plus `entries`,
    /// which override by name and count as pure.
    pub fn with_extensions<const N: usize>(entries: [(&str, BuiltinImpl); N]) -> Self {
        let entries_std: [(String, BuiltinImpl); _] = [
            // Nats
            ("sum_nat".to_owned(), Box::new(nats::sum_nat)),
            ("max_nat".to_owned(), Box::new(nats::max_nat)),
            ("min_nat".to_owned(), Box::new(nats::min_nat)),
            // Ints
            ("sum_int".to_owned(), Box::new(ints::sum_int)),
            ("max_int".to_owned(), Box::new(ints::max_int)),
            ("min_int".to_owned(), Box::new(ints::min_int)),
            // Texts
            ("text_to_int".to_owned(), Box::new(texts::text_to_int)),
            ("int_to_text".to_owned(), Box::new(texts::int_to_text)),
            ("split_text".to_owned(), Box::new(texts::split_text)),
            ("strip_prefix".to_owned(), Box::new(texts::strip_prefix)),
            ("strip_suffix".to_owned(), Box::new(texts::strip_suffix)),
            ("strip_all_whitespace".to_owned(), Box::new(texts::strip_all_whitespace)),
            // Lists
            ("rev_".to_owned(), Box::new(lists::rev_)),
            ("concat_".to_owned(), Box::new(lists::concat_)),
            ("distinct_".to_owned(), Box::new(lists::distinct_)),
            ("partition_".to_owned(), Box::new(lists::partition_)),
            ("assoc_".to_owned(), Box::new(lists::assoc_)),
            ("sort_".to_owned(), Box::new(lists::sort_)),
            ("transpose_".to_owned(), Box::new(lists::transpose_)),
            // Sets
            ("intersect_set".to_owned(), Box::new(sets::intersect_set)),
            ("union_set".to_owned(), Box::new(sets::union_set)),
            ("unions_set".to_owned(), Box::new(sets::unions_set)),
            ("diff_set".to_owned(), Box::new(sets::diff_set)),
            ("sub_set".to_owned(), Box::new(sets::sub_set)),
            ("eq_set".to_owned(), Box::new(sets::eq_set)),
            // Maps
            ("find_map".to_owned(), Box::new(maps::find_map)),
            ("find_maps".to_owned(), Box::new(maps::find_maps)),
            ("add_map".to_owned(), Box::new(maps::add_map)),
            ("adds_map".to_owned(), Box::new(maps::adds_map)),
            ("update_map".to_owned(), Box::new(maps::update_map)),
            // Fresh type id
            ("fresh_typeId".to_owned(), Box::new(fresh::fresh_type_id)),
            // Numerics
            ("shl".to_owned(), Box::new(numerics::shl)),
            ("shr".to_owned(), Box::new(numerics::shr)),
            ("shr_arith".to_owned(), Box::new(numerics::shr_arith)),
            ("pow2".to_owned(), Box::new(numerics::pow2)),
            ("bitstr_to_int".to_owned(), Box::new(numerics::bitstr_to_int)),
            ("int_to_bitstr".to_owned(), Box::new(numerics::int_to_bitstr)),
            ("bits_to_int_unsigned".to_owned(), Box::new(numerics::bits_to_int_unsigned)),
            ("bits_to_int_signed".to_owned(), Box::new(numerics::bits_to_int_signed)),
            ("int_to_bits_unsigned".to_owned(), Box::new(numerics::int_to_bits_unsigned)),
            ("int_to_bits_signed".to_owned(), Box::new(numerics::int_to_bits_signed)),
            ("bneg".to_owned(), Box::new(numerics::bneg)),
            ("band".to_owned(), Box::new(numerics::band)),
            ("bxor".to_owned(), Box::new(numerics::bxor)),
            ("bor".to_owned(), Box::new(numerics::bor)),
            ("bitacc".to_owned(), Box::new(numerics::bitacc)),
            ("bitacc_replace".to_owned(), Box::new(numerics::bitacc_replace)),
        ];
        let mut funcs: HashMap<_, _, RandomState> = entries_std.into_iter().collect();
        // Extensions merge last so an interface can override standard entries
        for (name, builtin_impl) in entries {
            funcs.insert(name.to_owned(), builtin_impl);
        }
        Self { funcs }
    }

    // - Calls

    /// Calls a builtin; only a failed call counts as impure.
    pub fn invoke(
        &mut self,
        arena: &mut Arena,
        id: &Id,
        targs: &[Typ],
        values: &[Value],
    ) -> Eval<Value, BuiltinError> {
        // Unknown host failures retain the conservative impure classification
        let Some(builtin_impl) = self.funcs.get_mut(id.node.as_ref()) else {
            return Eval::new(
                Err(BuiltinError::implementation_missing(&id.node)),
                SideEffect::Impure,
            );
        };
        // Failures stay uncached
        let result = builtin_impl(arena, targs, values);
        let effect = if result.is_err() { SideEffect::Impure } else { SideEffect::Pure };
        Eval::new(result, effect)
    }
}
