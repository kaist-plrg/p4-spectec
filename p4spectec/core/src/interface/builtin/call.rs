//! Dispatch of specification builtin calls to their Rust implementations
//!
//! Construction installs the standard entries in specification order
//! and then applies interface-specific overrides.
//! Invocation resolves one qualified name and calls its implementation;
//! for example, `Stdlib.sum_nat` dispatches to `nats::sum_nat`,
//! while `fresh_typeId` advances state owned by its builtin entry
//! and is therefore marked impure, so its results are never cached.

use crate::runner::{Eval, SideEffect};

use foldhash::fast::RandomState;
use hashbrown::HashMap;

use crate::lang::data::{arena::Arena, value::flat::Value};

use crate::lang::{
    il::ast::{QId, Typ},
    traits::print::Print,
};

use super::{BuiltinError, fresh, ints, lists, maps, nats, numerics, sets, texts};

// == Extensibility point: extra or override builtins per interface

/// A builtin body: arena, type arguments, values in; a value out.
pub type BuiltinImpl = Box<dyn FnMut(&mut Arena, &[Typ], &[Value]) -> Result<Value, BuiltinError>>;

/// A builtin whose successful result may be memoized.
type PureBuiltin = BuiltinImpl;

/// A builtin body and the factory that recreates its initial state.
struct ImpureBuiltin {
    builtin_impl: BuiltinImpl,
    make: fn() -> BuiltinImpl,
}

impl ImpureBuiltin {
    /// Creates a builtin and retains its factory for resets.
    fn new(make: fn() -> BuiltinImpl) -> Self {
        Self { builtin_impl: make(), make }
    }
}

/// A registered builtin and whether calling it has effects.
enum BuiltinEntry {
    /// No effects; the interpreter may memoize the result.
    Pure(PureBuiltin),
    /// Has effects; every call runs.
    Impure(ImpureBuiltin),
}

// == Builtin registry

/// The builtin table of one interface.
pub struct Builtins {
    /// Entries by the qualified name of the builtin, like `Stdlib.sum_nat`.
    funcs: HashMap<String, BuiltinEntry, RandomState>,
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
        let mut funcs: HashMap<_, _, RandomState> = [
            // Nats
            ("Stdlib.sum_nat".to_owned(), BuiltinEntry::Pure(Box::new(nats::sum_nat))),
            ("Stdlib.max_nat".to_owned(), BuiltinEntry::Pure(Box::new(nats::max_nat))),
            ("Stdlib.min_nat".to_owned(), BuiltinEntry::Pure(Box::new(nats::min_nat))),
            // Ints
            ("Stdlib.sum_int".to_owned(), BuiltinEntry::Pure(Box::new(ints::sum_int))),
            ("Stdlib.max_int".to_owned(), BuiltinEntry::Pure(Box::new(ints::max_int))),
            ("Stdlib.min_int".to_owned(), BuiltinEntry::Pure(Box::new(ints::min_int))),
            // Texts
            ("Stdlib.text_to_int".to_owned(), BuiltinEntry::Pure(Box::new(texts::text_to_int))),
            ("Stdlib.int_to_text".to_owned(), BuiltinEntry::Pure(Box::new(texts::int_to_text))),
            ("Stdlib.split_text".to_owned(), BuiltinEntry::Pure(Box::new(texts::split_text))),
            ("Stdlib.strip_prefix".to_owned(), BuiltinEntry::Pure(Box::new(texts::strip_prefix))),
            ("Stdlib.strip_suffix".to_owned(), BuiltinEntry::Pure(Box::new(texts::strip_suffix))),
            (
                "Stdlib.strip_all_whitespace".to_owned(),
                BuiltinEntry::Pure(Box::new(texts::strip_all_whitespace)),
            ),
            // Lists
            ("Stdlib.rev_".to_owned(), BuiltinEntry::Pure(Box::new(lists::rev_))),
            ("Stdlib.concat_".to_owned(), BuiltinEntry::Pure(Box::new(lists::concat_))),
            ("Stdlib.distinct_".to_owned(), BuiltinEntry::Pure(Box::new(lists::distinct_))),
            ("Stdlib.partition_".to_owned(), BuiltinEntry::Pure(Box::new(lists::partition_))),
            ("Stdlib.assoc_".to_owned(), BuiltinEntry::Pure(Box::new(lists::assoc_))),
            ("Stdlib.sort_".to_owned(), BuiltinEntry::Pure(Box::new(lists::sort_))),
            ("Stdlib.transpose_".to_owned(), BuiltinEntry::Pure(Box::new(lists::transpose_))),
            // Sets
            ("Stdlib.intersect_set".to_owned(), BuiltinEntry::Pure(Box::new(sets::intersect_set))),
            ("Stdlib.union_set".to_owned(), BuiltinEntry::Pure(Box::new(sets::union_set))),
            ("Stdlib.unions_set".to_owned(), BuiltinEntry::Pure(Box::new(sets::unions_set))),
            ("Stdlib.diff_set".to_owned(), BuiltinEntry::Pure(Box::new(sets::diff_set))),
            ("Stdlib.sub_set".to_owned(), BuiltinEntry::Pure(Box::new(sets::sub_set))),
            ("Stdlib.eq_set".to_owned(), BuiltinEntry::Pure(Box::new(sets::eq_set))),
            // Maps
            ("Stdlib.find_map".to_owned(), BuiltinEntry::Pure(Box::new(maps::find_map))),
            ("Stdlib.find_maps".to_owned(), BuiltinEntry::Pure(Box::new(maps::find_maps))),
            ("Stdlib.add_map".to_owned(), BuiltinEntry::Pure(Box::new(maps::add_map))),
            ("Stdlib.adds_map".to_owned(), BuiltinEntry::Pure(Box::new(maps::adds_map))),
            ("Stdlib.update_map".to_owned(), BuiltinEntry::Pure(Box::new(maps::update_map))),
            // Fresh type id
            ("IR.fresh_typeId".to_owned(), BuiltinEntry::Impure(ImpureBuiltin::new(fresh::make))),
            // Numerics
            ("Ops.Value.shl".to_owned(), BuiltinEntry::Pure(Box::new(numerics::shl))),
            ("Ops.Value.shr".to_owned(), BuiltinEntry::Pure(Box::new(numerics::shr))),
            ("Ops.Value.shr_arith".to_owned(), BuiltinEntry::Pure(Box::new(numerics::shr_arith))),
            ("Ops.Value.pow2".to_owned(), BuiltinEntry::Pure(Box::new(numerics::pow2))),
            (
                "Ops.Value.bitstr_to_int".to_owned(),
                BuiltinEntry::Pure(Box::new(numerics::bitstr_to_int)),
            ),
            (
                "Ops.Value.int_to_bitstr".to_owned(),
                BuiltinEntry::Pure(Box::new(numerics::int_to_bitstr)),
            ),
            (
                "Ops.Value.bits_to_int_unsigned".to_owned(),
                BuiltinEntry::Pure(Box::new(numerics::bits_to_int_unsigned)),
            ),
            (
                "Ops.Value.bits_to_int_signed".to_owned(),
                BuiltinEntry::Pure(Box::new(numerics::bits_to_int_signed)),
            ),
            (
                "Ops.Value.int_to_bits_unsigned".to_owned(),
                BuiltinEntry::Pure(Box::new(numerics::int_to_bits_unsigned)),
            ),
            (
                "Ops.Value.int_to_bits_signed".to_owned(),
                BuiltinEntry::Pure(Box::new(numerics::int_to_bits_signed)),
            ),
            ("Ops.Value.bneg".to_owned(), BuiltinEntry::Pure(Box::new(numerics::bneg))),
            ("Ops.Value.band".to_owned(), BuiltinEntry::Pure(Box::new(numerics::band))),
            ("Ops.Value.bxor".to_owned(), BuiltinEntry::Pure(Box::new(numerics::bxor))),
            ("Ops.Value.bor".to_owned(), BuiltinEntry::Pure(Box::new(numerics::bor))),
            ("Ops.Value.bitacc".to_owned(), BuiltinEntry::Pure(Box::new(numerics::bitacc))),
            (
                "Ops.Value.bitacc_replace".to_owned(),
                BuiltinEntry::Pure(Box::new(numerics::bitacc_replace)),
            ),
        ]
        .into_iter()
        .collect();
        // Extensions merge last so an interface can override standard entries
        for (name, builtin_impl) in entries {
            funcs.insert(name.to_owned(), BuiltinEntry::Pure(builtin_impl));
        }
        Self { funcs }
    }

    // - Initialization

    /// Resets builtin state between programs.
    pub fn init(&mut self) {
        for entry in self.funcs.values_mut() {
            // Pure entries have no program-owned state to reset
            if let BuiltinEntry::Impure(builtin) = entry {
                builtin.builtin_impl = (builtin.make)();
            }
        }
    }

    // - Calls

    /// Calls a builtin and retains effects on both success and failure.
    pub fn invoke(
        &mut self,
        arena: &mut Arena,
        id: &QId,
        targs: &[Typ],
        values: &[Value],
    ) -> Eval<Value, BuiltinError> {
        // Unknown host failures retain the conservative impure classification
        let name = id.to_string();
        let Some(entry) = self.funcs.get_mut(&name) else {
            return Eval::new(Err(BuiltinError::implementation_missing(&name)), SideEffect::Impure);
        };
        // Impure builtins remain impure even when their operation fails
        let (result, effect) = match entry {
            BuiltinEntry::Pure(builtin_impl) => {
                let result = builtin_impl(arena, targs, values);
                let effect = if result.is_err() { SideEffect::Impure } else { SideEffect::Pure };
                (result, effect)
            }
            BuiltinEntry::Impure(builtin) => {
                ((builtin.builtin_impl)(arena, targs, values), SideEffect::Impure)
            }
        };
        Eval::new(result, effect)
    }
}
