//! Module names
//!
//! A `ModId` is a dotted module name such as `Typing.Cast`,
//! interned once per process like `FileId`, so it is `Copy`.

use std::{
    cmp::Ordering,
    collections::HashMap,
    fmt,
    sync::{Mutex, OnceLock, PoisonError},
};

use crate::lang::{
    common::{
        Id,
        source::{Phrase, Span},
    },
    traits::print::{Print, Printer},
};

/// A module name, interned once per process.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct ModId(u32);

/// Interned names in id order, and the id of each name.
#[derive(Default)]
struct ModInterner {
    items: Vec<&'static str>,
    table: HashMap<&'static str, ModId>,
}

/// The process-wide module interner, starting empty.
fn mod_interner() -> &'static Mutex<ModInterner> {
    static MODS: OnceLock<Mutex<ModInterner>> = OnceLock::new();
    MODS.get_or_init(Mutex::default)
}

impl ModId {
    /// Interns a dotted module name; the same name always yields the same id.
    pub fn intern(name: &str) -> Self {
        let mut interner = mod_interner()
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        if let Some(module) = interner.table.get(name) {
            return *module;
        }
        // Names live as long as the process, so they are handed out as static strs
        let name: &'static str = Box::leak(name.into());
        let module = ModId(u32::try_from(interner.items.len()).expect("fewer than 2^32 modules"));
        interner.items.push(name);
        interner.table.insert(name, module);
        module
    }

    /// Interns a module written as segments, `Typing` and `Cast` as `Typing.Cast`,
    /// spanning all of them.
    pub fn intern_segments(segments: &[Id]) -> Phrase<ModId> {
        let name = segments
            .iter()
            .map(|segment| &*segment.node)
            .collect::<Vec<_>>()
            .join(".");
        let span = Span::over_iter(segments.iter().map(|segment| segment.span));
        crate::phrase!(node: ModId::intern(&name), span: span)
    }

    /// Returns the interned name.
    pub fn name(self) -> &'static str {
        let interner = mod_interner()
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        interner.items[self.0 as usize]
    }
}

impl Print for ModId {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        printer.write(self.name())
    }
}

impl PartialOrd for ModId {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

/// Orders by name, not by intern order, so module-keyed maps iterate alphabetically.
impl Ord for ModId {
    fn cmp(&self, other: &Self) -> Ordering {
        // Equal ids skip the interner lock
        if self == other { Ordering::Equal } else { self.name().cmp(other.name()) }
    }
}
