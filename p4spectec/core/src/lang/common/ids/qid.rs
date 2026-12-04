//! Qualified identifiers
//!
//! A `QId` names a global definition by its module and bare id:
//! `Typing.Cast` and `cast` print as `Typing.Cast.cast`.
//! Module names are interned once per process, so `ModId` is `Copy`.
//! A reference that may also name a local binder holds a `QRef`.

use std::{
    cmp::Ordering,
    collections::HashMap,
    fmt,
    sync::{Mutex, OnceLock, PoisonError},
};

use crate::lang::traits::{
    cmp::SyntaxCmp,
    eq::SyntaxEq,
    print::{Names, Print, Printer},
};

use super::{id::Id, modpath::ModPath};

use crate::lang::common::source::Span;

// == Modules

/// A module name, interned once per process.
///
/// Ids order by name, so maps keyed by module iterate alphabetically;
/// id 0 is the empty name, before any module header.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Hash)]
pub struct ModId(u32);

/// Interned names in id order, and the id of each name.
struct ModInterner {
    items: Vec<&'static str>,
    table: HashMap<&'static str, ModId>,
}

/// The process-wide module interner, starting with the empty name.
fn mod_interner() -> &'static Mutex<ModInterner> {
    static MODS: OnceLock<Mutex<ModInterner>> = OnceLock::new();
    MODS.get_or_init(|| {
        let items = vec![""];
        let table = HashMap::from([("", ModId(0))]);
        Mutex::new(ModInterner { items, table })
    })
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

    /// Interns the module a path names.
    pub fn from_path(path: &ModPath) -> Self {
        Self::intern(&path.to_string())
    }

    /// Returns the interned name.
    pub fn name(self) -> &'static str {
        let interner = mod_interner()
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        interner.items[self.0 as usize]
    }
}

impl PartialOrd for ModId {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for ModId {
    fn cmp(&self, other: &Self) -> Ordering {
        if self == other { Ordering::Equal } else { self.name().cmp(other.name()) }
    }
}

impl fmt::Display for ModId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.name())
    }
}

impl Print for ModId {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        printer.write(self.name())
    }
}

// == Qualified identifiers

/// A global definition's name: its module and its id there.
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct QId {
    /// The module that declares the definition.
    pub module: ModId,
    /// The id as declared, with the span of the reference.
    pub id: Id,
}

impl QId {
    /// Pairs a module with an id.
    pub fn new(module: ModId, id: Id) -> Self {
        Self { module, id }
    }

    /// Splits a dotted name at its last `.`; a name without one has no module.
    ///
    /// `Typing.Cast.cast` names `cast` in `Typing.Cast`.
    pub fn parse(text: &str) -> Option<Self> {
        let (text_module, text_id) = text.rsplit_once('.')?;
        let id = crate::phrase!(node: text_id.into(), span: Span::default());
        Some(Self::new(ModId::intern(text_module), id))
    }
}

impl Print for QId {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        match printer.names() {
            Names::Relative(module) if module != self.module => {
                write!(printer, "{}.{}", self.module, self.id.node)
            }
            Names::Qualified => write!(printer, "{}.{}", self.module, self.id.node),
            Names::Bare | Names::Relative(_) => self.id.print(printer),
        }
    }
}

impl SyntaxEq for QId {
    fn syntax_eq(&self, other: &Self) -> bool {
        self.module == other.module && self.id.syntax_eq(&other.id)
    }
}

impl SyntaxCmp for QId {
    fn syntax_cmp(&self, other: &Self) -> Ordering {
        self.module
            .cmp(&other.module)
            .then_with(|| self.id.syntax_cmp(&other.id))
    }
}

// == References

/// A reference that names a global definition or a local binder.
///
/// Function and type references take this form,
/// since parameters bind functions and type parameters bind types.
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum QRef {
    /// A definition in some module.
    Global(QId),
    /// A parameter or type parameter in scope.
    Local(Id),
}

/// A function reference: a global function or a function parameter.
pub type FuncRef = QRef;

/// A type reference: a global type or a type parameter.
pub type TypRef = QRef;

impl QRef {
    /// Returns the bare id, without the module.
    pub fn id(&self) -> &Id {
        match self {
            QRef::Global(qid) => &qid.id,
            QRef::Local(id) => id,
        }
    }
}

impl AsRef<Id> for QRef {
    fn as_ref(&self) -> &Id {
        self.id()
    }
}

impl Print for QRef {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        match self {
            QRef::Global(qid) => qid.print(printer),
            QRef::Local(id) => id.print(printer),
        }
    }
}

impl SyntaxEq for QRef {
    fn syntax_eq(&self, other: &Self) -> bool {
        match (self, other) {
            (QRef::Global(qid_l), QRef::Global(qid_r)) => qid_l.syntax_eq(qid_r),
            (QRef::Local(id_l), QRef::Local(id_r)) => id_l.syntax_eq(id_r),
            _ => false,
        }
    }
}

impl SyntaxCmp for QRef {
    fn syntax_cmp(&self, other: &Self) -> Ordering {
        match (self, other) {
            (QRef::Global(qid_l), QRef::Global(qid_r)) => qid_l.syntax_cmp(qid_r),
            (QRef::Local(id_l), QRef::Local(id_r)) => id_l.syntax_cmp(id_r),
            // Globals sort before locals
            (QRef::Global(_), QRef::Local(_)) => Ordering::Less,
            (QRef::Local(_), QRef::Global(_)) => Ordering::Greater,
        }
    }
}
