//! Text rendering shared across language stages
//!
//! `Print::print` writes to a `Printer`, which tracks indentation
//! and whether qualified names keep their module path;
//! `to_string` renders into a fresh string.

use std::fmt;

use crate::lang::common::{ModId, QRef, VarRef, ds::set::IdSet};

// == Printing

/// Renders syntax through a shared printer.
pub trait Print {
    /// Writes this value using the current printer context.
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result;

    /// Renders this value using the default printer context.
    fn to_string(&self) -> String {
        self.to_string_as(Names::Qualified)
    }

    /// Renders this value with qualified names written as `names`.
    fn to_string_as(&self, names: Names) -> String {
        let mut output = String::new();
        Printer::new(&mut output)
            .with_names(names, |printer| self.print(printer))
            .expect("writing to a String cannot fail");
        output
    }
}

// - Borrowed values

impl<T: Print + ?Sized> Print for &T {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        (**self).print(printer)
    }
}

// - Literal text

impl Print for str {
    fn print(&self, printer: &mut Printer<'_>) -> fmt::Result {
        printer.write(self)
    }
}

// - Printer

/// How a printer writes qualified names.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Names {
    /// With their module path, as IR dumps show them: `Typing.Program_ok`.
    Qualified,
    /// Without it, as variable names take them: `Program_ok`.
    Bare,
    /// Without it only inside this module, as the documents show them.
    Relative(ModId),
}

/// Maintains output and layout state while rendering syntax.
pub struct Printer<'a> {
    /// Where text goes.
    output: &'a mut dyn fmt::Write,
    /// Current indentation depth, two spaces per level.
    level: usize,
    /// How qualified names are written.
    names: Names,
    /// Variable bases that keep their module under `Names::Relative`.
    bases_qualified: IdSet,
}

impl<'a> Printer<'a> {
    /// Creates a printer at the outermost indentation level.
    pub fn new(output: &'a mut dyn fmt::Write) -> Self {
        Self { output, level: 0, names: Names::Qualified, bases_qualified: IdSet::new() }
    }

    /// Returns how qualified names are written.
    pub fn names(&self) -> Names {
        self.names
    }

    /// Writes text without changing layout state.
    pub fn write(&mut self, text: &str) -> fmt::Result {
        self.output.write_str(text)
    }

    /// Writes formatted arguments without changing layout state.
    pub fn write_fmt(&mut self, args: fmt::Arguments<'_>) -> fmt::Result {
        self.output.write_fmt(args)
    }

    /// Starts a line at the current indentation level.
    pub fn newline(&mut self) -> fmt::Result {
        self.output.write_char('\n')?;
        self.output.write_str(&"  ".repeat(self.level))
    }

    /// Renders a nested value one indentation level deeper.
    pub fn indented(&mut self, print: impl FnOnce(&mut Self) -> fmt::Result) -> fmt::Result {
        self.level += 1;
        let result = print(self);
        self.level -= 1;
        result
    }

    /// Renders a nested value with qualified names written as `names`.
    pub fn with_names(
        &mut self,
        names: Names,
        print: impl FnOnce(&mut Self) -> fmt::Result,
    ) -> fmt::Result {
        let names_outer = std::mem::replace(&mut self.names, names);
        let result = print(self);
        self.names = names_outer;
        result
    }

    /// Renders a nested value qualifying the variables of `bases`.
    pub fn with_bases_qualified(
        &mut self,
        bases: IdSet,
        print: impl FnOnce(&mut Self) -> fmt::Result,
    ) -> fmt::Result {
        let bases_outer = std::mem::replace(&mut self.bases_qualified, bases);
        let result = print(self);
        self.bases_qualified = bases_outer;
        result
    }

    /// Writes a variable; documents add its module only to a qualified base.
    pub fn var(&mut self, var: &VarRef) -> fmt::Result {
        match (self.names, var) {
            (Names::Relative(_), QRef::Global(qid)) => {
                if self.bases_qualified.contains(&qid.id.strip_suffix()) {
                    write!(self, "{}#", qid.module)?;
                }
                qid.id.print(self)
            }
            _ => var.print(self),
        }
    }

    /// Renders items separated by `sep`
    pub fn separated<T: Print>(&mut self, items: &[T], sep: &str) -> fmt::Result {
        for (index, item) in items.iter().enumerate() {
            if index != 0 {
                self.write(sep)?;
            }
            item.print(self)?;
        }
        Ok(())
    }
}

// - Output

impl fmt::Write for Printer<'_> {
    fn write_str(&mut self, text: &str) -> fmt::Result {
        self.output.write_str(text)
    }
}
