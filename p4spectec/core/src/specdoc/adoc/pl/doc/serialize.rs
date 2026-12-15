//! Serialization of AsciiDoc prose, code spans, and document blocks
//!
//! ```text
//! Code(Seq([Token("a "), Link(Direct("f"), Token("b"))]))
//! -> ``a`` xref:#f[``b``]
//!
//! Link(Direct("t"), Text("a[b]"))
//! -> <<t,a[b]>>
//! ```

use std::collections::BTreeSet;

use crate::lang::{common::source::Span, traits::print::Print};

use crate::diagnostic::{Diagnostic, Report};

use crate::specdoc::{
    adoc::error,
    anchor::{AnchorContext, Presentation},
};

use super::doc::{Block, Code, Item, ItemKind, Link, Prose, Role, Subject, Table};

// == Markup

// - Monospace
//
//   "a b"             -> [.spectec-code]``a`` [.spectec-code]``b``
//   "a  b"            -> [.spectec-code]``a``  [.spectec-code]``b``
//   "\"a b\""         -> [.spectec-code]``"a`` [.spectec-code]``b"``
//   "a \"b\" \"c\""   -> [.spectec-code]``a`` [.spectec-code]``{quot}b{quot}`` [.spectec-code]``{quot}c{quot}``

// - Roles
//
//   adoc_role(Metavar, "n~max~")   -> [.spectec-metavar]##n~max~##

/// Tags text with a role inside a code span.
fn adoc_role(role: Role, text: &str) -> String {
    format!("[.{}]##{text}##", role.name())
}

/// Formats each nonempty word separately so code can wrap at spaces.
/// The `spectec-code` role styles prose code apart from P4 code.
fn adoc_mono_chopped(text: &str) -> String {
    // Quotes spanning several phrases could start AsciiDoc quotation markup
    let text_escaped =
        if text.matches('"').count() > 2 { text.replace('"', "{quot}") } else { text.to_owned() };
    let texts_word: Vec<String> = text_escaped
        .split(' ')
        .map(|text_word| match text_word {
            "" => String::new(),
            _ => format!("[.{}]``{text_word}``", Role::Code.name()),
        })
        .collect();
    texts_word.join(" ")
}

// - List markers
//
//   adoc_ordered_bullet(0)     -> ". "
//   adoc_ordered_bullet(2)     -> "  ... "
//   adoc_unordered_bullet(1)   -> " ** "

/// Returns an ordered-list marker at the requested nesting level.
pub(in crate::specdoc::adoc::pl) fn adoc_ordered_bullet(level: usize) -> String {
    let indent = " ".repeat(level);
    let marker = ".".repeat(level + 1);
    format!("{indent}{marker} ")
}

/// Returns an unordered-list marker at the requested nesting level.
pub(in crate::specdoc::adoc::pl) fn adoc_unordered_bullet(level: usize) -> String {
    let indent = " ".repeat(level);
    let marker = "*".repeat(level + 1);
    format!("{indent}{marker} ")
}

// == Anchor resolution
//
//   Subject(Function(Cast#f))   -> anchor_ctx.func(Prose, "Cast#f")
//   Subject(Type(IR#typeIR))    -> Some("IR.typeIR")
//   Direct("t")                 -> Some("t")

impl Link {
    fn target(&self, anchor_ctx: &AnchorContext<'_>) -> Option<String> {
        match self {
            Link::Direct(id) => Some(id.node.to_string()),
            Link::Subject(Subject::Type(qid)) => Some(anchor_ctx.typ(&qid.to_string())),
            Link::Subject(Subject::Function(qid)) => {
                anchor_ctx.func(Presentation::Prose, &qid.to_string())
            }
            Link::Subject(Subject::Relation(qid)) => {
                anchor_ctx.rel(Presentation::Prose, &qid.to_string())
            }
        }
    }
}

// == Serialization

/// Selects whether serialized code receives monospace markup.
#[derive(Clone, Copy)]
enum CodeStyle {
    /// Wraps each word in monospace markup, as in inline prose.
    Mono,
    /// Emits code text as is, as in link labels and table cells.
    Plain,
}

impl CodeStyle {
    fn render(self, text: &str) -> String {
        match self {
            Self::Mono => adoc_mono_chopped(text),
            Self::Plain => text.to_owned(),
        }
    }
}

/// Per-serialization anchors and warnings.
struct Serializer<'ctx, 'a> {
    anchor_ctx: &'ctx AnchorContext<'a>,
    warnings: &'ctx mut Vec<Report>,
    warned: BTreeSet<String>,
}

impl<'ctx, 'a> Serializer<'ctx, 'a> {
    fn new(anchor_ctx: &'ctx AnchorContext<'a>, warnings: &'ctx mut Vec<Report>) -> Self {
        Serializer { anchor_ctx, warnings, warned: BTreeSet::new() }
    }

    // - Cross-references
    //
    //   adoc_link(link, "A.t", "x")           -> xref:#A.t[x]
    //   adoc_link(link, "A.t", "a[b] < c")    -> <<A.t,a[b] < c>>
    //   adoc_link(link, "A.t", "a<b>")        -> xref:#A.t[a<b>]
    //   adoc_link(link, "A.t", "a[b] +>>+")   -> <<A.t,a[b] +>>+>>
    //   adoc_link(link, "A.t", "a[b] >> c")   -> a[b] >> c, with a warning

    /// Chooses cross-reference delimiters that do not collide with the label.
    ///
    /// The `#` keeps a dotted target like `A.t` from naming another document.
    fn adoc_link(&mut self, link: &Link, target: &str, text: &str) -> String {
        // Passthroughs such as `+>>+` are hidden from the cross-reference parser
        let text_parsed: String = text.split('+').step_by(2).collect();
        // Brackets require the alternate cross-reference syntax
        if !text.contains(['[', ']']) {
            format!("xref:#{target}[{text}]")
        } else if !text_parsed.contains(">>") && !text_parsed.ends_with('>') {
            format!("<<{target},{text}>>")
        } else {
            // Neither delimiter can represent this label
            self.warnings
                .push(error::link_text_invalid(link, text).into());
            text.to_owned()
        }
    }

    // - Warnings
    //
    //   Link(Direct("a"), Link(Direct("b"), Text("x")))
    //   -> xref:#A.a[x], warning that "b" is dropped inside "a"
    //
    //   Link(Direct(""), Text("x"))
    //   -> xref:[x], warning about the empty target

    fn warn(&mut self, diagnostic: Diagnostic) {
        if self.warned.insert(diagnostic.message.clone()) {
            self.warnings.push(diagnostic.into());
        }
    }

    fn warn_empty_target(&mut self, lint: bool, link: &Link, target: &str) {
        if lint && target.is_empty() {
            self.warn(error::link_target_empty(link));
        }
    }

    fn warn_nested(&mut self, lint: bool, link_outer: &Link, link_inner: &Link) {
        if lint {
            self.warn(error::link_nested(link_outer, link_inner));
        }
    }

    // - Code
    //
    //   Seq([Token("a "), Link(Direct("f"), Token("b")), Token(" c")]) in Mono
    //   -> ``a`` xref:#A.f[``b``] ``c``
    //
    //   Seq([Link(Direct("f"), Token("a")), Link(Direct("f"), Token("b"))])
    //   -> xref:#A.f[``a``]xref:#A.f[``b``]

    /// Collects adjacent tokens while serializing each resolved link separately.
    fn collect_code(
        &mut self,
        link_ctx: Option<&Link>,
        lint: bool,
        style: CodeStyle,
        code: &Code,
        text_pending: &mut String,
        text: &mut String,
    ) {
        match code {
            Code::Token(text_token) => text_pending.push_str(text_token),
            Code::Role(role, text_role) => text_pending.push_str(&adoc_role(*role, text_role)),
            Code::Link(link, code_inner) => {
                // Unresolved and suppressed links leave the token run intact
                let Some(text_link) = self.ser_link_code(link_ctx, lint, style, link, code_inner)
                else {
                    self.collect_code(link_ctx, lint, style, code_inner, text_pending, text);
                    return;
                };
                // Empty links emit no markup and cannot split adjacent tokens
                if !text_link.is_empty() {
                    text.push_str(&style.render(text_pending));
                    text_pending.clear();
                    text.push_str(&text_link);
                }
            }
            Code::Seq(codes) => {
                // Sequence boundaries do not split adjacent tokens
                for code in codes {
                    self.collect_code(link_ctx, lint, style, code, text_pending, text);
                }
            }
            Code::Empty => {}
        }
    }

    /// Collects a link's body as text, diagnosing resolved nested references.
    fn collect_code_text(&mut self, link_outer: &Link, lint: bool, code: &Code, text: &mut String) {
        match code {
            Code::Token(text_token) => text.push_str(text_token),
            Code::Role(role, text_role) => text.push_str(&adoc_role(*role, text_role)),
            Code::Link(link, code_inner) => {
                // Only resolved references conflict with the enclosing link
                if let Some(target) = link.target(self.anchor_ctx) {
                    self.warn_empty_target(lint, link, &target);
                    self.warn_nested(lint, link_outer, link);
                }
                self.collect_code_text(link_outer, lint, code_inner, text);
            }
            Code::Seq(codes) => {
                // Format only after the full link body has been collected
                for code in codes {
                    self.collect_code_text(link_outer, lint, code, text);
                }
            }
            Code::Empty => {}
        }
    }

    /// Serializes one resolved link, or leaves its body in the enclosing token run.
    fn ser_link_code(
        &mut self,
        link_ctx: Option<&Link>,
        lint: bool,
        style: CodeStyle,
        link: &Link,
        code_inner: &Code,
    ) -> Option<String> {
        // Unresolved subjects keep their bodies without creating a boundary
        let target = link.target(self.anchor_ctx)?;
        self.warn_empty_target(lint, link, &target);
        // An outer link suppresses this reference while retaining its body
        if let Some(link_outer) = link_ctx {
            self.warn_nested(lint, link_outer, link);
            return None;
        }
        // Preserve the empty-body warning even when no tokens will be emitted
        if lint && code_inner.is_empty() {
            self.warn(error::link_body_empty(link));
        }
        let mut text = String::new();
        self.collect_code_text(link, lint, code_inner, &mut text);
        if text.is_empty() {
            return Some(text);
        }
        // Choose delimiters with the original link and its complete display text
        let text = style.render(&text);
        Some(self.adoc_link(link, &target, &text))
    }

    /// Serializes token runs and individual links with the selected code style.
    fn ser_code(
        &mut self,
        link_ctx: Option<&Link>,
        lint: bool,
        style: CodeStyle,
        code: &Code,
    ) -> String {
        let mut text = String::new();
        let mut text_pending = String::new();
        self.collect_code(link_ctx, lint, style, code, &mut text_pending, &mut text);
        text.push_str(&style.render(&text_pending));
        text
    }

    // - Prose
    //
    //   Seq([Text("the "), Code(Token("x"))])   -> the ``x``
    //   Code(Token("x y"))                      -> «``x`` ``y``»
    //   PlainCode(Token("x y"))                 -> x y

    /// Serializes inline prose with the enclosing cross-reference context.
    fn ser_prose(&mut self, link_ctx: Option<&Link>, lint: bool, prose: &Prose) -> String {
        match prose {
            Prose::Text(text) => Serializer::ser_text_prose(text),
            Prose::Code(code) => {
                // Brackets delimit a code phrase of several words from the prose
                let text_code = self.ser_code(link_ctx, lint, CodeStyle::Mono, code);
                if text_code.trim().contains(' ') {
                    format!("\u{ab}{text_code}\u{bb}")
                } else {
                    text_code
                }
            }
            Prose::PlainCode(code) => self.ser_code(link_ctx, lint, CodeStyle::Plain, code),
            Prose::Link(link, prose_inner) => {
                self.ser_link_prose(link_ctx, lint, link, prose_inner)
            }
            Prose::HintName(link, name) => self.ser_hint_name_prose(link_ctx, link, name),
            Prose::Seq(proses) => self.ser_seq_prose(link_ctx, lint, proses),
            Prose::Empty => Serializer::ser_empty_prose(),
        }
    }

    // - Text prose
    //
    //   Text("a *b*")   -> a *b*

    fn ser_text_prose(text: &str) -> String {
        text.to_owned()
    }

    // - Linked prose
    //
    //   Link(Direct("t"), Text("x"))                             -> xref:#A.t[x]
    //   Link(Direct("t"), Text("a[b]"))                          -> <<t,a[b]>>
    //   Link(Direct("a"), Code(Link(Direct("b"), Token("x"))))   -> xref:#A.a[``x``]

    fn ser_link_prose(
        &mut self,
        link_ctx: Option<&Link>,
        lint: bool,
        link: &Link,
        prose_inner: &Prose,
    ) -> String {
        // Preserve the body when the enclosing document has no target
        let Some(target) = link.target(self.anchor_ctx) else {
            return self.ser_prose(link_ctx, lint, prose_inner);
        };
        self.warn_empty_target(lint, link, &target);
        if let Some(link_outer) = link_ctx {
            // An outer link takes precedence over nested links
            self.warn_nested(lint, link_outer, link);
            return self.ser_prose(link_ctx, lint, prose_inner);
        }

        // Format the complete body before choosing link delimiters
        let text = self.ser_prose(Some(link), lint, prose_inner);
        if lint && text.is_empty() {
            self.warn(error::link_body_empty(link));
        }
        self.adoc_link(link, &target, &text)
    }

    // - Hint names
    //
    //   HintName(Subject(Function(A#f)), "$A#f")
    //   -> +++&#8201;<sup class="hint-name"><a href="#A.f">$A#f</a></sup>+++
    //
    //   ... unresolved, or inside an outer link
    //   -> +++&#8201;<sup class="hint-name">$A#f</sup>+++

    fn ser_hint_name_prose(&self, link_ctx: Option<&Link>, link: &Link, name: &str) -> String {
        // An outer link cannot hold another anchor
        let target_opt = link_ctx.map_or_else(|| link.target(self.anchor_ctx), |_| None);
        let text = match target_opt {
            Some(target) => format!("<a href=\"#{target}\">{name}</a>"),
            None => name.to_owned(),
        };
        // A thin space keeps `t^*` from reading into the name
        format!("+++&#8201;<sup class=\"hint-name\">{text}</sup>+++")
    }

    // - Prose sequences
    //
    //   Seq([Text("a"), Text("b")])   -> ab

    fn ser_seq_prose(&mut self, link_ctx: Option<&Link>, lint: bool, proses: &[Prose]) -> String {
        proses
            .iter()
            .map(|prose| self.ser_prose(link_ctx, lint, prose))
            .collect()
    }

    // - Empty prose
    //
    //   Empty   -> (empty)

    fn ser_empty_prose() -> String {
        String::new()
    }

    // - Block
    //
    //   Inline(Text("x"))           -> x
    //   Seq([Raw("x"), Raw("y")])   -> x
    //                                  y

    /// Serializes a block and its nested items.
    fn ser_block(&mut self, block: &Block) -> String {
        match block {
            Block::Empty => Serializer::ser_empty_block(),
            Block::Raw(text) => Serializer::ser_raw_block(text),
            Block::Inline(prose) => self.ser_prose(None, true, prose),
            Block::Concat(blocks) => self.ser_concat_block(blocks),
            Block::Seq(blocks) => self.ser_seq_block(blocks),
            Block::Item(item) => self.ser_item_block(item),
            Block::Table(table) => self.ser_table_block(table),
        }
    }

    // - Empty blocks
    //
    //   Empty   -> (empty)

    fn ser_empty_block() -> String {
        String::new()
    }

    // - Raw blocks
    //
    //   Raw("x")   -> x

    fn ser_raw_block(text: &str) -> String {
        text.to_owned()
    }

    // - Concatenated blocks
    //
    //   Concat([Raw("x"), Raw("y")])   -> xy

    fn ser_concat_block(&mut self, blocks: &[Block]) -> String {
        blocks.iter().map(|block| self.ser_block(block)).collect()
    }

    // - Block sequences
    //
    //   Seq([Raw("x"), Raw("y")])   -> x
    //                                  y

    fn ser_seq_block(&mut self, blocks: &[Block]) -> String {
        let texts: Vec<String> = blocks.iter().map(|block| self.ser_block(block)).collect();
        texts.join("\n")
    }

    // - List items
    //
    //   Item { 0, Ordered, Text("A"), Empty }
    //   -> . A
    //
    //   Item { 1, Unordered, Text("B"), Empty }
    //   ->  ** B
    //
    //   Item { 1, Ordered, Text("If x"),
    //          Item { 2, Ordered, Text("Return y."), Empty } }
    //   ->  .. If x
    //        ... Return y.

    fn ser_item_block(&mut self, item: &Item) -> String {
        let Item { level, kind, prose_head, block_body } = item;
        let level = *level;
        let text_bullet = match kind {
            ItemKind::Unordered => adoc_unordered_bullet(level),
            ItemKind::Ordered => adoc_ordered_bullet(level),
        };
        let text_head = self.ser_prose(None, true, prose_head);
        let mut text = format!("{text_bullet}{text_head}");
        // Empty bodies leave no trailing newline
        let text_body = self.ser_block(block_body);
        if !text_body.is_empty() {
            text.push('\n');
            text.push_str(&text_body);
        }
        text
    }

    // - Tables
    //
    //   Table { [Text("Input"), Text("Output")], [[Token("a"), Token("b")]] }
    //   -> [cols="2", options="header"]
    //      |===
    //      | Input | Output
    //
    //      | a | b
    //
    //      |===

    fn ser_table_block(&mut self, table: &Table) -> String {
        let Table { header, rows } = table;
        // Use the header as the single source of the column count
        let cols = header.len();
        let texts_header: Vec<String> = header
            .iter()
            .map(|prose| self.ser_prose(None, true, prose))
            .collect();
        let text_header = texts_header.join(" | ");
        // Resolve cell links in the enclosing document's context
        let mut texts_row = Vec::new();
        for row in rows {
            let texts_cell: Vec<String> = row
                .iter()
                .map(|code| self.ser_code(None, false, CodeStyle::Plain, code))
                .collect();
            texts_row.push(format!("| {}", texts_cell.join(" | ")));
        }
        let text_rows = texts_row.join("\n");
        format!(
            "[cols=\"{cols}\", options=\"header\"]\n|===\n| {text_header} \n\n{text_rows}\n\n|==="
        )
    }
}

// - Entry points
//
//   ser_prose(anchor_ctx, Link(Subject(Function(A#f)), Text("x")))
//   -> xref:#A.f[x]
//
//   ser_prose_in_link(Link(Direct("t"), Code(Token("x"))))
//   -> ``x``
//
//   ser_code(anchor_ctx, Seq([Token("a "), Link(Direct("f"), Token("b"))]))
//   -> a xref:#f[b]

/// Serializes prose and collects warnings at each link's source span.
pub fn ser_prose(
    anchor_ctx: &AnchorContext<'_>,
    warnings: &mut Vec<Report>,
    prose: &Prose,
) -> String {
    let mut serializer = Serializer::new(anchor_ctx, warnings);
    serializer.ser_prose(None, true, prose)
}

/// Serializes a link label without creating nested cross-references.
pub fn ser_prose_in_link(prose: &Prose) -> String {
    // The empty outer target suppresses direct links as well as subjects
    let anchor_ctx = AnchorContext::default();
    Serializer::new(&anchor_ctx, &mut Vec::new()).ser_prose(
        Some(&Link::Direct(crate::phrase! { node: "".into(), span: Span::default() })),
        false,
        prose,
    )
}

/// Serializes code without monospace markup and collects delimiter warnings.
pub fn ser_code(anchor_ctx: &AnchorContext<'_>, warnings: &mut Vec<Report>, code: &Code) -> String {
    let mut serializer = Serializer::new(anchor_ctx, warnings);
    serializer.ser_code(None, false, CodeStyle::Plain, code)
}

/// Serializes a fragment and collects delimiter warnings.
pub fn ser_block(
    anchor_ctx: &AnchorContext<'_>,
    warnings: &mut Vec<Report>,
    block: &Block,
) -> String {
    let mut serializer = Serializer::new(anchor_ctx, warnings);
    serializer.ser_block(block)
}
