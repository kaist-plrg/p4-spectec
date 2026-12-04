//! Parsers for splice marker names and keys
//!
//! Ordinary markers accept whitespace-separated qualified names, `Typing.Expr_ok`.
//! Rule groups accept one relation with an optional slash and group identifier;
//! their closing brace is optional.

use crate::lang::common::{
    ModId,
    source::{Phrase, Span},
};

use super::{
    error::{self, Error},
    source::Source,
    splicer::QName,
};

// == Parsing strings with expects

/// Consumes an exact prefix and leaves mismatches untouched.
pub fn parse_string(source: &mut Source<'_>, text: &str) -> bool {
    if source.remaining().starts_with(text) {
        source.advn_bytes(text.len());
        true
    } else {
        false
    }
}

// == Whitespace parsing

/// Consumes spaces, tabs, and newlines accepted by the marker grammar.
pub fn parse_space(source: &mut Source<'_>) {
    while matches!(source.get(), Some(b' ' | b'\t' | b'\n')) {
        source.advn_bytes(1);
    }
}

// == Splice anchor parsing

/// Consumes the opening of a marker with the supplied name.
pub fn parse_splice_start(source: &mut Source<'_>, name: &str) -> bool {
    parse_string(source, &format!("${{{name}:"))
}

// == Identifier parsing

fn parse_id(source: &mut Source<'_>) -> Result<Phrase<String>, Error> {
    let pos_start = source.position();
    // Accept letters, digits, and identifier punctuation
    let text = source.remaining();
    let len = text.bytes().take_while(|ch| matches!(ch, b'A'..=b'Z' | b'a'..=b'z' | b'0'..=b'9' | b'_' | b'\'' | b'`' | b'-' | b'*' | b'.')).count();
    // Empty identifiers fail at the first unexpected byte
    if len == 0 {
        return Err(error::identifier(&source.span()));
    }
    source.advn_bytes(len);
    Ok(
        crate::phrase! { node: text[..len].to_owned(), span: Span::new(pos_start, source.position()) },
    )
}

// == Entry points

/// Splits a qualified name at its last dot, as in `Typing.Cast.Cast_impl`.
fn parse_qname(source: &mut Source<'_>) -> Result<Phrase<QName>, Error> {
    let id = parse_id(source)?;
    let Some((module, name)) = id.node.rsplit_once('.') else {
        return Err(error::key_unqualified(&id.span));
    };
    let qname = QName { module: ModId::intern(module), id: name.to_owned() };
    Ok(crate::phrase! { node: qname, span: id.span })
}

/// Parses qualified names through the required closing brace.
pub(super) fn parse_qnames(source: &mut Source<'_>) -> Result<Vec<Phrase<QName>>, Error> {
    let mut qnames = Vec::new();
    // Preserve name order and repetitions
    loop {
        parse_space(source);
        if parse_string(source, "}") {
            return Ok(qnames);
        }
        qnames.push(parse_qname(source)?);
    }
}

/// Parses one qualified relation and optional group, accepting an absent closing brace.
pub(super) fn parse_qname_with_sub(
    source: &mut Source<'_>,
) -> Result<Phrase<(QName, String)>, Error> {
    parse_space(source);
    let id = parse_qname(source)?;
    // A slash requires a nonempty group identifier
    let id_sub = if parse_string(source, "/") { parse_id(source)?.node } else { String::new() };
    let span = Span::new(id.span.left, source.position());
    // Consume whitespace before the optional closing delimiter
    parse_space(source);
    parse_string(source, "}");
    Ok(crate::phrase! { node: (id.node, id_sub), span: span })
}
