//! Text, byte, filesystem, and notation-shape parsing for SpecTec
//!
//! `parse_text` accepts a UTF-8 string with fresh variable bindings.
//! `parse_utf8_bytes` validates raw bytes before parsing them.
//! `parse_files` reads `.spectec` files in order,
//! sharing variable bindings across them,
//! and returns one `Spec` holding a `File` per source file.
//! `parse_typ` parses a standalone type in the `<mixop>` virtual source,
//! from which runtime notation texts are interned.

use std::{
    fs, io,
    path::{Path, PathBuf},
    rc::Rc,
    str,
};

use lalrpop_util::ParseError;

use crate::lang::common::source::{FileId, Position, Span};

use crate::lang::el::ast::{self, File, Spec};

use super::{
    ctx::{Bindings, Context, Location},
    error::{self, FrontendError},
    lexer::{Lexer, Token},
    parser,
    tokens::parser_tokens,
};

// = Helpers

// - Source decoding

/// Locates a UTF-8 error by counting newlines in the valid prefix.
fn invalid_utf8_span(file: FileId, bytes: &[u8], error: &str::Utf8Error) -> Span {
    let offset = error.valid_up_to();
    let valid_prefix = &bytes[..offset];
    // Line and column of the first invalid byte
    let line = valid_prefix.iter().filter(|byte| **byte == b'\n').count() + 1;
    let line_start = valid_prefix
        .iter()
        .rposition(|byte| *byte == b'\n')
        .map_or(0, |newline| newline + 1);
    let column = offset - line_start;
    // The span covers the invalid sequence, or the rest if it is truncated
    let invalid_length = error
        .error_len()
        .unwrap_or_else(|| bytes.len().saturating_sub(offset));
    let pos_l = Position::new(file, line, column);
    let pos_r = Position::new(file, line, column + invalid_length);
    Span::new(pos_l, pos_r)
}

/// Decodes UTF-8 bytes or reports the invalid sequence in its lexical context.
fn decode_utf8(file: FileId, bytes: &[u8]) -> Result<&str, FrontendError> {
    str::from_utf8(bytes).map_err(|error_utf8| {
        let span = invalid_utf8_span(file, bytes, &error_utf8);
        // Utf8Error guarantees that the prefix before valid_up_to is valid
        let prefix = str::from_utf8(&bytes[..error_utf8.valid_up_to()])
            .expect("UTF-8 decoder validated the prefix");
        // Classify comment encoding only when lexing reaches the invalid bytes
        let mut lexer = Lexer::new(file, prefix, |_| false);
        while lexer.next().is_some_and(|token| token.is_ok()) {}
        if lexer.in_block_comment() {
            error::comment_encoding_invalid(span, bytes, &error_utf8)
        } else {
            // Earlier lexical errors leave the encoding context unknown
            error::source_encoding_invalid(span, bytes, &error_utf8)
        }
    })
}

// - Parser diagnostics

/// Maps LALRPOP control failures to reports at the responsible token.
fn parse_error(
    ctx: &Context,
    source: &str,
    error_parse: ParseError<Location, Token, FrontendError>,
) -> FrontendError {
    match error_parse {
        ParseError::InvalidToken { location: loc } => {
            error::token_invalid(ctx.span(loc, loc), None, &[])
        }
        ParseError::UnrecognizedEof { location: loc, expected } => {
            error::input_incomplete(ctx.span(loc, loc), &expected)
        }
        ParseError::UnrecognizedToken { token: (loc_l, Token::Eof, loc_r), expected } => {
            error::input_incomplete(ctx.span(loc_l, loc_r), &expected)
        }
        ParseError::UnrecognizedToken { token: (loc_l, token, loc_r), expected } => {
            let span = ctx.span(loc_l, loc_r);
            let actual = error::describe_token(source, &span, &token);
            error::token_invalid(span, Some(&actual), &expected)
        }
        ParseError::ExtraToken { token: (loc_l, token, loc_r) } => {
            let span = ctx.span(loc_l, loc_r);
            let actual = error::describe_token(source, &span, &token);
            error::token_invalid(span, Some(&actual), &["EOF".to_owned()])
        }
        ParseError::User { error } => error,
    }
}

// - Input paths

/// Adds a file, or the `.spectec` files under a directory, in name order.
fn expand_path(path: &Path, files: &mut Vec<PathBuf>) -> Result<(), FrontendError> {
    // Resolve path failures before parsing any collected files
    let metadata = match fs::metadata(path) {
        Ok(metadata) => metadata,
        Err(error_io) => {
            let pos = Position::new(FileId::intern(&path.to_string_lossy()), 0, 0);
            return Err(error::file_read_failed(Span::new(pos, pos), &error_io));
        }
    };
    // A file is taken as given, whatever its extension
    if !metadata.is_dir() {
        files.push(path.to_owned());
        return Ok(());
    }

    let mut entries = fs::read_dir(path)
        .map_err(|error_io| error::input_path_read_failed(path, &error_io))?
        .collect::<Result<Vec<_>, io::Error>>()
        .map_err(|error_io| error::input_path_read_failed(path, &error_io))?;
    // Directory order is not stable, so sort by name
    entries.sort_by_key(fs::DirEntry::file_name);

    for entry in entries {
        let entry_path = entry.path();
        let entry_name = entry_path.to_string_lossy().into_owned();
        let entry_metadata = fs::metadata(&entry_path)
            .map_err(|error_io| error::input_path_read_failed(&entry_path, &error_io))?;
        // Recurse, except into `include` directories
        if entry_metadata.is_dir() {
            if entry.file_name() != "include" {
                expand_path(&entry_path, files)?;
            }
        // Only specification files are taken from directories
        } else if entry_name.ends_with(".spectec") {
            files.push(entry_path);
        }
    }
    Ok(())
}

// = Parsing core

/// Lexes and parses one source text into its module header and definitions.
fn parse_text_with_context(
    ctx: &Context,
    file: FileId,
    source: &str,
) -> Result<File, FrontendError> {
    let lexer = Lexer::new(file, source, |id| ctx.find_id(id));
    let tokens = parser_tokens(ctx, lexer);
    let result = parser::FileParser::new().parse(ctx, tokens);
    result.map_err(|error| parse_error(ctx, source, error))
}

// = Entry points

// - In-memory input

/// Parses a UTF-8 source string with fresh variable bindings into a one-file `Spec`.
pub fn parse_text(name: Rc<str>, source: &str) -> Result<Spec, FrontendError> {
    let file = parse_text_with_context(&Context::default(), FileId::intern(&name), source)?;
    Ok(vec![file])
}

/// Validates UTF-8 bytes and parses them with fresh variable bindings into a one-file `Spec`.
pub fn parse_utf8_bytes(name: Rc<str>, bytes: &[u8]) -> Result<Spec, FrontendError> {
    let file_id = FileId::intern(&name);
    let source = decode_utf8(file_id, bytes)?;
    let file = parse_text_with_context(&Context::default(), file_id, source)?;
    Ok(vec![file])
}

// - Filesystem input

/// Parses files and directories in order,
/// recursively expanding `.spectec` files in directories
/// while excluding nested `include` directories.
pub fn parse_files<I, P>(paths: I) -> Result<Spec, FrontendError>
where
    I: IntoIterator<Item = P>,
    P: AsRef<Path>,
{
    // Collect every file first so a missing path fails before parsing
    let mut files = Vec::new();
    for path in paths {
        expand_path(path.as_ref(), &mut files)?;
    }

    // Variables bound in one file stay bound in the next
    let bindings = Rc::new(Bindings::default());
    let mut spec = Vec::new();
    for path in files {
        // Read bytes with a file-only location for I/O failures
        let file = FileId::intern(&path.to_string_lossy());
        let pos = Position::new(file, 0, 0);
        let span = Span::new(pos, pos);
        let bytes = fs::read(&path).map_err(|error_io| error::file_read_failed(span, &error_io))?;

        // Decode and parse each file with the shared variable bindings
        let source = decode_utf8(file, &bytes)?;
        let ctx = Context::with_bindings(Rc::clone(&bindings));
        spec.push(parse_text_with_context(&ctx, file, source)?);
    }
    Ok(spec)
}

// - Notation types

/// Parses a complete EL type, including plain argument positions.
pub fn parse_typ(source: &str) -> Result<ast::Typ, FrontendError> {
    // Parse as a type with a throwaway context
    let ctx = Context::default();
    let lexer = Lexer::new(FileId::intern("<mixop>"), source, |id| ctx.find_id(id));
    let tokens = parser_tokens(&ctx, lexer);
    let result = parser::CheckTypParser::new().parse(&ctx, tokens);
    let typ = result.map_err(|error_parse| match error_parse {
        ParseError::User { error } => error,
        ParseError::InvalidToken { location: loc }
        | ParseError::UnrecognizedEof { location: loc, .. } => {
            error::mixfix_operator_invalid(ctx.span(loc, loc), source)
        }
        ParseError::UnrecognizedToken { token: (loc_l, _, loc_r), .. }
        | ParseError::ExtraToken { token: (loc_l, _, loc_r) } => {
            error::mixfix_operator_invalid(ctx.span(loc_l, loc_r), source)
        }
    })?;
    Ok(typ)
}
