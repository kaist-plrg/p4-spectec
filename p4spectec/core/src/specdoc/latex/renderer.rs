//! EL syntax translated to semantic TeX documents
//!
//! `Doc::of_*` builds a `Doc`; `ExpTerm::of_*` also keeps the outermost category,
//! so a nested operand knows whether it needs parentheses:
//!
//! ```text
//! ExpTerm::of_exp(Bin(a, Add, b))                -> ExpTerm { tex: a + b, category: Additive }
//! ExpTerm::of_exp(Bin(Bin(a, Add, b), Mul, c))   -> ExpTerm { tex: \left(a + b\right) \cdot c, .. }
//! Doc::of_exp(exp)                               -> ExpTerm::of_exp(exp).tex
//! Doc::of_defs([FuncDef f, FuncDef f, Sep])      -> Gathered([Line(aligned clauses of f), Gap])
//! ```
//!
//! Rule and function layouts resolve at width 80 before serialization.

use num_traits::Signed;

use crate::lang::common::{
    Iter,
    notation::atom::Atom as AtomKind,
    prim::{bool, num},
    source::Span,
};

use crate::lang::traits::print::Print;

use crate::lang::el::ast::*;

use super::super::{
    anchor::{AnchorContext, Presentation},
    collisions::Collisions,
};

use super::{
    error::{self, Result},
    precedence::{self, Category, Prec, Side},
    tex::{
        doc::{Alignment, Block, Delimiter, Doc, GridRow, Soft, Style, Symbol, Target},
        layout, link, width,
    },
};

/// Line width for resolved rule and function layouts.
const WIDTH_LAYOUT: usize = 80;
/// Continuation indentation before a broken infix operator.
const INDENT_INFIX: usize = 4;

// == Helpers

impl Doc {
    // - Breakable infix
    //
    //   Doc::of_breakable_infix(x, +, y)
    //   -> LayoutGroup(Concat([x, Nest(4, [SoftBreak(SoftSpace), +, Space, y])]))

    /// Offers an indented break before an operator only when all terms are visible.
    fn of_breakable_infix(tex_l: Doc, tex_op: Doc, tex_r: Doc) -> Doc {
        // Missing operands must not leave an empty indented continuation
        if tex_l.is_empty() || tex_op.is_empty() || tex_r.is_empty() {
            return Doc::concat_spaced(vec![tex_l, tex_op, tex_r]);
        }
        // Nest only the continuation so the first line retains its original width
        let tex_break = Doc::SoftBreak(Soft::SoftSpace);
        let tex_continuation = Doc::concat(vec![tex_break, tex_op, Doc::Space, tex_r]);
        let tex_continuation = Doc::nest(INDENT_INFIX, tex_continuation);
        let tex_infix = Doc::concat(vec![tex_l, tex_continuation]);
        Doc::layout_group(tex_infix)
    }

    // - Index suffixes
    //
    //   [i]       -> \left[\mathsf{i}\right]
    //   [i : n]   -> \left[\mathsf{i} : \mathsf{n}\right]

    /// Renders an index suffix, `[i]`.
    fn of_idx_suffix(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        exp_idx: &Exp,
    ) -> Result<Doc> {
        let tex_idx = Doc::of_exp(anchor_ctx, collisions, exp_idx)?;
        let tex_suffix = Doc::delimited(Delimiter::Bracket, tex_idx);
        Ok(tex_suffix)
    }

    /// Renders a slice suffix, `[i : n]`.
    fn of_slice_suffix(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        exp_idx: &Exp,
        exp_len: &Exp,
    ) -> Result<Doc> {
        let tex_idx = Doc::of_exp(anchor_ctx, collisions, exp_idx)?;
        let tex_len = Doc::of_exp(anchor_ctx, collisions, exp_len)?;
        let tex_body = Doc::concat_spaced(vec![tex_idx, Doc::Fixed(Symbol::Colon), tex_len]);
        let tex_suffix = Doc::delimited(Delimiter::Bracket, tex_body);
        Ok(tex_suffix)
    }
}

// - Links
//
//   $g(x), with anchor g   -> \href{#g}{\mathrm{g}}\left(\mathsf{x}\right)

/// Resolves the anchor of a function reference; a local parameter has none.
fn anchor_of_func(anchor_ctx: &AnchorContext<'_>, name: &Name) -> Option<String> {
    let qid = name.as_qualified()?;
    anchor_ctx.func(Presentation::Latex, &qid.to_string())
}

/// Resolves the anchor of a relation reference.
fn anchor_of_rel(anchor_ctx: &AnchorContext<'_>, name: &Name) -> Option<String> {
    let qid = name.as_qualified()?;
    anchor_ctx.rel(Presentation::Latex, &qid.to_string())
}

impl Doc {
    /// Links a reference when its anchor resolves.
    fn of_link(span: &Span, anchor: Option<&str>, tex_ref: Doc) -> Result<Doc> {
        let Some(anchor) = anchor else {
            return Ok(tex_ref);
        };
        let target = Target::of_string(span, anchor)?;
        let tex_linked = link::link_unowned_doc(&target, tex_ref);
        Ok(tex_linked)
    }
}

// == Lexical rendering

impl Doc {
    // - Identifiers
    //
    //   t_sep     -> {\mathsf{t}}_{\mathsf{sep}}
    //   A#t_sep   -> \mathsf{A\#}{\mathsf{t}}_{\mathsf{sep}}
    //   _x        -> \mathsf{\_}
    //   $g        -> \mathrm{g}
    //   $A#g      -> \mathrm{A\#g}

    /// Renders underscore-prefixed variables as `_` and `TC_0` as a subscript.
    fn of_varid(id: &Id) -> Doc {
        // Underscore-prefixed identifiers all denote an anonymous variable
        if id.node.starts_with('_') {
            return Doc::Styled(Style::Mathsf, "_".to_owned());
        }
        // Keep every suffix after the first underscore in one subscript
        let Some((text_base, text_sub)) = id.node.split_once('_') else {
            return Doc::Styled(Style::Mathsf, id.node.to_string());
        };
        let tex_base = Doc::Styled(Style::Mathsf, text_base.to_owned());
        let tex_sub = Doc::Styled(Style::Mathsf, text_sub.to_owned());
        Doc::sub(tex_base, tex_sub)
    }

    /// Renders a qualified variable, its module before the identifier.
    fn of_varqid(qid_var: &QId) -> Doc {
        let tex_module = Doc::Styled(Style::Mathsf, format!("{}#", qid_var.module.node));
        Doc::concat(vec![tex_module, Doc::of_varid(&qid_var.id)])
    }

    fn of_varname(name_var: &Name) -> Doc {
        match name_var {
            Name::Bare(id) => Doc::of_varid(id),
            Name::Qualified(qid) => Doc::of_varqid(qid),
        }
    }

    fn of_typid(id: &Id) -> Doc {
        Doc::Styled(Style::Mathsf, id.node.to_string())
    }

    fn of_typqid(qid_typ: &QId) -> Doc {
        Doc::Styled(Style::Mathsf, qid_typ.to_string())
    }

    fn of_defid(id: &Id) -> Doc {
        Doc::Styled(Style::Mathrm, id.node.to_string())
    }

    fn of_defqid(qid_def: &QId) -> Doc {
        Doc::Styled(Style::Mathrm, qid_def.to_string())
    }

    fn of_typname(name_typ: &Name) -> Doc {
        Doc::Styled(Style::Mathsf, name_typ.to_string())
    }

    fn of_defname(name_def: &Name) -> Doc {
        Doc::Styled(Style::Mathrm, name_def.to_string())
    }

    // - Numbers
    //
    //   42     -> 42
    //   0xFF   -> \mathtt{0xff}

    /// Keeps signed integers visibly distinct from natural literals.
    fn of_number(op: NumOp, num: &Num) -> Doc {
        let int = num::to_int(num);
        let tex_sign = match num {
            num::Number::Nat(_) => Doc::Empty,
            num::Number::Int(_) if int.is_negative() => Doc::Fixed(Symbol::Minus),
            num::Number::Int(_) => Doc::Fixed(Symbol::Plus),
        };
        let int_abs = int.abs();
        let tex_abs = match op {
            NumOp::Dec => Doc::Decimal(int_abs),
            NumOp::Hex => Doc::Hexadecimal(int_abs),
        };
        Doc::concat(vec![tex_sign, tex_abs])
    }

    // - Atoms
    //
    //   IF    -> \mathsf{IF}
    //   <:    -> \mathrel{<:}
    //   |-    -> \mathrel{\vdash}
    //   ->_   -> \to

    /// Classifies two adjacent symbols as one relation, as in `<:`.
    fn of_rel_symbols(symbol_l: Symbol, symbol_r: Symbol) -> Doc {
        let tex_symbols = Doc::concat(vec![Doc::Fixed(symbol_l), Doc::Fixed(symbol_r)]);
        Doc::mathrel(tex_symbols)
    }

    /// Renders a notation atom with its fixed TeX spelling.
    fn of_atom(atom: &Atom) -> Doc {
        match &atom.node {
            AtomKind::Keyword(text) => Doc::Styled(Style::Mathsf, text.clone()),
            AtomKind::Tag(text) => {
                let tex_tag = Doc::Styled(Style::Mathsf, text.clone());
                Doc::sub(Doc::ThinSpace, tex_tag)
            }
            AtomKind::Operator(text) => {
                let tex_op = Doc::Styled(Style::Mathtt, text.clone());
                Doc::mathbin(tex_op)
            }
            AtomKind::Sub => Doc::of_rel_symbols(Symbol::Less, Symbol::Colon),
            AtomKind::Sup => Doc::of_rel_symbols(Symbol::Colon, Symbol::Greater),
            AtomKind::Turnstile => Doc::mathrel(Doc::Fixed(Symbol::Turnstile)),
            AtomKind::Tilesturn => Doc::mathrel(Doc::Fixed(Symbol::Tilesturn)),
            AtomKind::Arrow | AtomKind::ArrowSub => Doc::Fixed(Symbol::To),
            AtomKind::DoubleArrowSub => Doc::Fixed(Symbol::Rightarrow),
            AtomKind::DoubleArrowLong => Doc::Fixed(Symbol::Longrightarrow),
            AtomKind::SqArrow => Doc::Fixed(Symbol::Hookrightarrow),
            AtomKind::SqArrowStar => {
                Doc::sup(Doc::Fixed(Symbol::Hookrightarrow), Doc::Fixed(Symbol::Ast))
            }
            AtomKind::Dot => Doc::group(Doc::Fixed(Symbol::Dot)),
            AtomKind::Dot2 => Doc::Fixed(Symbol::Dot2),
            AtomKind::Dot3 => Doc::Fixed(Symbol::Ellipsis),
            AtomKind::Semicolon => Doc::Fixed(Symbol::Semicolon),
            AtomKind::Colon => Doc::Fixed(Symbol::Colon),
            AtomKind::ColonEq => Doc::of_rel_symbols(Symbol::Colon, Symbol::Equal),
            AtomKind::Tilde2 => Doc::Fixed(Symbol::Sim),
            AtomKind::Backslash => Doc::Fixed(Symbol::Setminus),
            AtomKind::LAngle => Doc::Fixed(Symbol::Less),
            AtomKind::RAngle => Doc::Fixed(Symbol::Greater),
            AtomKind::LParen => Doc::Fixed(Symbol::LeftParen),
            AtomKind::RParen => Doc::Fixed(Symbol::RightParen),
            AtomKind::LBrack => Doc::Fixed(Symbol::LeftBracket),
            AtomKind::RBrack => Doc::Fixed(Symbol::RightBracket),
            AtomKind::LBrace => Doc::Fixed(Symbol::LeftBrace),
            AtomKind::RBrace => Doc::Fixed(Symbol::RightBrace),
        }
    }

    // - Brackets
    //
    //   `[ x `]   -> \left[\mathsf{x}\right]

    /// Pairs recognized bracket atoms and otherwise retains their literal notation.
    fn of_bracket(atom_l: &Atom, tex_body: Doc, atom_r: &Atom) -> Doc {
        let delimiter = match (&atom_l.node, &atom_r.node) {
            (AtomKind::LParen, AtomKind::RParen) => Delimiter::Paren,
            (AtomKind::LBrack, AtomKind::RBrack) => Delimiter::Bracket,
            (AtomKind::LBrace, AtomKind::RBrace) => Delimiter::Brace,
            (AtomKind::LAngle, AtomKind::RAngle) => Delimiter::Angle,
            // Unpaired atoms keep their literal spelling
            _ => {
                let tex_l = Doc::of_atom(atom_l);
                let tex_r = Doc::of_atom(atom_r);
                return Doc::concat(vec![tex_l, tex_body, tex_r]);
            }
        };
        Doc::delimited(delimiter, tex_body)
    }

    // - Iterations
    //
    //   *   -> \ast
    //   ?   -> ?

    fn of_iter(iter: Iter) -> Doc {
        let symbol = match iter {
            Iter::Opt => Symbol::Question,
            Iter::List => Symbol::Ast,
        };
        Doc::Fixed(symbol)
    }
}

// == Types

impl Doc {
    // - Type
    //
    //   B nat   -> \mathsf{B}\,\mathbb{N}

    fn of_typ(collisions: &Collisions, typ: &Typ) -> Doc {
        match typ {
            Typ::Plain(plain_typ) => Doc::of_plaintyp(collisions, plain_typ),
            Typ::Notation(not_typ) => Doc::of_nottyp(collisions, not_typ),
        }
    }

    fn of_typs(collisions: &Collisions, typs: &[Typ]) -> Doc {
        let texs = typs
            .iter()
            .map(|item| Doc::of_typ(collisions, item))
            .collect();
        Doc::concat_juxtaposed(texs)
    }

    // - Plain types
    //
    //   nat           -> \mathbb{N}
    //   list<nat>     -> \mathsf{list}\left\langle\mathbb{N}\right\rangle
    //   (nat, bool)   -> \left(\mathbb{N}, \mathbb{B}\right)
    //   T*            -> {\mathsf{T}}^{\ast}

    fn of_plaintyp(collisions: &Collisions, plain_typ: &PlainTyp) -> Doc {
        match &plain_typ.node {
            PlainTypKind::Bool => Doc::of_bool_typ(),
            PlainTypKind::Num(num_typ) => Doc::of_num_typ(*num_typ),
            PlainTypKind::Text => Doc::of_text_typ(),
            PlainTypKind::Var(name_typ, targs) => Doc::of_var_typ(collisions, name_typ, targs),
            PlainTypKind::Paren(plain_typ) => Doc::of_paren_typ(collisions, plain_typ),
            PlainTypKind::Tuple(plain_typs) => Doc::of_tuple_typ(collisions, plain_typs),
            PlainTypKind::Iter(plain_typ, iter) => Doc::of_iter_typ(collisions, plain_typ, *iter),
        }
    }

    // - Boolean types
    //
    //   bool   -> \mathbb{B}

    fn of_bool_typ() -> Doc {
        Doc::Styled(Style::Mathbb, "B".to_owned())
    }

    // - Number types
    //
    //   nat   -> \mathbb{N}
    //   int   -> \mathbb{Z}

    fn of_num_typ(num_typ: num::Typ) -> Doc {
        let text = match num_typ {
            num::Typ::Nat => "N",
            num::Typ::Int => "Z",
        };
        Doc::Styled(Style::Mathbb, text.to_owned())
    }

    // - Text types
    //
    //   text   -> \mathbb{T}

    fn of_text_typ() -> Doc {
        Doc::Styled(Style::Mathbb, "T".to_owned())
    }

    // - Type applications
    //
    //   list<nat>   -> \mathsf{list}\left\langle\mathbb{N}\right\rangle

    fn of_var_typ(collisions: &Collisions, name_typ: &Name, targs: &[Targ]) -> Doc {
        let tex_name = Doc::of_typname(&collisions.typ(name_typ));
        let tex_targs = Doc::of_targs(collisions, targs);
        Doc::concat(vec![tex_name, tex_targs])
    }

    // - Parenthesized types
    //
    //   (nat)   -> \left(\mathbb{N}\right)

    fn of_paren_typ(collisions: &Collisions, plain_typ: &PlainTyp) -> Doc {
        let tex_typ = Doc::of_plaintyp(collisions, plain_typ);
        Doc::parenthesized(tex_typ)
    }

    // - Tuple types
    //
    //   (nat, bool)   -> \left(\mathbb{N}, \mathbb{B}\right)

    fn of_tuple_typ(collisions: &Collisions, plain_typs: &[PlainTyp]) -> Doc {
        let texs = plain_typs
            .iter()
            .map(|item| Doc::of_plaintyp(collisions, item))
            .collect();
        let tex_typs = Doc::layout_group_soft_comma_separated(texs);
        Doc::parenthesized(tex_typs)
    }

    // - Iterated types
    //
    //   T*   -> {\mathsf{T}}^{\ast}

    fn of_iter_typ(collisions: &Collisions, plain_typ: &PlainTyp, iter: Iter) -> Doc {
        let tex_typ = Doc::of_plaintyp(collisions, plain_typ);
        let tex_iter = Doc::of_iter(iter);
        Doc::sup(tex_typ, tex_iter)
    }

    // - Notation types
    //
    //   p |- e : nat       -> \mathsf{p} \mathrel{\vdash} \mathsf{e} : \mathbb{N}
    //   nat ->_ nat bool   -> \mathbb{N} {\to}_{\mathbb{N}} \mathbb{B}

    fn of_nottyp(collisions: &Collisions, not_typ: &NotTyp) -> Doc {
        match &not_typ.node {
            NotTypKind::Atom(atom) => Doc::of_atom(atom),
            NotTypKind::Seq(typs) => Doc::of_typs(collisions, typs),
            NotTypKind::Infix(typ_l, atom, typ_r) => {
                Doc::of_infix_typ(collisions, typ_l, atom, typ_r)
            }
            NotTypKind::Brack(atom_l, typ, atom_r) => {
                Doc::of_brack_typ(collisions, atom_l, typ, atom_r)
            }
        }
    }

    // - Bracketed types
    //
    //   `[ nat `]   -> \left[\mathbb{N}\right]

    fn of_brack_typ(collisions: &Collisions, atom_l: &Atom, typ: &Typ, atom_r: &Atom) -> Doc {
        let tex_body = Doc::of_typ(collisions, typ);
        Doc::of_bracket(atom_l, tex_body, atom_r)
    }

    // - Infix types
    //
    //   p |- e             -> \mathsf{p} \mathrel{\vdash} \mathsf{e}
    //   nat ->_ nat bool   -> \mathbb{N} {\to}_{\mathbb{N}} \mathbb{B}

    /// Consumes the first right-hand type as an arrow subscript when present.
    fn of_infix_typ(collisions: &Collisions, typ_l: &Typ, atom: &Atom, typ_r: &Typ) -> Doc {
        let tex_l = Doc::of_typ(collisions, typ_l);
        let tex_op = Doc::of_atom(atom);

        // Plain infix notation retains its complete right operand
        if !matches!(atom.node, AtomKind::ArrowSub | AtomKind::DoubleArrowSub) {
            let tex_r = Doc::of_typ(collisions, typ_r);
            return Doc::concat_spaced(vec![tex_l, tex_op, tex_r]);
        }

        // Subscripted arrows consume one type from a sequence or the whole operand
        let (tex_sub, tex_r) = match typ_r {
            // A sequence tail remains to the right of the arrow
            Typ::Notation(NotTyp { node: NotTypKind::Seq(typs), .. }) => {
                let Some((typ_sub, typs)) = typs.split_first() else {
                    return Doc::concat_spaced(vec![tex_l, tex_op]);
                };
                let tex_sub = Doc::of_typ(collisions, typ_sub);
                let tex_r = Doc::of_typs(collisions, typs);
                (tex_sub, tex_r)
            }
            // A single operand supplies only the subscript
            typ_sub => {
                let tex_sub = Doc::of_typ(collisions, typ_sub);
                (tex_sub, Doc::Empty)
            }
        };
        let tex_op = Doc::sub(tex_op, tex_sub);
        Doc::concat_spaced(vec![tex_l, tex_op, tex_r])
    }

    // - Type heads
    //
    //   list<T>   -> \mathsf{list}\left\langle\mathsf{T}\right\rangle

    /// Renders a type name with its type parameters.
    fn of_typ_head(qid: &QId, tparams: &[TParam]) -> Doc {
        let tex_name = Doc::of_typqid(qid);
        let tex_tparams = Doc::of_tparams(tparams);
        Doc::concat(vec![tex_name, tex_tparams])
    }

    // - Type arguments
    //
    //   <nat>   -> \left\langle\mathbb{N}\right\rangle

    fn of_targs(collisions: &Collisions, targs: &[Targ]) -> Doc {
        if targs.is_empty() {
            return Doc::Empty;
        }
        let texs = targs
            .iter()
            .map(|item| Doc::of_plaintyp(collisions, item))
            .collect();
        let tex_targs = Doc::layout_group_soft_comma_separated(texs);
        Doc::delimited(Delimiter::Angle, tex_targs)
    }

    // - Definition types
    //
    //   {A nat, B bool}   -> \left\{\mathsf{A} \mathbb{N}, \mathsf{B} \mathbb{B}\right\}

    fn of_deftyp(collisions: &Collisions, def_typ: &DefTyp) -> Doc {
        match &def_typ.node {
            DefTypKind::Plain(plain_typ) => Doc::of_plaintyp(collisions, plain_typ),
            DefTypKind::Struct(typ_fields) => Doc::of_struct_typ(collisions, typ_fields),
            DefTypKind::Variant(typ_cases) => Doc::of_variant_typ(collisions, typ_cases),
        }
    }

    // - Struct types
    //
    //   {A nat, B bool}   -> \left\{\mathsf{A} \mathbb{N}, \mathsf{B} \mathbb{B}\right\}

    fn of_typ_field(collisions: &Collisions, typ_field: &TypField) -> Doc {
        let tex_atom = Doc::of_atom(&typ_field.atom);
        let tex_typ = Doc::of_plaintyp(collisions, &typ_field.typ);
        Doc::concat_spaced(vec![tex_atom, tex_typ])
    }

    fn of_struct_typ(collisions: &Collisions, typ_fields: &[TypField]) -> Doc {
        let texs = typ_fields
            .iter()
            .map(|item| Doc::of_typ_field(collisions, item))
            .collect();
        let tex_fields = Doc::layout_group_soft_comma_separated(texs);
        Doc::delimited(Delimiter::Brace, tex_fields)
    }

    // - Variant types
    //
    //   | A | B nat   -> Gathered([Line(\mathsf{A}), Line(\mathsf{B}\,\mathbb{N})])

    fn of_variant_typ(collisions: &Collisions, typ_cases: &[TypCase]) -> Doc {
        let blocks = typ_cases
            .iter()
            .map(|typ_case| {
                let tex_case = Doc::of_typ(collisions, &typ_case.typ);
                Block::Line(tex_case)
            })
            .collect();
        Doc::gathered(blocks)
    }
}

// == Operators
//
//   ~    -> \neg
//   *    -> \cdot
//   ^    -> BinopTerm::Exponent
//   <=   -> \le

impl Doc {
    fn of_unop(op: UnOp) -> Doc {
        let symbol = match op {
            UnOp::Bool(bool::UnOp::Not) => Symbol::Neg,
            UnOp::Num(num::UnOp::Plus) => Symbol::Plus,
            UnOp::Num(num::UnOp::Minus) => Symbol::Minus,
        };
        Doc::Fixed(symbol)
    }
}

/// Spelling of a binary operator, or its superscript rendering.
enum BinopTerm {
    /// An infix operator symbol.
    Infix(Doc),
    /// Exponentiation, rendered as a superscript.
    Exponent,
}

impl BinopTerm {
    /// Selects the infix symbol or exponent rendering of a binary operator.
    fn of_binop(op: BinOp) -> BinopTerm {
        let symbol = match op {
            BinOp::Bool(bool::BinOp::And) => Symbol::Land,
            BinOp::Bool(bool::BinOp::Or) => Symbol::Lor,
            BinOp::Bool(bool::BinOp::Impl) => Symbol::Rightarrow,
            BinOp::Bool(bool::BinOp::Equiv) => Symbol::Leftrightarrow,
            BinOp::Num(num::BinOp::Add) => Symbol::Plus,
            BinOp::Num(num::BinOp::Sub) => Symbol::Minus,
            BinOp::Num(num::BinOp::Mul) => Symbol::Cdot,
            BinOp::Num(num::BinOp::Div) => Symbol::Slash,
            BinOp::Num(num::BinOp::Mod) => Symbol::Bmod,
            BinOp::Num(num::BinOp::Pow) => return BinopTerm::Exponent,
        };
        let tex_op = Doc::Fixed(symbol);
        BinopTerm::Infix(tex_op)
    }
}

impl Doc {
    fn of_cmpop(op: CmpOp) -> Doc {
        let symbol = match op {
            CmpOp::Bool(bool::CmpOp::Eq) => Symbol::Equal,
            CmpOp::Bool(bool::CmpOp::Ne) => Symbol::NotEqual,
            CmpOp::Num(num::CmpOp::Lt) => Symbol::Less,
            CmpOp::Num(num::CmpOp::Gt) => Symbol::Greater,
            CmpOp::Num(num::CmpOp::Le) => Symbol::LessEqual,
            CmpOp::Num(num::CmpOp::Ge) => Symbol::GreaterEqual,
        };
        Doc::Fixed(symbol)
    }
}

// == Expressions

// - Expression terms
//
//   ExpTerm::atomic(\mathsf{x})   -> ExpTerm { tex: \mathsf{x}, category: Atomic }

/// A rendered expression with the category needed to preserve operand grouping.
struct ExpTerm {
    tex: Doc,
    category: Category,
}

impl ExpTerm {
    fn new(tex: Doc, category: Category) -> Self {
        Self { tex, category }
    }

    fn atomic(tex: Doc) -> Self {
        Self::new(tex, Category::Atomic)
    }
}

impl Doc {
    // - Expression
    //
    //   Doc::of_nested_exp(of_binop(Mul), Left, ExpTerm { tex: x + y, category: Additive })
    //   -> \left(x + y\right)

    fn of_exp(anchor_ctx: &AnchorContext<'_>, collisions: &Collisions, exp: &Exp) -> Result<Doc> {
        let term = ExpTerm::of_exp(anchor_ctx, collisions, exp)?;
        Ok(term.tex)
    }

    fn of_exps(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        exps: &[Exp],
    ) -> Result<Vec<Doc>> {
        exps.iter()
            .map(|exp| Doc::of_exp(anchor_ctx, collisions, exp))
            .collect()
    }

    /// Parenthesizes a weaker operand or an equal-precedence associativity conflict.
    fn of_nested_exp(prec_parent: Prec, side: Side, term: ExpTerm) -> Doc {
        if precedence::needs_parentheses(prec_parent, side, term.category) {
            Doc::parenthesized(term.tex)
        } else {
            term.tex
        }
    }
}

impl ExpTerm {
    /// Renders an expression while retaining the category of its outermost operator.
    fn of_exp(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        exp: &Exp,
    ) -> Result<ExpTerm> {
        match &exp.node {
            ExpKind::Bool(value) => Ok(ExpTerm::of_bool_exp(*value)),
            ExpKind::Num(op, num) => Ok(ExpTerm::of_num_exp(*op, num)),
            ExpKind::Text(text) => Ok(ExpTerm::of_text_exp(text)),
            ExpKind::Name(name_var) => Ok(ExpTerm::of_var_exp(collisions, name_var)),
            ExpKind::Un(op, exp) => ExpTerm::of_un_exp(anchor_ctx, collisions, *op, exp),
            ExpKind::Bin(exp_l, op, exp_r) => {
                ExpTerm::of_bin_exp(anchor_ctx, collisions, exp_l, *op, exp_r)
            }
            ExpKind::Cmp(exp_l, op, exp_r) => {
                ExpTerm::of_cmp_exp(anchor_ctx, collisions, exp_l, *op, exp_r)
            }
            ExpKind::Arith(exp) => ExpTerm::of_exp(anchor_ctx, collisions, exp),
            ExpKind::Eps => Ok(ExpTerm::of_eps_exp()),
            ExpKind::List(exps) => ExpTerm::of_list_exp(anchor_ctx, collisions, exps),
            ExpKind::Cons(exp_l, exp_r) => {
                ExpTerm::of_cons_exp(anchor_ctx, collisions, exp_l, exp_r)
            }
            ExpKind::Cat(exp_l, exp_r) => ExpTerm::of_cat_exp(anchor_ctx, collisions, exp_l, exp_r),
            ExpKind::Idx(exp_base, exp_idx) => {
                ExpTerm::of_idx_exp(anchor_ctx, collisions, exp_base, exp_idx)
            }
            ExpKind::Slice(exp_base, exp_idx, exp_len) => {
                ExpTerm::of_slice_exp(anchor_ctx, collisions, exp_base, exp_idx, exp_len)
            }
            ExpKind::Len(exp) => ExpTerm::of_len_exp(anchor_ctx, collisions, exp),
            ExpKind::Mem(exp_l, exp_r) => ExpTerm::of_mem_exp(anchor_ctx, collisions, exp_l, exp_r),
            ExpKind::Str(exp_fields) => ExpTerm::of_str_exp(anchor_ctx, collisions, exp_fields),
            ExpKind::Dot(exp_base, atom) => {
                ExpTerm::of_dot_exp(anchor_ctx, collisions, exp_base, atom)
            }
            ExpKind::Upd(exp_base, path, exp_field) => {
                ExpTerm::of_upd_exp(anchor_ctx, collisions, exp_base, path, exp_field)
            }
            ExpKind::Paren(exp) => ExpTerm::of_paren_exp(anchor_ctx, collisions, exp),
            ExpKind::Tuple(exps) => ExpTerm::of_tuple_exp(anchor_ctx, collisions, exps),
            ExpKind::Call(name_def, targs, args) => {
                ExpTerm::of_call_exp(anchor_ctx, collisions, name_def, targs, args)
            }
            ExpKind::Iter(exp, iter) => ExpTerm::of_iter_exp(anchor_ctx, collisions, exp, *iter),
            ExpKind::Sub(exp, plain_typ) => {
                ExpTerm::of_sub_exp(anchor_ctx, collisions, exp, plain_typ)
            }
            ExpKind::Atom(atom) => Ok(ExpTerm::of_atom_exp(atom)),
            ExpKind::Seq(exps) => ExpTerm::of_seq_exp(anchor_ctx, collisions, exps),
            ExpKind::Infix(exp_l, atom, exp_r) => {
                ExpTerm::of_infix_exp(anchor_ctx, collisions, exp_l, atom, exp_r)
            }
            ExpKind::Brack(atom_l, exp, atom_r) => {
                ExpTerm::of_brack_exp(anchor_ctx, collisions, atom_l, exp, atom_r)
            }
            ExpKind::Hole(_) => Err(error::hole(&exp.span)),
            ExpKind::Fuse(..) => Err(error::fuse(&exp.span)),
            ExpKind::Latex(_) => Err(error::raw_latex(&exp.span)),
        }
    }

    // - Binary expression layout
    //
    //   x + y   -> Doc::of_breakable_infix(\mathsf{x}, +, \mathsf{y})

    /// Preserves operand grouping and adds a break before the infix operator.
    fn of_binary_exp(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        prec: Prec,
        tex_op: Doc,
        exp_l: &Exp,
        exp_r: &Exp,
    ) -> Result<ExpTerm> {
        let term_l = ExpTerm::of_exp(anchor_ctx, collisions, exp_l)?;
        let term_r = ExpTerm::of_exp(anchor_ctx, collisions, exp_r)?;
        let tex_l = Doc::of_nested_exp(prec, Side::Left, term_l);
        let tex_r = Doc::of_nested_exp(prec, Side::Right, term_r);
        let tex = Doc::of_breakable_infix(tex_l, tex_op, tex_r);
        Ok(ExpTerm::new(tex, prec.category))
    }

    // - Postfix expression layout
    //
    //   xs[i]   -> \mathsf{xs}\left[\mathsf{i}\right]

    /// Parenthesizes a postfix base before attaching its rendered suffix.
    fn of_postfix_exp(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        exp_base: &Exp,
        tex_suffix: Doc,
    ) -> Result<ExpTerm> {
        let term_base = ExpTerm::of_exp(anchor_ctx, collisions, exp_base)?;
        let tex_base = Doc::of_nested_exp(precedence::POSTFIX, Side::Left, term_base);
        let tex = Doc::concat(vec![tex_base, tex_suffix]);
        Ok(ExpTerm::new(tex, Category::Postfix))
    }

    // - Boolean expressions
    //
    //   true   -> \mathsf{true}

    fn of_bool_exp(value: bool) -> ExpTerm {
        let tex = Doc::Styled(Style::Mathsf, value.to_string());
        ExpTerm::atomic(tex)
    }

    // - Numeric expressions
    //
    //   0xFF   -> \mathtt{0xff}

    fn of_num_exp(op: NumOp, num: &Num) -> ExpTerm {
        let tex = Doc::of_number(op, num);
        ExpTerm::atomic(tex)
    }

    // - Text expressions
    //
    //   "ok"   -> \texttt{"ok"}

    fn of_text_exp(text: &str) -> ExpTerm {
        let tex = Doc::Styled(Style::Texttt, format!("\"{text}\""));
        ExpTerm::atomic(tex)
    }

    // - Variable expressions
    //
    //   t_sep     -> {\mathsf{t}}_{\mathsf{sep}}
    //   A#t_sep   -> \mathsf{A\#}{\mathsf{t}}_{\mathsf{sep}}

    fn of_var_exp(collisions: &Collisions, name_var: &Name) -> ExpTerm {
        let tex = Doc::of_varname(&collisions.var(name_var));
        ExpTerm::atomic(tex)
    }

    // - Unary expressions
    //
    //   ~b   -> \neg \mathsf{b}

    fn of_un_exp(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        op: UnOp,
        exp: &Exp,
    ) -> Result<ExpTerm> {
        let term = ExpTerm::of_exp(anchor_ctx, collisions, exp)?;
        let tex_op = Doc::of_unop(op);
        let tex_exp = Doc::of_nested_exp(precedence::UNARY, Side::Right, term);
        let tex = Doc::concat_spaced(vec![tex_op, tex_exp]);
        Ok(ExpTerm::new(tex, Category::Unary))
    }

    // - Binary expressions
    //
    //   x + y      -> \mathsf{x} + \mathsf{y}
    //   $(x ^ y)   -> {\mathsf{x}}^{\mathsf{y}}

    fn of_bin_exp(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        exp_l: &Exp,
        op: BinOp,
        exp_r: &Exp,
    ) -> Result<ExpTerm> {
        match BinopTerm::of_binop(op) {
            BinopTerm::Infix(tex_op) => {
                let prec = precedence::of_binop(op);
                ExpTerm::of_binary_exp(anchor_ctx, collisions, prec, tex_op, exp_l, exp_r)
            }
            BinopTerm::Exponent => ExpTerm::of_pow_exp(anchor_ctx, collisions, op, exp_l, exp_r),
        }
    }

    /// Renders exponentiation as a superscript on the base.
    fn of_pow_exp(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        op: BinOp,
        exp_l: &Exp,
        exp_r: &Exp,
    ) -> Result<ExpTerm> {
        let prec = precedence::of_binop(op);
        let term_l = ExpTerm::of_exp(anchor_ctx, collisions, exp_l)?;
        let term_r = ExpTerm::of_exp(anchor_ctx, collisions, exp_r)?;
        let tex_l = Doc::of_nested_exp(prec, Side::Left, term_l);
        let tex_r = Doc::of_nested_exp(prec, Side::Right, term_r);
        let tex = Doc::sup(tex_l, tex_r);
        Ok(ExpTerm::new(tex, Category::Power))
    }

    // - Comparison expressions
    //
    //   $(x <= y)   -> \mathsf{x} \le \mathsf{y}

    fn of_cmp_exp(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        exp_l: &Exp,
        op: CmpOp,
        exp_r: &Exp,
    ) -> Result<ExpTerm> {
        let prec = precedence::of_cmpop(op);
        let tex_op = Doc::of_cmpop(op);
        ExpTerm::of_binary_exp(anchor_ctx, collisions, prec, tex_op, exp_l, exp_r)
    }

    // - Empty-sequence expressions
    //
    //   eps   -> \epsilon

    fn of_eps_exp() -> ExpTerm {
        let tex = Doc::Fixed(Symbol::Epsilon);
        ExpTerm::atomic(tex)
    }

    // - List expressions
    //
    //   [x, y]   -> \left[\mathsf{x}, \mathsf{y}\right]

    fn of_list_exp(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        exps: &[Exp],
    ) -> Result<ExpTerm> {
        let texs = Doc::of_exps(anchor_ctx, collisions, exps)?;
        let tex_elems = Doc::layout_group_soft_comma_separated(texs);
        let tex = Doc::delimited(Delimiter::Bracket, tex_elems);
        Ok(ExpTerm::atomic(tex))
    }

    // - Cons expressions
    //
    //   x :: xs   -> \mathsf{x} \mathbin{::} \mathsf{xs}

    fn of_cons_exp(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        exp_l: &Exp,
        exp_r: &Exp,
    ) -> Result<ExpTerm> {
        let tex_op = Doc::mathbin(Doc::Fixed(Symbol::DoubleColon));
        ExpTerm::of_binary_exp(anchor_ctx, collisions, precedence::CONS, tex_op, exp_l, exp_r)
    }

    // - Concatenation expressions
    //
    //   xs ++ ys   -> \mathsf{xs} \mathbin{+\!\!+} \mathsf{ys}

    fn of_cat_exp(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        exp_l: &Exp,
        exp_r: &Exp,
    ) -> Result<ExpTerm> {
        let tex_op = Doc::mathbin(Doc::Fixed(Symbol::Cat));
        ExpTerm::of_binary_exp(anchor_ctx, collisions, precedence::CAT, tex_op, exp_l, exp_r)
    }

    // - Index expressions
    //
    //   xs[i]   -> \mathsf{xs}\left[\mathsf{i}\right]

    fn of_idx_exp(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        exp_base: &Exp,
        exp_idx: &Exp,
    ) -> Result<ExpTerm> {
        let tex_suffix = Doc::of_idx_suffix(anchor_ctx, collisions, exp_idx)?;
        ExpTerm::of_postfix_exp(anchor_ctx, collisions, exp_base, tex_suffix)
    }

    // - Slice expressions
    //
    //   xs[i : n]   -> \mathsf{xs}\left[\mathsf{i} : \mathsf{n}\right]

    fn of_slice_exp(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        exp_base: &Exp,
        exp_idx: &Exp,
        exp_len: &Exp,
    ) -> Result<ExpTerm> {
        let tex_suffix = Doc::of_slice_suffix(anchor_ctx, collisions, exp_idx, exp_len)?;
        ExpTerm::of_postfix_exp(anchor_ctx, collisions, exp_base, tex_suffix)
    }

    // - Length expressions
    //
    //   |xs|   -> \left|\mathsf{xs}\right|

    fn of_len_exp(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        exp: &Exp,
    ) -> Result<ExpTerm> {
        let tex_exp = Doc::of_exp(anchor_ctx, collisions, exp)?;
        let tex = Doc::delimited(Delimiter::Bar, tex_exp);
        Ok(ExpTerm::new(tex, Category::Unary))
    }

    // - Membership expressions
    //
    //   x <- xs   -> \mathsf{x} \in \mathsf{xs}

    fn of_mem_exp(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        exp_l: &Exp,
        exp_r: &Exp,
    ) -> Result<ExpTerm> {
        let tex_op = Doc::Fixed(Symbol::In);
        ExpTerm::of_binary_exp(anchor_ctx, collisions, precedence::COMPARISON, tex_op, exp_l, exp_r)
    }
}

impl Doc {
    // - Record expressions
    //
    //   {A x, B y}   -> \left\{\mathsf{A} \mathsf{x}, \mathsf{B} \mathsf{y}\right\}

    fn of_exp_field(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        atom: &Atom,
        exp: &Exp,
    ) -> Result<Doc> {
        let tex_atom = Doc::of_atom(atom);
        let tex_exp = Doc::of_exp(anchor_ctx, collisions, exp)?;
        let tex_field = Doc::concat_spaced(vec![tex_atom, tex_exp]);
        Ok(tex_field)
    }
}

impl ExpTerm {
    fn of_str_exp(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        exp_fields: &[(Atom, Exp)],
    ) -> Result<ExpTerm> {
        let texs = exp_fields
            .iter()
            .map(|(atom, exp)| Doc::of_exp_field(anchor_ctx, collisions, atom, exp))
            .collect::<Result<Vec<_>>>()?;
        let tex_fields = Doc::layout_group_soft_comma_separated(texs);
        let tex = Doc::delimited(Delimiter::Brace, tex_fields);
        Ok(ExpTerm::atomic(tex))
    }

    // - Field-access expressions
    //
    //   x.A   -> {\mathsf{x}}_{\mathsf{A}}

    /// Attaches a visible field as a subscript of its base.
    fn of_dot_exp(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        exp_base: &Exp,
        atom: &Atom,
    ) -> Result<ExpTerm> {
        let tex_field = Doc::of_atom(atom);
        // An invisible field preserves the preceding path without a dot
        if tex_field.is_empty() {
            return ExpTerm::of_exp(anchor_ctx, collisions, exp_base);
        }
        let term_base = ExpTerm::of_exp(anchor_ctx, collisions, exp_base)?;
        let tex_base = Doc::of_nested_exp(precedence::POSTFIX, Side::Left, term_base);
        let tex = Doc::sub(tex_base, tex_field);
        Ok(ExpTerm::new(tex, Category::Postfix))
    }

    // - Update expressions
    //
    //   x[.A = y]   -> \mathsf{x}\left[\mathsf{A} = \mathsf{y}\right]

    fn of_upd_exp(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        exp_base: &Exp,
        path: &Path,
        exp_field: &Exp,
    ) -> Result<ExpTerm> {
        let tex_path = Doc::of_path(anchor_ctx, collisions, path)?;
        let tex_field = Doc::of_exp(anchor_ctx, collisions, exp_field)?;
        let tex_body = Doc::concat_spaced(vec![tex_path, Doc::Fixed(Symbol::Equal), tex_field]);
        let tex_suffix = Doc::delimited(Delimiter::Bracket, tex_body);
        ExpTerm::of_postfix_exp(anchor_ctx, collisions, exp_base, tex_suffix)
    }

    // - Parenthesized expressions
    //
    //   (x)   -> \left(\mathsf{x}\right)

    fn of_paren_exp(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        exp: &Exp,
    ) -> Result<ExpTerm> {
        let tex_exp = Doc::of_exp(anchor_ctx, collisions, exp)?;
        let tex = Doc::parenthesized(tex_exp);
        Ok(ExpTerm::atomic(tex))
    }

    // - Tuple expressions
    //
    //   (x, y)   -> \left(\mathsf{x}, \mathsf{y}\right)

    fn of_tuple_exp(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        exps: &[Exp],
    ) -> Result<ExpTerm> {
        let texs = Doc::of_exps(anchor_ctx, collisions, exps)?;
        let tex_elems = Doc::layout_group_soft_comma_separated(texs);
        let tex = Doc::parenthesized(tex_elems);
        Ok(ExpTerm::atomic(tex))
    }

    // - Function calls
    //
    //   $g(x, y), with anchor g   -> \href{#g}{\mathrm{g}}\left(\mathsf{x}, \mathsf{y}\right)

    /// Links the function name when its anchor resolves.
    fn of_call_exp(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        name_def: &Name,
        targs: &[Targ],
        args: &[Arg],
    ) -> Result<ExpTerm> {
        let anchor = anchor_of_func(anchor_ctx, name_def);
        let tex_name = Doc::of_defname(name_def);
        let tex_name = Doc::of_link(&name_def.id().span, anchor.as_deref(), tex_name)?;
        let tex_targs = Doc::of_targs(collisions, targs);
        let tex_args = Doc::of_args(anchor_ctx, collisions, args)?;
        let tex = Doc::concat(vec![tex_name, tex_targs, tex_args]);
        Ok(ExpTerm::atomic(tex))
    }

    // - Iterated expressions
    //
    //   x*   -> {\mathsf{x}}^{\ast}
    //   x?   -> {\mathsf{x}}^{?}

    fn of_iter_exp(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        exp: &Exp,
        iter: Iter,
    ) -> Result<ExpTerm> {
        let term = ExpTerm::of_exp(anchor_ctx, collisions, exp)?;
        let tex_base = Doc::of_nested_exp(precedence::POSTFIX, Side::Left, term);
        let tex_iter = Doc::of_iter(iter);
        let tex = Doc::sup(tex_base, tex_iter);
        Ok(ExpTerm::new(tex, Category::Postfix))
    }

    // - Subtype expressions
    //
    //   x <: nat   -> \mathsf{x} \mathrel{<:} \mathbb{N}

    fn of_sub_exp(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        exp: &Exp,
        plain_typ: &PlainTyp,
    ) -> Result<ExpTerm> {
        let term = ExpTerm::of_exp(anchor_ctx, collisions, exp)?;
        let tex_l = Doc::of_nested_exp(precedence::SUBTYPE, Side::Left, term);
        let tex_op = Doc::of_rel_symbols(Symbol::Less, Symbol::Colon);
        let tex_r = Doc::of_plaintyp(collisions, plain_typ);
        let tex = Doc::of_breakable_infix(tex_l, tex_op, tex_r);
        Ok(ExpTerm::new(tex, Category::Colon))
    }

    // - Atom expressions
    //
    //   IF   -> \mathsf{IF}

    fn of_atom_exp(atom: &Atom) -> ExpTerm {
        let tex = Doc::of_atom(atom);
        ExpTerm::atomic(tex)
    }

    // - Expression sequences
    //
    //   A x   -> \mathsf{A}\,\mathsf{x}

    /// Packs notation terms with thin spaces and right-operand parenthesization.
    fn of_seq_exp(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        exps: &[Exp],
    ) -> Result<ExpTerm> {
        let texs = exps
            .iter()
            .map(|exp| {
                let term = ExpTerm::of_exp(anchor_ctx, collisions, exp)?;
                let tex = Doc::of_nested_exp(precedence::SEQUENCE, Side::Right, term);
                Ok(tex)
            })
            .collect::<Result<Vec<_>>>()?;
        let tex = Doc::fill(0, Doc::ThinSpace, texs);
        Ok(ExpTerm::new(tex, Category::Sequence))
    }
}

// - Infix expressions
//
//   p |- e      -> \mathsf{p} \mathrel{\vdash} \mathsf{e}
//   x ->_ n y   -> \mathsf{x} {\to}_{\mathsf{n}} \mathsf{y}

impl ExpTerm {
    /// Keeps the right operand that a subscripted arrow leaves after its subscript.
    fn of_arrow_operand(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        exp_r: &Exp,
    ) -> Result<ExpTerm> {
        match &exp_r.node {
            // Preserve the sequence category even when its tail is empty
            ExpKind::Seq(exps) => match exps.split_first() {
                Some((_, exps_tail)) => ExpTerm::of_seq_exp(anchor_ctx, collisions, exps_tail),
                None => Ok(ExpTerm::atomic(Doc::Empty)),
            },
            // A singleton right operand becomes only a subscript
            _ => Ok(ExpTerm::atomic(Doc::Empty)),
        }
    }
}

impl Doc {
    /// Moves the first right-hand term of a subscripted arrow into its subscript.
    fn of_arrow_subscript(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        tex_op: Doc,
        exp_r: &Exp,
    ) -> Result<Doc> {
        let exp_sub = match &exp_r.node {
            ExpKind::Seq(exps) => {
                // An empty sequence leaves the arrow without a subscript
                let Some((exp_sub, _)) = exps.split_first() else {
                    return Ok(tex_op);
                };
                exp_sub
            }
            _ => exp_r,
        };
        let tex_sub = Doc::of_exp(anchor_ctx, collisions, exp_sub)?;
        Ok(Doc::sub(tex_op, tex_sub))
    }
}

impl ExpTerm {
    /// Renders notation infix, with arrow subscripts split from the right operand.
    fn of_infix_exp(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        exp_l: &Exp,
        atom: &Atom,
        exp_r: &Exp,
    ) -> Result<ExpTerm> {
        let prec = precedence::of_infix(&atom.node);
        let term_l = ExpTerm::of_exp(anchor_ctx, collisions, exp_l)?;
        let tex_atom = Doc::of_atom(atom);
        let is_subscripted = matches!(atom.node, AtomKind::ArrowSub | AtomKind::DoubleArrowSub);
        // Subscripted arrows consume the first right-hand term
        let term_r = if is_subscripted {
            ExpTerm::of_arrow_operand(anchor_ctx, collisions, exp_r)?
        } else {
            ExpTerm::of_exp(anchor_ctx, collisions, exp_r)?
        };
        let tex_op = if is_subscripted {
            Doc::of_arrow_subscript(anchor_ctx, collisions, tex_atom, exp_r)?
        } else {
            tex_atom
        };
        // Apply the original operator precedence to the visible operands
        let tex_l = Doc::of_nested_exp(prec, Side::Left, term_l);
        let tex_r = Doc::of_nested_exp(prec, Side::Right, term_r);
        let tex = Doc::of_breakable_infix(tex_l, tex_op, tex_r);
        Ok(ExpTerm::new(tex, prec.category))
    }

    // - Bracketed expressions
    //
    //   `[ x `]   -> \left[\mathsf{x}\right]

    fn of_brack_exp(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        atom_l: &Atom,
        exp: &Exp,
        atom_r: &Atom,
    ) -> Result<ExpTerm> {
        let tex_body = Doc::of_exp(anchor_ctx, collisions, exp)?;
        let tex = Doc::of_bracket(atom_l, tex_body, atom_r);
        Ok(ExpTerm::atomic(tex))
    }
}

// == Paths

impl Doc {
    // - Path
    //
    //   x[.A[i] = y]   -> \mathsf{x}\left[\mathsf{A}\left[\mathsf{i}\right] = \mathsf{y}\right]

    /// Renders update paths, omitting the dot before a root field.
    fn of_path(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        path: &Path,
    ) -> Result<Doc> {
        match &path.node {
            PathKind::Root => Ok(Doc::of_root_path()),
            PathKind::Idx(path, exp_idx) => Doc::of_idx_path(anchor_ctx, collisions, path, exp_idx),
            PathKind::Slice(path, exp_idx, exp_len) => {
                Doc::of_slice_path(anchor_ctx, collisions, path, exp_idx, exp_len)
            }
            PathKind::Dot(path, atom) => Doc::of_dot_path(anchor_ctx, collisions, path, atom),
        }
    }

    // - Root paths
    //
    //   Root   -> Empty

    fn of_root_path() -> Doc {
        Doc::Empty
    }

    // - Index paths
    //
    //   .A[i]   -> \mathsf{A}\left[\mathsf{i}\right]

    fn of_idx_path(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        path: &Path,
        exp_idx: &Exp,
    ) -> Result<Doc> {
        let tex_path = Doc::of_path(anchor_ctx, collisions, path)?;
        let tex_suffix = Doc::of_idx_suffix(anchor_ctx, collisions, exp_idx)?;
        let tex = Doc::concat(vec![tex_path, tex_suffix]);
        Ok(tex)
    }

    // - Slice paths
    //
    //   .A[i : n]   -> \mathsf{A}\left[\mathsf{i} : \mathsf{n}\right]

    fn of_slice_path(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        path: &Path,
        exp_idx: &Exp,
        exp_len: &Exp,
    ) -> Result<Doc> {
        let tex_path = Doc::of_path(anchor_ctx, collisions, path)?;
        let tex_suffix = Doc::of_slice_suffix(anchor_ctx, collisions, exp_idx, exp_len)?;
        let tex = Doc::concat(vec![tex_path, tex_suffix]);
        Ok(tex)
    }

    // - Field paths
    //
    //   .A     -> \mathsf{A}
    //   .A.B   -> \mathsf{A}.\mathsf{B}

    fn of_dot_path(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        path: &Path,
        atom: &Atom,
    ) -> Result<Doc> {
        let tex_field = Doc::of_atom(atom);
        // A root field has no preceding path to separate
        if matches!(path.node, PathKind::Root) {
            return Ok(tex_field);
        }
        let tex_path = Doc::of_path(anchor_ctx, collisions, path)?;
        // An invisible field preserves the preceding path without a dot
        if tex_field.is_empty() {
            return Ok(tex_path);
        }
        let tex = Doc::concat(vec![tex_path, Doc::Fixed(Symbol::Dot), tex_field]);
        Ok(tex)
    }
}

// == Arguments and parameters

impl Doc {
    // - Type parameters
    //
    //   <T, U>   -> \left\langle\mathsf{T}, \mathsf{U}\right\rangle

    fn of_tparams(tparams: &[TParam]) -> Doc {
        if tparams.is_empty() {
            return Doc::Empty;
        }
        let texs = tparams.iter().map(Doc::of_typid).collect();
        let tex_tparams = Doc::layout_group_soft_comma_separated(texs);
        Doc::delimited(Delimiter::Angle, tex_tparams)
    }

    // - Arguments
    //
    //   (x, y)   -> \left(\mathsf{x}, \mathsf{y}\right)

    fn of_arg(anchor_ctx: &AnchorContext<'_>, collisions: &Collisions, arg: &Arg) -> Result<Doc> {
        match &arg.node {
            ArgKind::Exp(exp) => Doc::of_exp(anchor_ctx, collisions, exp),
            ArgKind::Def(name_def) => Ok(Doc::of_defname(name_def)),
        }
    }

    fn of_args(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        args: &[Arg],
    ) -> Result<Doc> {
        let texs = args
            .iter()
            .map(|arg| Doc::of_arg(anchor_ctx, collisions, arg))
            .collect::<Result<Vec<_>>>()?;
        let tex_args = Doc::layout_group_soft_comma_separated(texs);
        let tex = Doc::parenthesized(tex_args);
        Ok(tex)
    }

    // - Parameters
    //
    //   (nat, def $h(nat) : nat)   -> \left(\mathbb{N}, \mathrm{h}\left(\mathbb{N}\right) : \mathbb{N}\right)

    fn of_param(collisions: &Collisions, param: &Param) -> Doc {
        match &param.node {
            ParamKind::Exp(plain_typ) => Doc::of_plaintyp(collisions, plain_typ),
            ParamKind::Def(id, tparams, params, plain_typ) => Doc::of_func_signature(
                collisions,
                Doc::of_defid(id),
                tparams,
                params,
                plain_typ,
                None,
            ),
        }
    }

    fn of_params(collisions: &Collisions, params: &[Param]) -> Doc {
        let texs = params
            .iter()
            .map(|item| Doc::of_param(collisions, item))
            .collect();
        let tex_params = Doc::layout_group_soft_comma_separated(texs);
        Doc::parenthesized(tex_params)
    }
}

// == Premises

impl Doc {
    // - Premise
    //
    //   -- if x = y      -> \mathsf{x} = \mathsf{y}
    //   -- var z : nat   -> \mathsf{z} : \mathbb{N}
    //   -- otherwise     -> \mathrm{otherwise}

    /// Renders one premise; relation references link to their anchors.
    fn of_prem(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        prem: &Prem,
    ) -> Result<Doc> {
        match &prem.node {
            PremKind::Var(VarPrem { id, plain_typ }) => {
                Ok(Doc::of_var_prem(collisions, id, plain_typ))
            }
            PremKind::Rule(RulePrem { name, exp }) => {
                Doc::of_rule_prem(anchor_ctx, collisions, name, exp)
            }
            PremKind::RuleNot(RuleNotPrem { name, exp }) => {
                Doc::of_rule_not_prem(anchor_ctx, collisions, name, exp)
            }
            PremKind::If(IfPrem { exp }) => Doc::of_exp(anchor_ctx, collisions, exp),
            PremKind::Else => Ok(Doc::of_else_prem()),
            PremKind::Iter(IterPrem { prem, iter }) => {
                Doc::of_iter_prem(anchor_ctx, collisions, prem, *iter)
            }
            PremKind::Debug(DebugPrem { exp }) => Doc::of_debug_prem(anchor_ctx, collisions, exp),
        }
    }

    /// Renders premises as conditions and as notes set beside them,
    /// dropping those with no visible content.
    ///
    /// `-- var z : nat -- if x = y -- otherwise` gives conditions `[x = y]`
    /// and notes `[z : nat, otherwise]`.
    fn of_prems(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        prems: &[Prem],
    ) -> Result<(Vec<Doc>, Vec<Doc>)> {
        // Declarations and otherwise qualify the whole rule or clause, not one step
        let (mut prems_side, prems_condition): (Vec<&Prem>, Vec<&Prem>) = prems
            .iter()
            .partition(|prem| matches!(prem.node, PremKind::Var(_) | PremKind::Else));
        // Declarations come first, otherwise last
        prems_side.sort_by_key(|prem| matches!(prem.node, PremKind::Else));
        let of_visible_prems = |prems: Vec<&Prem>| -> Result<Vec<Doc>> {
            let texs = prems
                .into_iter()
                .map(|prem| Doc::of_prem(anchor_ctx, collisions, prem))
                .collect::<Result<Vec<_>>>()?;
            Ok(texs.into_iter().filter(|tex| !tex.is_empty()).collect())
        };
        let texs_condition = of_visible_prems(prems_condition)?;
        let texs_side = of_visible_prems(prems_side)?;
        Ok((texs_condition, texs_side))
    }

    /// Stacks the notes beside a rule or clause, two quads after it.
    ///
    /// `[otherwise]` gives `\quad \quad \mathrm{otherwise}`; no notes give nothing.
    fn of_side_prems(texs_side: Vec<Doc>) -> Doc {
        let tex_side = Doc::left_stack(texs_side);
        if tex_side.is_empty() {
            Doc::Empty
        } else {
            Doc::concat_spaced(vec![Doc::Quad, Doc::Quad, tex_side])
        }
    }

    // - Variable premises
    //
    //   -- var z : nat   -> \mathsf{z} : \mathbb{N}

    fn of_var_prem(collisions: &Collisions, id: &Id, plain_typ: &PlainTyp) -> Doc {
        let tex_var = Doc::of_varid(id);
        let tex_typ = Doc::of_plaintyp(collisions, plain_typ);
        Doc::concat_spaced(vec![tex_var, Doc::Fixed(Symbol::Colon), tex_typ])
    }

    // - Relation premises
    //
    //   -- Sub: x <: y, with anchor Sub   -> \href{#Sub}{\mathsf{x} \mathrel{<:} \mathsf{y}}

    fn of_rule_prem(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        name_rel: &Name,
        exp: &Exp,
    ) -> Result<Doc> {
        let anchor = anchor_of_rel(anchor_ctx, name_rel);
        let tex_exp = Doc::of_exp(anchor_ctx, collisions, exp)?;
        Doc::of_link(&name_rel.id().span, anchor.as_deref(), tex_exp)
    }

    // - Negated relation premises
    //
    //   -- Eval:/ p |- e : t, with anchor Eval
    //   -> \neg \href{#Eval}{\left(\mathsf{p} \mathrel{\vdash} \mathsf{e} : \mathsf{t}\right)}

    fn of_rule_not_prem(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        name_rel: &Name,
        exp: &Exp,
    ) -> Result<Doc> {
        let anchor = anchor_of_rel(anchor_ctx, name_rel);
        let term = ExpTerm::of_exp(anchor_ctx, collisions, exp)?;
        let tex_exp = Doc::of_nested_exp(precedence::UNARY, Side::Right, term);
        let tex_exp = Doc::of_link(&name_rel.id().span, anchor.as_deref(), tex_exp)?;
        let tex = Doc::concat_spaced(vec![Doc::Fixed(Symbol::Neg), tex_exp]);
        Ok(tex)
    }

    // - Otherwise premises
    //
    //   -- otherwise   -> \mathrm{otherwise}

    fn of_else_prem() -> Doc {
        Doc::Styled(Style::Mathrm, "otherwise".to_owned())
    }

    // - Iterated premises
    //
    //   -- (if x)*   -> {\left(\mathsf{x}\right)}^{\ast}

    /// Parenthesizes a premise before its iteration unless it is already iterated.
    fn of_iter_prem(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        prem: &Prem,
        iter: Iter,
    ) -> Result<Doc> {
        let tex_prem = Doc::of_prem(anchor_ctx, collisions, prem)?;
        let tex_base = if matches!(prem.node, PremKind::Iter(_)) {
            tex_prem
        } else {
            Doc::parenthesized(tex_prem)
        };
        let tex_iter = Doc::of_iter(iter);
        let tex = Doc::sup(tex_base, tex_iter);
        Ok(tex)
    }

    // - Debug premises
    //
    //   -- debug x   -> \mathrm{debug} \mathsf{x}

    fn of_debug_prem(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        exp: &Exp,
    ) -> Result<Doc> {
        let tex_debug = Doc::Styled(Style::Mathrm, "debug".to_owned());
        let tex_exp = Doc::of_exp(anchor_ctx, collisions, exp)?;
        let tex = Doc::concat_spaced(vec![tex_debug, tex_exp]);
        Ok(tex)
    }
}

// == Definition annotations
//
//   Doc::of_annotated(\mathsf{t}, "syntax")   -> \mathsf{t} \quad \text{syntax}

impl Doc {
    /// Appends a definition-kind label after a quad.
    fn of_annotated(tex_body: Doc, annotation: &str) -> Doc {
        let tex_annotation = Doc::Styled(Style::Text, annotation.to_owned());
        Doc::concat_spaced(vec![tex_body, Doc::Quad, tex_annotation])
    }
}

// == Syntax definitions

impl Doc {
    // - External syntax definition
    //
    //   extern syntax t   -> \mathsf{t} \quad \text{external syntax}

    fn of_extern_syntax_def(qid: &QId) -> Doc {
        let tex_name = Doc::of_typqid(qid);
        Doc::of_annotated(tex_name, "external syntax")
    }

    // - Syntax definition
    //
    //   syntax t = nat   -> \mathsf{t} \mathrel{::=} \mathbb{N}
    //
    //   syntax t = | A | B nat
    //   -> \begin{aligned}
    //      \mathsf{t} & \mathrel{::=} & \mathsf{A} \\
    //       & \mathrel{|} & \mathsf{B}\,\mathbb{N}
    //      \end{aligned}

    /// Aligns variant alternatives beneath their production operator.
    fn of_syntax_def(
        collisions: &Collisions,
        qid: &QId,
        tparams: &[TParam],
        def_typ: &DefTyp,
    ) -> Doc {
        let tex_l = Doc::of_typ_head(qid, tparams);
        let tex_production = Doc::mathrel(Doc::Fixed(Symbol::Production));

        // Non-variant definitions keep their body on the production line
        let DefTypKind::Variant(typ_cases) = &def_typ.node else {
            let tex_r = Doc::of_deftyp(collisions, def_typ);
            return Doc::concat_spaced(vec![tex_l, tex_production, tex_r]);
        };

        // An empty variant denotes the empty set
        let Some((typ_case, typ_cases)) = typ_cases.split_first() else {
            return Doc::concat_spaced(vec![tex_l, tex_production, Doc::Fixed(Symbol::EmptySet)]);
        };

        // Continue each alternative in the operator and body columns
        let tex_case = Doc::of_typ(collisions, &typ_case.typ);
        let mut rows = vec![vec![tex_l, tex_production, tex_case]];
        for typ_case in typ_cases {
            let tex_alternative = Doc::mathrel(Doc::Fixed(Symbol::VerticalBar));
            let tex_case = Doc::of_typ(collisions, &typ_case.typ);
            rows.push(vec![Doc::Empty, tex_alternative, tex_case]);
        }
        Doc::Aligned(rows)
    }
}

// == Meta-variable definitions
//
//   var x : nat   -> \mathsf{x} : \mathbb{N}

impl Doc {
    fn of_var_def(collisions: &Collisions, qid: &QId, plain_typ: &PlainTyp) -> Doc {
        let tex_var = Doc::of_varqid(qid);
        let tex_typ = Doc::of_plaintyp(collisions, plain_typ);
        Doc::concat_spaced(vec![tex_var, Doc::Fixed(Symbol::Colon), tex_typ])
    }
}

// == Relation definitions

impl Doc {
    // - Relation signature
    //
    //   relation Eval: p |- e : t          -> \mathrm{Eval} : \mathsf{p} \mathrel{\vdash} \mathsf{e} : \mathsf{t}
    //   extern relation Eval: p |- e : t   -> ... : \mathsf{t} \quad \text{external}

    fn of_rel_signature(
        collisions: &Collisions,
        qid: &QId,
        not_typ: &NotTyp,
        annotation: Option<&str>,
    ) -> Doc {
        let tex_name = Doc::of_defqid(qid);
        let tex_typ = Doc::of_nottyp(collisions, not_typ);
        let tex_signature = Doc::concat_spaced(vec![tex_name, Doc::Fixed(Symbol::Colon), tex_typ]);
        match annotation {
            None => tex_signature,
            Some(annotation) => Doc::of_annotated(tex_signature, annotation),
        }
    }

    // - External relation definition
    //
    //   extern relation Eval: p |- e : t   -> ... : \mathsf{t} \quad \text{external}

    fn of_extern_rel_def(collisions: &Collisions, qid: &QId, not_typ: &NotTyp) -> Doc {
        Doc::of_rel_signature(collisions, qid, not_typ, Some("external"))
    }

    // - Relation definition
    //
    //   relation Eval: p |- e : t   -> \mathrm{Eval} : \mathsf{p} \mathrel{\vdash} \mathsf{e} : \mathsf{t}

    fn of_rel_def(collisions: &Collisions, qid: &QId, not_typ: &NotTyp) -> Doc {
        Doc::of_rel_signature(collisions, qid, not_typ, None)
    }
}

// - Rule
//
//   rule Eval/ok: p |- e : t -- if x = y -- Sub: x <: y
//   -> LeftStack([Badge("Eval-ok"), Displaystyle(Fraction(Numbered([x = y, x <: y]), p |- e : t))])
//
//   rule Eval/err: p |- e : t -- otherwise
//   -> LeftStack([Badge("Eval-err"), Concat([Displaystyle(Fraction(Empty, p |- e : t)), Quad, Quad, otherwise])])

/// Joins a relation and rule identifier, as in `A#Eval-ok`.
fn text_of_rule_id(qid_rel: &QId, id_rule: &Id) -> String {
    if id_rule.node.is_empty() {
        qid_rel.to_string()
    } else {
        format!("{}-{}", qid_rel.to_string(), id_rule.node)
    }
}

impl Doc {
    /// Places a rule label above its inference fraction and notes to its right.
    ///
    /// Multiple conditions are numbered; declarations and `otherwise` are notes.
    fn of_rule(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        module: &ModId,
        rule: &Rule,
    ) -> Result<Doc> {
        let RuleKind { id_rel, id_rule, exp, prems } = &rule.node;
        let collisions = &collisions.scoped_el(prems);

        // A single condition needs no numbered gutter
        let (mut texs_condition, texs_side) = Doc::of_prems(anchor_ctx, collisions, prems)?;
        let tex_numerator = if texs_condition.len() == 1 {
            texs_condition.remove(0)
        } else {
            Doc::numbered(texs_condition)
        };
        let tex_side = Doc::of_side_prems(texs_side);

        // Resolve the inference fraction in the width the notes leave
        let tex_conclusion = Doc::of_exp(anchor_ctx, collisions, exp)?;
        let tex_fraction = Doc::fraction(tex_numerator, tex_conclusion);
        let tex_fraction = Doc::displaystyle(tex_fraction);
        let width_fraction = WIDTH_LAYOUT.saturating_sub(width::flat(&tex_side));
        let tex_fraction = layout::resolve(width_fraction, &tex_fraction);
        let tex_fraction = Doc::concat_spaced(vec![tex_fraction, tex_side]);

        // Keep the full rule identifier in the badge above the inference rule
        let qid_rel = QId::new(module.clone(), id_rel.clone());
        let text_badge = text_of_rule_id(&qid_rel, id_rule);
        let tex_badge = Doc::badge(text_badge);
        let tex = Doc::left_stack(vec![tex_badge, tex_fraction]);
        Ok(tex)
    }

    // - Rule group definition
    //
    //   []                 -> \mathrm{Eval} : \varnothing \quad \text{rules}
    //   [rule]             -> the rule alone
    //   [rule_a, rule_b]   -> Gathered([Line(rule_a), Gap, Line(rule_b)])

    /// Separates multiple inference rules while retaining empty-group annotations.
    fn of_rulegroup(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        qid_rel: &QId,
        id_group: &Id,
        rules: &[Rule],
    ) -> Result<Doc> {
        match rules {
            // An empty rule group remains visible as a named empty set
            [] => {
                let text_name = text_of_rule_id(qid_rel, id_group);
                let tex_name = Doc::Styled(Style::Mathrm, text_name);
                let tex_empty = Doc::concat_spaced(vec![
                    tex_name,
                    Doc::Fixed(Symbol::Colon),
                    Doc::Fixed(Symbol::EmptySet),
                ]);
                Ok(Doc::of_annotated(tex_empty, "rules"))
            }
            // A single rule has no surrounding gathered document
            [rule] => Doc::of_rule(anchor_ctx, collisions, &qid_rel.module, rule),
            // Multiple rules receive one gap between their blocks
            rules => {
                let mut blocks = Vec::new();
                for rule in rules {
                    if !blocks.is_empty() {
                        blocks.push(Block::Gap);
                    }
                    let tex_rule = Doc::of_rule(anchor_ctx, collisions, &qid_rel.module, rule)?;
                    blocks.push(Block::Line(tex_rule));
                }
                Ok(Doc::gathered(blocks))
            }
        }
    }
}

// == Meta-function definitions

impl Doc {
    // - Function signature
    //
    //   dec $g<T>(nat) : T         -> \mathrm{g}\left\langle\mathsf{T}\right\rangle\left(\mathbb{N}\right) : \mathsf{T}
    //   extern dec $g(nat) : nat   -> \mathrm{g}\left(\mathbb{N}\right) : \mathbb{N} \quad \text{external}

    fn of_func_signature(
        collisions: &Collisions,
        tex_name: Doc,
        tparams: &[TParam],
        params: &[Param],
        plain_typ: &PlainTyp,
        annotation: Option<&str>,
    ) -> Doc {
        let tex_tparams = Doc::of_tparams(tparams);
        let tex_params = Doc::of_params(collisions, params);
        let tex_head = Doc::concat(vec![tex_name, tex_tparams, tex_params]);
        let tex_result = Doc::of_plaintyp(collisions, plain_typ);
        let tex_signature =
            Doc::concat_spaced(vec![tex_head, Doc::Fixed(Symbol::Colon), tex_result]);
        match annotation {
            None => tex_signature,
            Some(annotation) => Doc::of_annotated(tex_signature, annotation),
        }
    }

    // - External function declaration
    //
    //   extern dec $g(nat) : nat   -> \mathrm{g}\left(\mathbb{N}\right) : \mathbb{N} \quad \text{external}

    fn of_extern_dec_def(
        collisions: &Collisions,
        qid: &QId,
        tparams: &[TParam],
        params: &[Param],
        plain_typ: &PlainTyp,
    ) -> Doc {
        Doc::of_func_signature(
            collisions,
            Doc::of_defqid(qid),
            tparams,
            params,
            plain_typ,
            Some("external"),
        )
    }

    // - Builtin function declaration
    //
    //   builtin dec $g(nat) : nat   -> \mathrm{g}\left(\mathbb{N}\right) : \mathbb{N} \quad \text{builtin}

    fn of_builtin_dec_def(
        collisions: &Collisions,
        qid: &QId,
        tparams: &[TParam],
        params: &[Param],
        plain_typ: &PlainTyp,
    ) -> Doc {
        Doc::of_func_signature(
            collisions,
            Doc::of_defqid(qid),
            tparams,
            params,
            plain_typ,
            Some("builtin"),
        )
    }

    // - Table function declaration
    //
    //   tbl dec $g(nat) : nat   -> \mathrm{g}\left(\mathbb{N}\right) : \mathbb{N} \quad \text{table}

    fn of_table_dec_def(
        collisions: &Collisions,
        qid: &QId,
        params: &[Param],
        plain_typ: &PlainTyp,
    ) -> Doc {
        Doc::of_func_signature(
            collisions,
            Doc::of_defqid(qid),
            &[],
            params,
            plain_typ,
            Some("table"),
        )
    }

    // - Function declaration
    //
    //   dec $g(nat) : nat   -> \mathrm{g}\left(\mathbb{N}\right) : \mathbb{N}

    fn of_func_dec_def(
        collisions: &Collisions,
        qid: &QId,
        tparams: &[TParam],
        params: &[Param],
        plain_typ: &PlainTyp,
    ) -> Doc {
        Doc::of_func_signature(collisions, Doc::of_defqid(qid), tparams, params, plain_typ, None)
    }

    // - Table function definition
    //
    //   tbl def $g = | x => y | z => w
    //   -> \begin{aligned}
    //      \mathrm{g}\left(\mathsf{x}\right) & \mapsto & \mathsf{y} \\
    //      \mathrm{g}\left(\mathsf{z}\right) & \mapsto & \mathsf{w}
    //      \end{aligned}

    /// Renders one table row as a parenthesized pattern mapped to its result.
    fn of_table_row(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        qid: &QId,
        row: &TableRow,
    ) -> Result<Vec<Doc>> {
        let tex_pattern = Doc::of_exp(anchor_ctx, collisions, &row.node.exp_pattern)?;
        let tex_pattern = Doc::parenthesized(tex_pattern);
        let tex_name = Doc::of_defqid(qid);
        let tex_l = Doc::concat(vec![tex_name, tex_pattern]);
        let tex_r = Doc::of_exp(anchor_ctx, collisions, &row.node.exp_body)?;
        Ok(vec![tex_l, Doc::Fixed(Symbol::Mapsto), tex_r])
    }

    /// Renders table rows in aligned mapsto rows.
    fn of_table(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        qid: &QId,
        rows: &[TableRow],
    ) -> Result<Doc> {
        // Empty tables retain their name and declaration category
        if rows.is_empty() {
            let tex_name = Doc::of_defqid(qid);
            let tex_empty = Doc::concat_spaced(vec![
                tex_name,
                Doc::Fixed(Symbol::Colon),
                Doc::Fixed(Symbol::EmptySet),
            ]);
            return Ok(Doc::of_annotated(tex_empty, "table"));
        }
        let rows_aligned = rows
            .iter()
            .map(|row| Doc::of_table_row(anchor_ctx, collisions, qid, row))
            .collect::<Result<Vec<_>>>()?;
        Ok(Doc::Aligned(rows_aligned))
    }
}

// - Defined function definition
//
//   def $g(x) = y -- if x = y
//   -> \mathrm{g}\left(\mathsf{x}\right) & = & \mathsf{y} \quad \text{if}\,\mathsf{x} = \mathsf{y}
//
//   def $g(x) = z -- otherwise
//   -> \mathrm{g}\left(\mathsf{x}\right) & = & \mathsf{z} \quad \quad \mathrm{otherwise}
//
//   A clause wider than 80 columns moves its condition to a spanning row below.

/// Layout of one function clause.
enum LayoutFunc {
    /// Equation with its condition inline, as one row.
    Single(Vec<Doc>),
    /// Equation row followed by its condition on a spanning row.
    Multi(Vec<Doc>, Doc),
}

impl LayoutFunc {
    /// Moves a condition below its equation only when the inline form exceeds width 80.
    fn of_func_def(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        module: &ModId,
        def: &FuncDef,
    ) -> Result<LayoutFunc> {
        let collisions = &collisions.scoped_el(&def.prems);
        let tex_name = Doc::of_defqid(&QId::new(module.clone(), def.id.clone()));
        let tex_tparams = Doc::of_tparams(&def.tparams);
        let tex_args = Doc::of_args(anchor_ctx, collisions, &def.args)?;
        let tex_l = Doc::concat(vec![tex_name, tex_tparams, tex_args]);
        let tex_body = Doc::of_exp(anchor_ctx, collisions, &def.exp)?;
        let (texs_condition, texs_side) = Doc::of_prems(anchor_ctx, collisions, &def.prems)?;
        let tex_side = Doc::of_side_prems(texs_side);

        // Measure the full inline equation before choosing a continuation layout
        let tex_prem = match texs_condition.as_slice() {
            [] => Doc::Empty,
            [tex] => tex.clone(),
            texs => Doc::numbered(texs.to_vec()),
        };
        let tex_r = if texs_condition.is_empty() {
            tex_body.clone()
        } else {
            let tex_if = Doc::Styled(Style::Text, "if".to_owned());
            let tex_condition = Doc::concat_juxtaposed(vec![tex_if, tex_prem.clone()]);
            Doc::concat_spaced(vec![tex_body.clone(), Doc::Quad, tex_condition])
        };
        let tex_r = Doc::concat_spaced(vec![tex_r, tex_side.clone()]);
        let docs_inline = vec![tex_l.clone(), Doc::Fixed(Symbol::Equal), tex_r];
        let tex_inline = Doc::Aligned(vec![docs_inline.clone()]);
        if width::flat(&tex_inline) <= WIDTH_LAYOUT {
            return Ok(LayoutFunc::Single(docs_inline));
        }

        // Resolve the two sides before placing a condition on its own spanning row
        let tex_l = layout::resolve(WIDTH_LAYOUT, &tex_l);
        let tex_body = layout::resolve(WIDTH_LAYOUT, &tex_body);
        // Without a condition row the notes follow the body
        if texs_condition.is_empty() {
            let tex_body = Doc::concat_spaced(vec![tex_body, tex_side]);
            let docs = vec![tex_l, Doc::Fixed(Symbol::Equal), tex_body];
            return Ok(LayoutFunc::Single(docs));
        }
        let docs = vec![tex_l, Doc::Fixed(Symbol::Equal), tex_body];

        // Reserve the prefix and note widths when breaking the premise block
        let tex_if = Doc::Styled(Style::Text, "if".to_owned());
        let tex_prefix = Doc::concat(vec![Doc::Quad, tex_if, Doc::ThinSpace]);
        let width_prem =
            (WIDTH_LAYOUT - width::flat(&tex_prefix)).saturating_sub(width::flat(&tex_side));
        let tex_prem = layout::resolve(width_prem, &tex_prem);
        let tex_condition = Doc::concat(vec![tex_prefix, tex_prem]);
        let tex_condition = Doc::layout_group(tex_condition);
        let tex_condition = Doc::concat_spaced(vec![tex_condition, tex_side]);
        Ok(LayoutFunc::Multi(docs, tex_condition))
    }
}

impl GridRow {
    fn of_layout_func(layout_func: LayoutFunc) -> Vec<GridRow> {
        match layout_func {
            LayoutFunc::Single(docs) => vec![GridRow::Cells(docs)],
            LayoutFunc::Multi(docs, doc) => {
                vec![GridRow::Cells(docs), GridRow::Spanning(doc)]
            }
        }
    }
}

impl Doc {
    /// Aligns clauses together, with wide conditions spanning beneath each clause.
    fn of_layout_funcs(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        module: &ModId,
        defs_func: &[&FuncDef],
    ) -> Result<Doc> {
        let layouts_func = defs_func
            .iter()
            .map(|def_func| LayoutFunc::of_func_def(anchor_ctx, collisions, module, def_func))
            .collect::<Result<Vec<_>>>()?;
        let has_condition_below = layouts_func
            .iter()
            .any(|layout_func| matches!(layout_func, LayoutFunc::Multi(..)));

        // Separate consecutive clauses by one gap
        let mut rows = Vec::new();
        for layout_func in layouts_func {
            if !rows.is_empty() {
                rows.push(GridRow::Gap);
            }
            let rows_func = GridRow::of_layout_func(layout_func);
            rows.extend(rows_func);
        }

        // Multiple clauses use a grid; a compact single equation uses aligned
        let tex = if defs_func.len() > 1 {
            let alignments = vec![Alignment::Left, Alignment::Center, Alignment::Left];
            Doc::grid(alignments, rows)
        } else if has_condition_below {
            let alignments = vec![Alignment::Right, Alignment::Center, Alignment::Left];
            Doc::grid(alignments, rows)
        } else {
            let rows = rows
                .into_iter()
                .filter_map(|row| match row {
                    GridRow::Cells(docs) => Some(docs),
                    _ => None,
                })
                .collect();
            Doc::Aligned(rows)
        };
        Ok(layout::resolve(WIDTH_LAYOUT, &tex))
    }

    /// Renders one defined function clause as its own aligned layout.
    fn of_func_def(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        module: &ModId,
        def_func: &FuncDef,
    ) -> Result<Doc> {
        Doc::of_layout_funcs(anchor_ctx, collisions, module, &[def_func])
    }
}

// == Definitions

impl Doc {
    // - Definition
    //
    //   var x : nat   -> \mathsf{x} : \mathbb{N}
    //   Sep           -> Empty

    /// Renders one definition, ignoring presentation hints in canonical output.
    pub(super) fn of_def(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        module: &ModId,
        def: &Def,
    ) -> Result<Doc> {
        let qid = |id: &Id| QId::new(module.clone(), id.clone());
        match &def.node {
            DefKind::ExternSyntax(ExternSyntaxDef { id, .. }) => {
                Ok(Doc::of_extern_syntax_def(&qid(id)))
            }
            DefKind::Syntax(SyntaxDef { id, tparams, def_typ, .. }) => {
                Ok(Doc::of_syntax_def(collisions, &qid(id), tparams, def_typ))
            }
            DefKind::Var(VarDef { id, plain_typ, .. }) => {
                Ok(Doc::of_var_def(collisions, &qid(id), plain_typ))
            }
            DefKind::ExternRel(ExternRelDef { id, not_typ, .. }) => {
                Ok(Doc::of_extern_rel_def(collisions, &qid(id), not_typ))
            }
            DefKind::Rel(RelDef { id, not_typ, .. }) => {
                Ok(Doc::of_rel_def(collisions, &qid(id), not_typ))
            }
            DefKind::RuleGroup(RuleGroupDef { id_rel, id_group, rules }) => {
                Doc::of_rulegroup(anchor_ctx, collisions, &qid(id_rel), id_group, rules)
            }
            DefKind::ExternDec(ExternDecDef { id, tparams, params, plain_typ, .. }) => {
                Ok(Doc::of_extern_dec_def(collisions, &qid(id), tparams, params, plain_typ))
            }
            DefKind::BuiltinDec(BuiltinDecDef { id, tparams, params, plain_typ, .. }) => {
                Ok(Doc::of_builtin_dec_def(collisions, &qid(id), tparams, params, plain_typ))
            }
            DefKind::TableDec(TableDecDef { id, params, plain_typ, .. }) => {
                Ok(Doc::of_table_dec_def(collisions, &qid(id), params, plain_typ))
            }
            DefKind::FuncDec(FuncDecDef { id, tparams, params, plain_typ, .. }) => {
                Ok(Doc::of_func_dec_def(collisions, &qid(id), tparams, params, plain_typ))
            }
            DefKind::TableDef(TableDef { id, rows }) => {
                Doc::of_table(anchor_ctx, collisions, &qid(id), rows)
            }
            DefKind::FuncDef(def_func) => {
                Doc::of_func_def(anchor_ctx, collisions, module, def_func)
            }
            DefKind::Sep => Ok(Doc::of_sep_def()),
        }
    }

    // - Definition separators
    //
    //   Sep   -> Empty

    fn of_sep_def() -> Doc {
        Doc::Empty
    }
}

// == Entry point
//
//   [def $g(0) = 1, def $g(n) = n, var x : nat]
//   -> \begin{gathered}
//      \begin{array}{lcl}
//      \mathrm{g}\left(0\right) & = & 1 \\[1ex]
//      \mathrm{g}\left(\mathsf{n}\right) & = & \mathsf{n}
//      \end{array} \\
//      \mathsf{x} : \mathbb{N}
//      \end{gathered}

impl Block {
    /// Renders one group of adjacent definitions as a gathered block.
    fn of_defgroup(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        defs_group: &[(&ModId, &Def)],
    ) -> Result<Block> {
        let (module, def_head) = defs_group[0];
        match &def_head.node {
            // Separators interrupt clause grouping even if they render no text
            DefKind::Sep => Ok(Block::Gap),
            // Share alignment across consecutive clauses with the same identifier
            DefKind::FuncDef(_) => {
                let defs_func: Vec<_> = defs_group
                    .iter()
                    .filter_map(|(_, def)| match &def.node {
                        DefKind::FuncDef(def_func) => Some(def_func),
                        _ => None,
                    })
                    .collect();
                let tex_funcs = Doc::of_layout_funcs(anchor_ctx, collisions, module, &defs_func)?;
                Ok(Block::Line(tex_funcs))
            }
            // Every other definition keeps its source position in the document
            _ => {
                let tex_def = Doc::of_def(anchor_ctx, collisions, module, def_head)?;
                Ok(Block::Line(tex_def))
            }
        }
    }
}

impl Doc {
    /// Groups only adjacent clauses of the same function, preserving separators.
    pub(super) fn of_defs(
        anchor_ctx: &AnchorContext<'_>,
        collisions: &Collisions,
        defs: &[(&ModId, &Def)],
    ) -> Result<Doc> {
        // Clauses of the same function stay in one group
        let blocks = defs
            .chunk_by(|(module_a, def_a), (module_b, def_b)| match (&def_a.node, &def_b.node) {
                (DefKind::FuncDef(def_func_a), DefKind::FuncDef(def_func_b)) => {
                    module_a.node == module_b.node && def_func_a.id.node == def_func_b.id.node
                }
                _ => false,
            })
            .map(|defs_group| Block::of_defgroup(anchor_ctx, collisions, defs_group))
            .collect::<Result<Vec<_>>>()?;
        // Empty and separator-only specifications produce no gathered wrapper
        if blocks.iter().all(|block| matches!(block, Block::Gap)) {
            return Ok(Doc::Empty);
        }
        Ok(Doc::gathered(blocks))
    }
}
