//! AsciiDoc rendering for prose-language definitions
//!
//! ```text
//! def $i_if(n, m) = n
//!   -- if $(n < m)
//! -> xref:#A.i_if[$i_if(n, m)]
//!
//!    . Check that ``n`` is less than ``m``.
//!    . Return ``n``.
//!
//! extern relation Oracle: nat ~> nat
//! -> xref:#A.Oracle[Oracle: ``nat`` ``+~>+`` ``%``]
//! ```

use std::rc::Rc;

use crate::util::text::escape_text;

use crate::lang::{
    common::{
        Iter,
        notation::atom::Atom,
        prim::{
            bool::{BinOp as BoolBinOp, CmpOp as BoolCmpOp, UnOp as BoolUnOp},
            num::CmpOp as NumCmpOp,
        },
        source::Span,
    },
    data::notation::tree::{self as notation, MixfixRef, MixfixView},
    hints::{alter, input},
    traits::print::Print,
};

use crate::lang::el;

use crate::lang::il::ast::{ListPattern, OptPattern, Pattern};

use crate::lang::sl;

use crate::lang::pl::{
    annot::Hints,
    ast::{self as pl, ExpKind},
    rule_group,
};

use crate::diagnostic::Report;

use crate::specdoc::{
    anchor::{AnchorContext, DefKind},
    collisions::Collisions,
};

use super::{
    doc::{
        doc::{Block, Code, ItemKind, Link, Prose, Role, Subject, Table},
        serialize,
    },
    fallthrough::Context,
};

// == Conditional bindings

impl Code {
    /// Renders binding shapes without erasing option or singleton-list wrappers.
    fn of_binding(collisions: &Collisions, exp: &pl::Exp) -> Code {
        match &exp.node.node {
            ExpKind::Case(not_exp) => {
                Code::of_mixfix(not_exp.as_ref().as_ref(), &|exp| Code::of_binding(collisions, exp))
            }
            // Space the brackets, as list expressions do, so their passthroughs never abut
            ExpKind::List(exps) => Code::seq([
                Code::token("+[+ "),
                Code::join(", ", exps.iter().map(|exp| Code::of_binding(collisions, exp))),
                Code::token(" +]+"),
            ]),
            ExpKind::Opt(Some(exp)) => {
                Code::seq([Code::token("?("), Code::of_binding(collisions, exp), Code::token(")")])
            }
            ExpKind::Opt(None) => Code::token("?()"),
            ExpKind::Cons(exp_head, exp_tail) => Code::seq([
                Code::of_binding(collisions, exp_head),
                Code::token(" {two-colons} "),
                Code::of_binding(collisions, exp_tail),
            ]),
            _ => Code::of_exp(collisions, exp),
        }
    }
}

impl Prose {
    /// Renders an unconditional binding.
    fn of_binding(collisions: &Collisions, exp_l: &pl::Exp, exp_r: &pl::Exp) -> Prose {
        Prose::seq([
            Prose::text("let "),
            Prose::code(Code::of_binding(collisions, exp_l)),
            Prose::text(" be "),
            Prose::code(Code::of_exp(collisions, exp_r)),
        ])
    }

    // - Conditional bindings, read from the scrutinee
    //
    //   let P = v        -> ``v`` has the form ``P``
    //   let P <: T = v   -> ``v`` is a ``T`` of the form ``P``
    //   let x <: T = v   -> ``v`` is a ``T``, call it ``x``

    fn of_form_binding(collisions: &Collisions, exp_l: &pl::Exp, exp_r: &pl::Exp) -> Prose {
        Prose::seq([
            Prose::code(Code::of_exp(collisions, exp_r)),
            Prose::text(" has the form "),
            Prose::code(Code::of_binding(collisions, exp_l)),
        ])
    }

    /// Renders a subtype binding as a test on the scrutinee.
    fn of_sub_binding(
        collisions: &Collisions,
        exp_l: &pl::Exp,
        exp_r: &pl::Exp,
        typ: &pl::Typ,
    ) -> Prose {
        // Choose the article by the first letter of the type name as shown
        let text_typ = typ
            .map_names(&|name_typ| collisions.typ(name_typ))
            .to_string();
        let text_article = if text_typ.starts_with(['a', 'e', 'i', 'o', 'u']) { "an" } else { "a" };
        let prose_is = Prose::seq([
            Prose::code(Code::of_exp(collisions, exp_r)),
            Prose::text(format!(" is {text_article} ")),
            Prose::code(Code::of_typ(collisions, typ)),
        ]);
        // Name a variable binding, or show the pattern it destructures
        let prose_binding = if matches!(exp_l.node.node, ExpKind::Name(_)) {
            Prose::seq([Prose::text(", call it "), Prose::of_exp(collisions, exp_l)])
        } else {
            Prose::seq([
                Prose::text(" of the form "),
                Prose::code(Code::of_binding(collisions, exp_l)),
            ])
        };
        Prose::seq([prose_is, prose_binding])
    }
}

// == Render utils

/// The largest visible width kept inline by the prose renderer.
const ADOC_WIDTH_SHORT: usize = 30;

// - Lists
//
//   [x]         -> ``x``
//   [x, y]      -> ``x`` and ``y``
//   [x, y, z]   -> ``x``, ``y``, and ``z``

impl Prose {
    /// Joins owned prose with an Oxford comma without cloning its trees.
    fn of_list(proses: Vec<Prose>) -> Prose {
        let num_proses = proses.len();
        // The final separator depends on whether the list has two or more items
        Prose::join_with(
            |idx| {
                let separator = if num_proses == 2 {
                    " and "
                } else if idx + 1 == num_proses {
                    ", and "
                } else {
                    ", "
                };
                Prose::text(separator)
            },
            proses,
        )
    }
}

// - Local variable declarations
//
//   [m : nat]            -> Where ``m`` is of type ``nat``.
//   [m : nat, k : bool]  -> Where ``m`` is of type ``nat`` and ``k`` is of type ``bool``.

impl Prose {
    /// Declares the variables local to a relation or function, if any.
    fn of_var_decls(collisions: &Collisions, var_decls: &[pl::VarDecl]) -> Option<Prose> {
        if var_decls.is_empty() {
            return None;
        }
        let proses_var = var_decls
            .iter()
            .map(|var_decl| {
                let name_var = pl::Name::Bare(var_decl.id.clone());
                Prose::seq([
                    Prose::code(Code::of_varname(collisions, &name_var, &var_decl.typ.node)),
                    Prose::text(" is of type "),
                    Prose::code(Code::of_typ(collisions, &var_decl.typ)),
                ])
            })
            .collect();
        Some(Prose::seq([Prose::text("Where "), Prose::of_list(proses_var), Prose::text(".")]))
    }
}

// - Scripts
//
//   adoc_subscript("max")   -> ~max~
//   adoc_superscript("?")   -> ^?^

/// Formats a subscript.
fn adoc_subscript(text: &str) -> String {
    format!("~{text}~")
}

/// Formats a superscript.
fn adoc_superscript(text: &str) -> String {
    format!("^{text}^")
}

// - Line joins
//
//   reindent_lines(1, "x\ny")   -> x
//                                   ** y
//   unindent_lines("x\ny")      -> xy

/// Starts continuation lines as unordered list entries.
fn reindent_lines(level: usize, text: &str) -> String {
    let bullet = serialize::adoc_unordered_bullet(level);
    text.replace('\n', &format!("\n{bullet}"))
}

/// Joins lines without inserting a separator.
fn unindent_lines(text: &str) -> String {
    text.replace('\n', "")
}

// == Alternation
//
//   hint(prose_in %0 "mod" %1) on $modulo(n_a, n_b)   -> ``n~a~`` mod ``n~b~``

struct AlterRenderer<'a, Item> {
    base_text: &'a dyn Fn(&str) -> String,
    render_item: &'a dyn Fn(&Item) -> Prose,
}

impl<Item> alter::Renderer<Item> for AlterRenderer<'_, Item> {
    type Output = Prose;

    fn empty(&self) -> Self::Output {
        Prose::Empty
    }

    fn text(&self, text_hint: &str) -> Option<Self::Output> {
        (!text_hint.is_empty()).then(|| Prose::text((self.base_text)(text_hint)))
    }

    fn atom(&self, atom: &pl::Atom) -> Self::Output {
        Prose::code(Code::of_atom(atom))
    }

    fn join(&self, proses: Vec<Self::Output>) -> Self::Output {
        // Adjacent code reads as one code phrase, e.g. %0 `( %1 `)
        let mut proses_merged: Vec<Prose> = Vec::new();
        for prose in proses {
            match (proses_merged.last_mut(), prose) {
                (Some(Prose::Code(code_l)), Prose::Code(code_r)) => {
                    let code_l_taken = std::mem::replace(code_l, Code::Empty);
                    *code_l = Code::join(" ", [code_l_taken, code_r]);
                }
                (_, prose) => proses_merged.push(prose),
            }
        }
        // A lone phrase stays bare so an enclosing join can merge it too
        if proses_merged.len() == 1 {
            return proses_merged.remove(0);
        }
        Prose::join(" ", proses_merged)
    }

    fn fuse(&self, output_l: Self::Output, output_r: Self::Output) -> Self::Output {
        Prose::seq([output_l, output_r])
    }

    fn other(&self, exp: &el::ast::Exp) -> Self::Output {
        Prose::text(Print::to_string(exp))
    }

    fn item(&self, item: &Item) -> Self::Output {
        (self.render_item)(item)
    }
}

/// Applies an alteration hint to prose items.
fn alternate<Item>(
    hint: &alter::AlterHint,
    base_text: &dyn Fn(&str) -> String,
    render_item: &dyn Fn(&Item) -> Prose,
    items: &[Item],
    caps: bool,
) -> Prose {
    let renderer_alter = AlterRenderer { base_text, render_item };
    let prose_alternated =
        alter::alternate(hint, items, &renderer_alter).expect("prosify validates alteration hints");
    if caps { prose_alternated.capitalize_first() } else { prose_alternated }
}

// == Mixfix
//
//   INT n     -> ``[.spectec-atom]##+INT+##`` ``[.spectec-metavar]##n##``
//   n* ~> %   -> ``[.spectec-metavar]##n##[.spectec-iter]##\u{200a}{asterisk}##`` ``[.spectec-atom]##+~>+##`` ``%``

impl Code {
    /// Renders a mixfix tree with caller-rendered arguments.
    fn of_mixfix<T>(mixfix: MixfixRef<'_, T>, render_arg: &dyn Fn(&T) -> Code) -> Code {
        match mixfix.view() {
            MixfixView::Arg(arg) => render_arg(arg),
            MixfixView::Atom(atom) => Code::of_atom(atom),
            MixfixView::Brack(atom_l, mixfix_inner, atom_r) => {
                let code_l = Code::of_atom(atom_l);
                let code_inner = Code::of_mixfix(mixfix_inner, render_arg);
                let code_r = Code::of_atom(atom_r);
                Code::seq([code_l, Code::token(" "), code_inner, Code::token(" "), code_r])
            }
            MixfixView::Infix(mixfix_l, atom, mixfix_r) => {
                let code_l = Code::of_mixfix(mixfix_l, render_arg);
                let code_atom = Code::of_atom(atom);
                let code_r = Code::of_mixfix(mixfix_r, render_arg);
                Code::seq([code_l, Code::token(" "), code_atom, Code::token(" "), code_r])
            }
            MixfixView::Seq(mixfixes) => {
                let codes = mixfixes
                    .into_iter()
                    .map(|mixfix| Code::of_mixfix(mixfix, render_arg));
                Code::join(" ", codes)
            }
        }
    }
}

// == Identifiers
//
//   n       -> ``n``
//   n_max   -> ``n\u{200a}~max~``
//   _       -> ``++_++``
//   A#n     -> ``A&#35;n``, the module inside the metavariable role
//   x : IR#typeIR   -> xref:#IR.typeIR[``x``], linked to its type
//   m : nat         -> ``m``
//   $f      -> $f
//   $A#f    -> $A#f

/// Renders a function name, bare or qualified, after its `$`.
fn string_of_defname(name: &impl Print) -> String {
    format!("${}", name.to_string())
}

impl Code {
    /// Renders a variable name with its suffix as a subscript,
    /// after its module prefix, if any.
    ///
    /// The metavariable role sets the name apart from the code around it, e.g. `TC~3~[`,
    /// and covers the module prefix so `A#n` reads as one name.
    fn of_id(prefix: &str, id: &pl::Id) -> Code {
        // Preserve the anonymous identifier literally
        if id.node.starts_with('_') {
            return Code::token("++_++");
        }

        // Render the base before any underscore suffix
        let mut parts = id.node.split('_');
        let base = parts.next().unwrap_or_default();
        let subscript = parts.collect::<Vec<_>>().join("_");
        if subscript.is_empty() {
            Code::role(Role::Metavar, format!("{prefix}{base}"))
        } else {
            // A hair space keeps the italic base off the upright subscript
            let text_subscript = adoc_subscript(&subscript);
            Code::role(Role::Metavar, format!("{prefix}{base}\u{200a}{text_subscript}"))
        }
    }

    /// Renders a variable, its module before the identifier on a collision,
    /// linked to the syntax definition of its type.
    fn of_varname(collisions: &Collisions, name: &pl::Name, typ: &pl::TypKind) -> Code {
        let code_name = match collisions.var(name) {
            pl::Name::Bare(id) => Code::of_id("", &id),
            pl::Name::Qualified(qid) => {
                // Escape the separator, which would end the role's mark early
                Code::of_id(&format!("{}&#35;", qid.module.node), &qid.id)
            }
        };
        // Only a user-defined type links to its syntax definition
        let pl::TypKind::Var(name_typ, _) = typ else {
            return code_name;
        };
        // A type parameter has no anchor
        let Some(qid) = name_typ.as_qualified() else {
            return code_name;
        };
        let mut qid_link = qid.clone();
        qid_link.id.span = name.id().span;
        Code::link(Link::Subject(Subject::Type(qid_link)), code_name)
    }
}

// == Atoms
//
//   LEFT     -> [.spectec-atom]##+LEFT+##
//   _EMPTY   -> [.spectec-atom]##{nbsp}~EMPTY~##
//   '++'     -> [.spectec-atom]##{plus}{plus}##
//   `{       -> [.spectec-atom]##+{+##

impl Code {
    /// Escapes an atom for an AsciiDoc code span, tagged with the atom role.
    fn of_atom(atom: &pl::Atom) -> Code {
        if let Atom::Tag(id) = &atom.node {
            let text_subscript = adoc_subscript(id);
            return Code::role(Role::Atom, format!("{{nbsp}}{text_subscript}"));
        }

        // The role marks atoms, so drop the quotes and backticks of the source
        let text_bare = match &atom.node {
            Atom::Operator(op) => op.clone(),
            atom_kind => Print::to_string(atom_kind)
                .trim_start_matches('`')
                .to_owned(),
        };
        let text_atom = if text_bare.contains('+') {
            text_bare.replace('+', "{plus}")
        } else {
            format!("+{text_bare}+")
        };
        Code::role(Role::Atom, text_atom)
    }
}

// == Iterators
//
//   *   -> [.spectec-iter]##\u{200a}{asterisk}##, list
//   ?   -> [.spectec-iter]##^?^##, option

impl Code {
    fn of_iter(iter: Iter) -> Code {
        match iter {
            // The star sits high already; a hair space keeps it off the name
            Iter::List => Code::role(Role::Iter, "\u{200a}{asterisk}"),
            // A question mark on the line would read as punctuation
            Iter::Opt => Code::role(Role::Iter, adoc_superscript("?")),
        }
    }
}

fn string_of_iter(iter: Iter) -> &'static str {
    match iter {
        Iter::List => "list",
        Iter::Opt => "option",
    }
}

// == Variables
//
//   n*        -> ``[.spectec-metavar]##n##[.spectec-iter]##\u{200a}{asterisk}##``
//   n in n*   -> ``[.spectec-metavar]##n##`` in ``[.spectec-metavar]##n##[.spectec-iter]##\u{200a}{asterisk}##``

impl Code {
    fn of_var(collisions: &Collisions, var: &pl::Var) -> Code {
        let code_name = Code::of_varname(collisions, &var.name, &var.typ.node);
        let codes_iter = var.iters.iter().map(|iter| Code::of_iter(*iter));
        Code::seq(std::iter::once(code_name).chain(codes_iter))
    }
}

impl Prose {
    fn of_in_itervar(collisions: &Collisions, iter: Iter, var: &pl::Var) -> Prose {
        let code_var = Code::of_var(collisions, var);
        let code_iterated = Code::seq([Code::of_var(collisions, var), Code::of_iter(iter)]);
        Prose::seq([Prose::code(code_var), Prose::text(" in "), Prose::code(code_iterated)])
    }

    fn of_in_itervars(collisions: &Collisions, iter: Iter, vars: &[pl::Var]) -> Prose {
        let proses = vars
            .iter()
            .map(|var| Prose::of_in_itervar(collisions, iter, var))
            .collect();
        Prose::of_list(proses)
    }

    fn of_out_itervars(collisions: &Collisions, iter: Iter, vars: &[&pl::Var]) -> Prose {
        let proses = vars
            .iter()
            .filter(|var| !var.name.id().node.starts_with('_'))
            .map(|var| {
                let code_iterated = Code::seq([Code::of_var(collisions, var), Code::of_iter(iter)]);
                Prose::code(code_iterated)
            })
            .collect();
        Prose::of_list(proses)
    }
}

// == Types
//
//   datum   -> ``datum``

impl Code {
    fn of_typ(collisions: &Collisions, typ: &pl::Typ) -> Code {
        let typ_shown = typ.map_names(&|name_typ| collisions.typ(name_typ));
        Code::token(typ_shown.to_string())
    }
}

// == Operators
//
//   /\   -> and
//   =>   -> implies
//   <    -> is less than
//   =    -> is equal to

fn string_of_binop(op: pl::BinOp) -> String {
    match op {
        pl::BinOp::Bool(BoolBinOp::And) => "and".to_owned(),
        pl::BinOp::Bool(BoolBinOp::Or) => "or".to_owned(),
        pl::BinOp::Bool(BoolBinOp::Impl) => "implies".to_owned(),
        pl::BinOp::Bool(BoolBinOp::Equiv) => "is equivalent to".to_owned(),
        _ => Print::to_string(&op),
    }
}

fn string_of_cmpop(op: pl::CmpOp) -> &'static str {
    match op {
        pl::CmpOp::Bool(BoolCmpOp::Eq) => "is equal to",
        pl::CmpOp::Bool(BoolCmpOp::Ne) => "is not equal to",
        pl::CmpOp::Num(NumCmpOp::Lt) => "is less than",
        pl::CmpOp::Num(NumCmpOp::Gt) => "is greater than",
        pl::CmpOp::Num(NumCmpOp::Le) => "is less than or equal to",
        pl::CmpOp::Num(NumCmpOp::Ge) => "is greater than or equal to",
    }
}

// - Negation scopes
//
//   b \/ c, n < m, v <: datum   -> compound
//   b, $f(b)                    -> not compound

/// Tests whether an operand needs parentheses to stay within a negation.
fn is_compound_exp(exp: &pl::Exp) -> bool {
    matches!(
        exp.node.node,
        ExpKind::Bin(..)
            | ExpKind::Cmp(..)
            | ExpKind::Sub(..)
            | ExpKind::Match(..)
            | ExpKind::Mem(..)
    )
}

// == Expressions as code

impl Code {
    // - Expression
    //
    //   $e_num(n)   -> xref:#A.e_num[``$e_num(n)``]
    //   n*[m]       -> ``n^{asterisk}^[m]``

    /// Renders an expression in compact code form.
    fn of_exp(collisions: &Collisions, exp: &pl::Exp) -> Code {
        match &exp.node.node {
            ExpKind::Bool(value) => Code::of_bool_exp(*value),
            ExpKind::Num(num) => Code::of_num_exp(num),
            ExpKind::Text(text_value) => Code::of_text_exp(text_value),
            ExpKind::Name(name) => Code::of_name_exp(collisions, name, &exp.node.note),
            ExpKind::Un(op, _, exp_inner) => Code::of_un_exp(collisions, op, exp_inner),
            ExpKind::Bin(op, _, exp_l, exp_r) => Code::of_bin_exp(collisions, op, exp_l, exp_r),
            ExpKind::Cmp(op, _, exp_l, exp_r) => Code::of_cmp_exp(collisions, op, exp_l, exp_r),
            ExpKind::UpCast(_, exp_inner) => Code::of_upcast_exp(collisions, exp_inner),
            ExpKind::DownCast(_, exp_inner) => Code::of_downcast_exp(collisions, exp_inner),
            ExpKind::Sub(exp_inner, typ) => Code::of_sub_exp(collisions, exp_inner, typ),
            ExpKind::Match(exp_inner, pattern) => {
                Code::of_match_exp(collisions, exp_inner, pattern)
            }
            ExpKind::Tuple(exps) => Code::of_tuple_exp(collisions, exps),
            ExpKind::Case(not_exp) => Code::of_case_exp(collisions, not_exp),
            ExpKind::Str(fields) => Code::of_str_exp(collisions, fields),
            ExpKind::Opt(exp_opt) => Code::of_opt_exp(collisions, exp_opt.as_deref()),
            ExpKind::List(exps) => Code::of_list_exp(collisions, exps),
            ExpKind::Cons(exp_head, exp_tail) => Code::of_cons_exp(collisions, exp_head, exp_tail),
            ExpKind::Cat(exp_l, exp_r) => Code::of_cat_exp(collisions, exp_l, exp_r),
            ExpKind::Mem(exp_elem, exp_set) => Code::of_mem_exp(collisions, exp_elem, exp_set),
            ExpKind::Len(exp_inner) => Code::of_len_exp(collisions, exp_inner),
            ExpKind::Dot(exp_base, atom) => Code::of_dot_exp(collisions, exp_base, atom),
            ExpKind::Idx(exp_base, exp_idx) => Code::of_idx_exp(collisions, exp_base, exp_idx),
            ExpKind::Slice(exp_base, exp_idx, exp_len) => {
                Code::of_slice_exp(collisions, exp_base, exp_idx, exp_len)
            }
            ExpKind::Upd(exp_base, path, exp_field) => {
                Code::of_upd_exp(collisions, exp_base, path, exp_field)
            }
            ExpKind::Call(name, targs, args) => {
                Code::of_call_exp(collisions, &exp.hints.span, name, targs, args)
            }
            ExpKind::Iter(exp_inner, iter_exp) => {
                Code::of_iter_exp(collisions, exp_inner, iter_exp)
            }
        }
    }

    fn of_exps(collisions: &Collisions, exps: &[pl::Exp], separator: &str) -> Code {
        Code::join(separator, exps.iter().map(|exp| Code::of_exp(collisions, exp)))
    }

    // - Boolean expressions
    //
    //   true   -> ``true``

    fn of_bool_exp(value: bool) -> Code {
        Code::token(value.to_string())
    }

    // - Numeric expressions
    //
    //   42   -> ``42``

    fn of_num_exp(num: &pl::Num) -> Code {
        Code::token(Print::to_string(num))
    }

    // - Text expressions
    //
    //   "a\nb"   -> ``{quot}a{backslash}nb{quot}``

    fn of_text_exp(text_value: &str) -> Code {
        // Quotes could pair into AsciiDoc curved quotes across code spans,
        // and a backslash would escape an attribute reference after it
        let text_escaped = escape_text(text_value)
            .replace('\\', "{backslash}")
            .replace('"', "{quot}");
        Code::token(format!("{{quot}}{text_escaped}{{quot}}"))
    }

    // - Name expressions
    //
    //   n_max   -> ``[.spectec-metavar]##n~max~##``

    fn of_name_exp(collisions: &Collisions, name: &pl::Name, typ: &pl::TypKind) -> Code {
        Code::of_varname(collisions, name, typ)
    }

    // - Unary expressions
    //
    //   ~b          -> ``{tilde}b``
    //   ~(b \/ c)   -> ``{tilde}(b`` ``\/`` ``c)``

    fn of_un_exp(collisions: &Collisions, op: &pl::UnOp, exp_inner: &pl::Exp) -> Code {
        // A bare tilde would open an AsciiDoc subscript
        let text_op = Print::to_string(op).replace('~', "{tilde}");
        let code_inner = Code::of_exp(collisions, exp_inner);
        let code_inner = if is_compound_exp(exp_inner) {
            Code::seq([Code::token("("), code_inner, Code::token(")")])
        } else {
            code_inner
        };
        Code::seq([Code::token(text_op), code_inner])
    }

    // - Binary expressions
    //
    //   b /\ c     -> ``b`` ``/\`` ``c``
    //   $(n + m)   -> ``n`` ``{plus}`` ``m``

    fn of_bin_exp(
        collisions: &Collisions,
        op: &pl::BinOp,
        exp_l: &pl::Exp,
        exp_r: &pl::Exp,
    ) -> Code {
        let code_l = Code::of_exp(collisions, exp_l);
        let text_op = Print::to_string(op).replace('+', "{plus}");
        let code_r = Code::of_exp(collisions, exp_r);
        Code::seq([code_l, Code::token(format!(" {text_op} ")), code_r])
    }

    // - Comparison expressions
    //
    //   $(n < m)   -> ``n`` ``<`` ``m``

    fn of_cmp_exp(
        collisions: &Collisions,
        op: &pl::CmpOp,
        exp_l: &pl::Exp,
        exp_r: &pl::Exp,
    ) -> Code {
        let code_l = Code::of_exp(collisions, exp_l);
        let text_op = Print::to_string(op);
        let code_r = Code::of_exp(collisions, exp_r);
        Code::seq([code_l, Code::token(format!(" {text_op} ")), code_r])
    }

    // - Upcast expressions
    //
    //   UpCast(int, n)   -> ``n``

    fn of_upcast_exp(collisions: &Collisions, exp_inner: &pl::Exp) -> Code {
        Code::of_exp(collisions, exp_inner)
    }

    // - Downcast expressions
    //
    //   DownCast(nat, i)   -> ``i``

    fn of_downcast_exp(collisions: &Collisions, exp_inner: &pl::Exp) -> Code {
        Code::of_exp(collisions, exp_inner)
    }

    // - Subtype checks
    //
    //   v <: datum   -> ``v`` ``has`` ``type`` ``datum``

    fn of_sub_exp(collisions: &Collisions, exp_inner: &pl::Exp, typ: &pl::Typ) -> Code {
        let code_inner = Code::of_exp(collisions, exp_inner);
        let code_typ = Code::of_typ(collisions, typ);
        Code::seq([code_inner, Code::token(" has type "), code_typ])
    }

    // - Pattern checks
    //
    //   Match(b*, [])      -> ``b^{asterisk}^`` ``is`` ``an`` ``empty`` ``list``
    //   Match(k, _EMPTY)   -> ``k`` ``is`` ``{nbsp}~EMPTY~``

    fn of_match_exp(collisions: &Collisions, exp: &pl::Exp, pattern: &pl::Pattern) -> Code {
        let code_scrut = Code::of_exp(collisions, exp);
        match pattern {
            Pattern::Case(mixop) if mixop.arity() == 0 => {
                let code_pattern = Code::of_pattern(pattern);
                Code::seq([code_scrut, Code::token(" is "), code_pattern])
            }
            Pattern::List(ListPattern::Nil) => {
                Code::seq([code_scrut, Code::token(" is an empty list")])
            }
            Pattern::List(ListPattern::Cons) => {
                Code::seq([code_scrut, Code::token(" is a non-empty list")])
            }
            Pattern::List(ListPattern::Fixed(num_elems)) => {
                Code::seq([code_scrut, Code::token(format!(" is a list of length {num_elems}"))])
            }
            Pattern::Opt(OptPattern::None) => Code::seq([code_scrut, Code::token(" is none")]),
            Pattern::Opt(OptPattern::Some) => Code::seq([code_scrut, Code::token(" is some")]),
            Pattern::Case(_) => {
                let code_pattern = Code::of_pattern(pattern);
                Code::seq([code_scrut, Code::token(" matches pattern "), code_pattern])
            }
        }
    }

    // - Tuple expressions
    //
    //   (n, m)   -> ``(`` ``n,`` ``m`` ``)``

    fn of_tuple_exp(collisions: &Collisions, exps: &[pl::Exp]) -> Code {
        let code_exps = Code::of_exps(collisions, exps, ", ");
        Code::seq([Code::token("( "), code_exps, Code::token(" )")])
    }

    // - Case expressions
    //
    //   INT n   -> ``+INT+`` ``n``

    fn of_case_exp(collisions: &Collisions, not_exp: &pl::NotExp) -> Code {
        Code::of_mixfix(not_exp.as_ref(), &|exp| Code::of_exp(collisions, exp))
    }

    // - Struct expressions
    //
    //   {LEFT n, RIGHT m}   -> ``{+LEFT+`` ``n,`` ``+RIGHT+`` ``m}``

    fn of_str_exp(collisions: &Collisions, fields: &[(pl::Atom, pl::Exp)]) -> Code {
        let codes_field = fields.iter().map(|(atom, exp_field)| {
            let code_atom = Code::of_atom(atom);
            let code_field = Code::of_exp(collisions, exp_field);
            Code::seq([code_atom, Code::token(" "), code_field])
        });
        let code_fields = Code::join(", ", codes_field);
        Code::seq([Code::token("{"), code_fields, Code::token("}")])
    }

    // - Option expressions
    //
    //   eps   -> ``·``
    //   n     -> ``n``

    fn of_opt_exp(collisions: &Collisions, exp_opt: Option<&pl::Exp>) -> Code {
        match exp_opt {
            None => Code::token("·"),
            Some(exp_inner) => Code::of_exp(collisions, exp_inner),
        }
    }

    // - List expressions
    //
    //   []       -> ``·``
    //   [n]      -> ``n``
    //   [n, m]   -> ``+[+`` ``n,`` ``m`` ``+]+``

    fn of_list_exp(collisions: &Collisions, exps: &[pl::Exp]) -> Code {
        match exps {
            [] => Code::token("·"),
            [exp] => Code::of_exp(collisions, exp),
            _ => {
                let code_exps = Code::of_exps(collisions, exps, ", ");
                Code::seq([Code::token("+[+ "), code_exps, Code::token(" +]+")])
            }
        }
    }

    // - Cons expressions
    //
    //   n :: n'*   -> ``n`` ``{two-colons}`` ``n'^{asterisk}^``

    fn of_cons_exp(collisions: &Collisions, exp_head: &pl::Exp, exp_tail: &pl::Exp) -> Code {
        let code_head = Code::of_exp(collisions, exp_head);
        let code_tail = Code::of_exp(collisions, exp_tail);
        Code::seq([code_head, Code::token(" {two-colons} "), code_tail])
    }

    // - Concatenation expressions
    //
    //   n* ++ m*   -> ``n^{asterisk}^`` ``{pp}`` ``m^{asterisk}^``

    fn of_cat_exp(collisions: &Collisions, exp_l: &pl::Exp, exp_r: &pl::Exp) -> Code {
        let code_l = Code::of_exp(collisions, exp_l);
        let code_r = Code::of_exp(collisions, exp_r);
        Code::seq([code_l, Code::token(" {pp} "), code_r])
    }

    // - Membership expressions
    //
    //   n <- m*   -> ``n`` ``is`` ``in`` ``m^{asterisk}^``

    fn of_mem_exp(collisions: &Collisions, exp_elem: &pl::Exp, exp_set: &pl::Exp) -> Code {
        let code_elem = Code::of_exp(collisions, exp_elem);
        let code_set = Code::of_exp(collisions, exp_set);
        Code::seq([code_elem, Code::token(" is in "), code_set])
    }

    // - Length expressions
    //
    //   |n*|   -> ``the`` ``length`` ``of`` ``n^{asterisk}^``

    fn of_len_exp(collisions: &Collisions, exp_inner: &pl::Exp) -> Code {
        let code_inner = Code::of_exp(collisions, exp_inner);
        Code::seq([Code::token("the length of "), code_inner])
    }

    // - Field-access expressions
    //
    //   p.LEFT   -> ``p.+LEFT+``

    fn of_dot_exp(collisions: &Collisions, exp_base: &pl::Exp, atom: &pl::Atom) -> Code {
        let code_base = Code::of_exp(collisions, exp_base);
        let code_atom = Code::of_atom(atom);
        Code::seq([code_base, Code::token("."), code_atom])
    }

    // - Index expressions
    //
    //   n*[m]   -> ``n^{asterisk}^[m]``

    fn of_idx_exp(collisions: &Collisions, exp_base: &pl::Exp, exp_idx: &pl::Exp) -> Code {
        let code_base = Code::of_exp(collisions, exp_base);
        let code_idx = Code::of_exp(collisions, exp_idx);
        Code::seq([code_base, Code::token("{startsb}"), code_idx, Code::token("]")])
    }

    // - Slice expressions
    //
    //   n*[m : n']   -> ``n^{asterisk}^[m`` ``:`` ``n']``

    fn of_slice_exp(
        collisions: &Collisions,
        exp_base: &pl::Exp,
        exp_idx: &pl::Exp,
        exp_len: &pl::Exp,
    ) -> Code {
        let code_base = Code::of_exp(collisions, exp_base);
        let code_idx = Code::of_exp(collisions, exp_idx);
        let code_len = Code::of_exp(collisions, exp_len);
        Code::seq([
            code_base,
            Code::token("{startsb}"),
            code_idx,
            Code::token(" : "),
            code_len,
            Code::token("]"),
        ])
    }

    // - Update expressions
    //
    //   p[.LEFT = n]   -> ``p[+LEFT+`` ``=`` ``n]``

    fn of_upd_exp(
        collisions: &Collisions,
        exp_base: &pl::Exp,
        path: &pl::Path,
        exp_field: &pl::Exp,
    ) -> Code {
        let code_base = Code::of_exp(collisions, exp_base);
        let code_path = Code::of_path(collisions, path);
        let code_field = Code::of_exp(collisions, exp_field);
        Code::seq([
            code_base,
            Code::token("{startsb}"),
            code_path,
            Code::token(" = "),
            code_field,
            Code::token("]"),
        ])
    }

    // - Function calls
    //
    //   $e_num(n)   -> xref:#A.e_num[``$e_num(n)``]

    fn of_call_exp(
        collisions: &Collisions,
        span_hint: &Span,
        name: &pl::Name,
        targs: &[pl::Targ],
        args: &[pl::Arg],
    ) -> Code {
        let text_name = string_of_defname(name);
        let text_targs = string_of_targs(collisions, targs);
        let code_args = Code::of_args(collisions, args);
        let code_call = Code::seq([Code::token(text_name), Code::token(text_targs), code_args]);
        // A local function parameter has no anchor
        let Some(qid) = name.as_qualified() else {
            return code_call;
        };
        let mut qid_link = qid.clone();
        qid_link.id.span = *span_hint;
        Code::link(Link::Subject(Subject::Function(qid_link)), code_call)
    }

    // - Iterated expressions
    //
    //   $e_num(n)*   -> xref:#A.e_num[``$e_num(n)``]``^{asterisk}^``

    fn of_iter_exp(collisions: &Collisions, exp_inner: &pl::Exp, iter_exp: &pl::ExpIter) -> Code {
        // Iterations without variables render as their body
        if iter_exp.vars.is_empty() {
            return Code::of_exp(collisions, exp_inner);
        }

        let code_inner = Code::of_exp(collisions, exp_inner);
        let code_iter = Code::of_iter(iter_exp.iter);
        // Parenthesize compound bodies whose code contains spaces
        let needs_parens = !matches!(exp_inner.node.node, ExpKind::Name(_) | ExpKind::Tuple(_))
            && serialize::ser_code(&AnchorContext::default(), &mut Vec::new(), &code_inner)
                .contains(' ');
        if needs_parens {
            Code::seq([Code::token("( "), code_inner, Code::token(" )"), code_iter])
        } else {
            Code::seq([code_inner, code_iter])
        }
    }
}

// == Expressions as prose

impl Prose {
    // - Expression
    //
    //   b /\ c   -> ``b`` and ``c``
    //   n = m    -> ``n`` is equal to ``m``

    /// Renders an expression in readable prose form.
    fn of_exp(collisions: &Collisions, exp: &pl::Exp) -> Prose {
        match &exp.node.node {
            ExpKind::Bool(value) => Prose::of_bool_exp(*value),
            ExpKind::Num(num) => Prose::of_num_exp(num),
            ExpKind::Text(text_value) => Prose::of_text_exp(text_value),
            ExpKind::Name(name) => Prose::of_name_exp(collisions, name, &exp.node.note),
            ExpKind::Un(op, _, exp_inner) => Prose::of_un_exp(collisions, op, exp_inner),
            ExpKind::Bin(op, _, exp_l, exp_r) => Prose::of_bin_exp(collisions, op, exp_l, exp_r),
            ExpKind::Cmp(op, _, exp_l, exp_r) => Prose::of_cmp_exp(collisions, op, exp_l, exp_r),
            ExpKind::UpCast(_, exp_inner) => Prose::of_upcast_exp(collisions, exp_inner),
            ExpKind::DownCast(_, exp_inner) => Prose::of_downcast_exp(collisions, exp_inner),
            ExpKind::Sub(exp_inner, typ) => Prose::of_sub_exp(collisions, exp_inner, typ),
            ExpKind::Match(exp_inner, pattern) => {
                Prose::of_match_exp(collisions, exp_inner, pattern)
            }
            ExpKind::Tuple(exps) => Prose::of_tuple_exp(collisions, exps),
            ExpKind::Case(not_exp) => Prose::of_case_exp(collisions, exp, not_exp),
            ExpKind::Str(fields) => Prose::of_str_exp(collisions, fields),
            ExpKind::Opt(exp_opt) => Prose::of_opt_exp(collisions, exp_opt.as_deref()),
            ExpKind::List(exps) => Prose::of_list_exp(collisions, exps),
            ExpKind::Cons(exp_head, exp_tail) => Prose::of_cons_exp(collisions, exp_head, exp_tail),
            ExpKind::Cat(exp_l, exp_r) => Prose::of_cat_exp(collisions, exp_l, exp_r),
            ExpKind::Mem(exp_elem, exp_set) => Prose::of_mem_exp(collisions, exp_elem, exp_set),
            ExpKind::Len(exp_inner) => Prose::of_len_exp(collisions, exp_inner),
            ExpKind::Dot(exp_base, atom) => Prose::of_dot_exp(collisions, exp_base, atom),
            ExpKind::Idx(exp_base, exp_idx) => Prose::of_idx_exp(collisions, exp_base, exp_idx),
            ExpKind::Slice(exp_base, exp_idx, exp_len) => {
                Prose::of_slice_exp(collisions, exp_base, exp_idx, exp_len)
            }
            ExpKind::Upd(exp_base, path, exp_field) => {
                Prose::of_upd_exp(collisions, exp_base, path, exp_field)
            }
            ExpKind::Call(name, targs, args) => {
                Prose::of_call_exp(collisions, exp, name, targs, args)
            }
            ExpKind::Iter(exp_inner, iter_exp) => {
                Prose::of_iter_exp(collisions, exp_inner, iter_exp)
            }
        }
    }

    fn of_exps(collisions: &Collisions, exps: &[pl::Exp]) -> Prose {
        let proses = exps
            .iter()
            .map(|exp| Prose::of_exp(collisions, exp))
            .collect();
        Prose::of_list(proses)
    }

    // - Values
    //
    //   n = m         -> whether ``n`` is equal to ``m``
    //   b \/ b'       -> ``b \/ b'``
    //   b, $f(b), n   -> ``b``, xref:#A.f[``$A#f(b)``], ``n``

    /// Renders an expression bound or returned as a value.
    ///
    /// A boolean rendered in words reads as a condition,
    /// so it is introduced by "whether" to read as the value it denotes.
    /// A connective in words reads as a choice between its operands,
    /// as in "Return b or b'", so it stays in code as one value.
    fn of_value_exp(collisions: &Collisions, exp: &pl::Exp) -> Prose {
        let prose_exp = Prose::of_exp(collisions, exp);
        let is_bool = matches!(*exp.node.note, pl::TypKind::Bool);
        if !is_bool || prose_exp.is_code() {
            return prose_exp;
        }
        // Keep connectives in code as one value
        let is_connective = matches!(
            exp.node.node,
            ExpKind::Un(pl::UnOp::Bool(_), ..) | ExpKind::Bin(pl::BinOp::Bool(_), ..)
        );
        if is_connective {
            return Prose::code(Code::of_exp(collisions, exp));
        }

        Prose::seq([Prose::text("whether "), prose_exp])
    }

    // - Boolean expressions
    //
    //   true   -> ``true``

    fn of_bool_exp(value: bool) -> Prose {
        Prose::code(Code::of_bool_exp(value))
    }

    // - Numeric expressions
    //
    //   42   -> ``42``

    fn of_num_exp(num: &pl::Num) -> Prose {
        Prose::code(Code::of_num_exp(num))
    }

    // - Text expressions
    //
    //   "a\nb"   -> ``"a\nb"``

    fn of_text_exp(text_value: &str) -> Prose {
        Prose::code(Code::of_text_exp(text_value))
    }

    // - Name expressions
    //
    //   n_max   -> ``[.spectec-metavar]##n~max~##``

    fn of_name_exp(collisions: &Collisions, name: &pl::Name, typ: &pl::TypKind) -> Prose {
        Prose::code(Code::of_name_exp(collisions, name, typ))
    }

    // - Negated checks
    //
    //   Match(direction_h, _EMPTY)   -> ``direction~h~`` does not match pattern ``{nbsp}~EMPTY~``
    //   nameIR_h <- nameIR'*         -> ``nameIR~h~`` is not in ``nameIR'^{asterisk}^``
    //   b                            -> not ``b``
    //   b \/ c                       -> not (``b`` or ``c``)
    //   $f(b)                        -> not (``b`` is f), with a prose hint but no prose_false hint for f

    /// Describes the negation of a check, reading it as `not ...` when the check
    /// has no negated form of its own.
    fn of_negated_exp(collisions: &Collisions, exp: &pl::Exp) -> Prose {
        match (&exp.node.node, &exp.hints.node.prose_false) {
            // Pattern match
            (ExpKind::Match(exp_elem, pattern), _) => {
                let prose_elem = Prose::of_exp(collisions, exp_elem);
                let code_pattern = Code::of_pattern(pattern);
                let proses = [
                    prose_elem,
                    Prose::text(" does not match pattern "),
                    Prose::code(code_pattern),
                ];
                Prose::seq(proses)
            }
            // Subtype check
            (ExpKind::Sub(exp_elem, typ), _) => {
                let code_elem = Code::of_exp(collisions, exp_elem);
                let code_typ = Code::of_typ(collisions, typ);
                let proses = [
                    Prose::code(code_elem),
                    Prose::text(" does not have type "),
                    Prose::code(code_typ),
                ];
                Prose::seq(proses)
            }
            // Membership
            (ExpKind::Mem(exp_elem, exp_set), _) => {
                let code_elem = Code::of_exp(collisions, exp_elem);
                let code_set = Code::of_exp(collisions, exp_set);
                let proses =
                    [Prose::code(code_elem), Prose::text(" is not in "), Prose::code(code_set)];
                Prose::seq(proses)
            }
            // Call with a prose_false hint
            (ExpKind::Call(name, _, args), Some(hint)) => {
                let prose_call = alternate(
                    hint,
                    &|text_body| reindent_lines(0, text_body),
                    &|arg| Prose::of_arg(collisions, arg),
                    args,
                    false,
                );
                // A local function parameter has no anchor
                let Some(qid) = name.as_qualified() else {
                    return prose_call;
                };
                let mut qid_link = qid.clone();
                qid_link.id.span = hint.span;
                let link = Link::Subject(Subject::Function(qid_link));
                let prose_name = Prose::hint_name(link, string_of_defname(qid));
                Prose::seq([prose_call, prose_name])
            }
            // Any other check, parenthesized when it reads as a clause
            _ => {
                let prose_exp = Prose::of_exp(collisions, exp);
                let hints = &exp.hints.node;
                let is_hinted_call = matches!(exp.node.node, ExpKind::Call(..))
                    && (hints.prose_in.is_some() || hints.prose_true.is_some());
                let prose_exp = if is_compound_exp(exp) || is_hinted_call {
                    Prose::seq([Prose::text("("), prose_exp, Prose::text(")")])
                } else {
                    prose_exp
                };
                Prose::seq([Prose::text("not "), prose_exp])
            }
        }
    }

    // - Unary expressions
    //
    //   ~(nameIR_h <- nameIR'*)   -> ``nameIR~h~`` is not in ``nameIR'^{asterisk}^``
    //   ~b                        -> not ``b``

    fn of_un_exp(collisions: &Collisions, op: &pl::UnOp, exp_inner: &pl::Exp) -> Prose {
        // Boolean negation prefers the readable negated check
        if let pl::UnOp::Bool(BoolUnOp::Not) = op {
            return Prose::of_negated_exp(collisions, exp_inner);
        }

        Prose::code(Code::of_un_exp(collisions, op, exp_inner))
    }

    // - Binary expressions
    //
    //   b /\ c     -> ``b`` and ``c``
    //   b => c     -> if ``b``, then ``c``
    //   $(n + m)   -> ``n`` ``{plus}`` ``m``

    fn of_bin_exp(
        collisions: &Collisions,
        op: &pl::BinOp,
        exp_l: &pl::Exp,
        exp_r: &pl::Exp,
    ) -> Prose {
        match op {
            pl::BinOp::Bool(BoolBinOp::Impl) => {
                let prose_l = Prose::of_exp(collisions, exp_l);
                let prose_r = Prose::of_exp(collisions, exp_r);
                Prose::seq([Prose::text("if "), prose_l, Prose::text(", then "), prose_r])
            }
            pl::BinOp::Bool(_) => {
                let prose_l = Prose::of_exp(collisions, exp_l);
                let text_op = string_of_binop(*op);
                let prose_r = Prose::of_exp(collisions, exp_r);
                Prose::seq([prose_l, Prose::text(format!(" {text_op} ")), prose_r])
            }
            _ => Prose::code(Code::of_bin_exp(collisions, op, exp_l, exp_r)),
        }
    }

    // - Comparison expressions
    //
    //   $(n < m)   -> ``n`` is less than ``m``

    fn of_cmp_exp(
        collisions: &Collisions,
        op: &pl::CmpOp,
        exp_l: &pl::Exp,
        exp_r: &pl::Exp,
    ) -> Prose {
        let prose_l = Prose::of_exp(collisions, exp_l);
        let text_op = string_of_cmpop(*op);
        let prose_r = Prose::of_exp(collisions, exp_r);
        Prose::seq([prose_l, Prose::text(format!(" {text_op} ")), prose_r])
    }

    // - Upcast expressions
    //
    //   UpCast(int, n)   -> ``n``

    fn of_upcast_exp(collisions: &Collisions, exp_inner: &pl::Exp) -> Prose {
        Prose::code(Code::of_exp(collisions, exp_inner))
    }

    // - Downcast expressions
    //
    //   DownCast(nat, i)   -> ``i``

    fn of_downcast_exp(collisions: &Collisions, exp_inner: &pl::Exp) -> Prose {
        Prose::code(Code::of_exp(collisions, exp_inner))
    }

    // - Subtype checks
    //
    //   v <: datum   -> ``v`` has type ``datum``

    fn of_sub_exp(collisions: &Collisions, exp_inner: &pl::Exp, typ: &pl::Typ) -> Prose {
        let code_inner = Code::of_exp(collisions, exp_inner);
        let code_typ = Code::of_typ(collisions, typ);
        Prose::seq([Prose::code(code_inner), Prose::text(" has type "), Prose::code(code_typ)])
    }

    // - Pattern checks
    //
    //   Match(b*, [])         -> ``b^{asterisk}^`` is an empty list
    //   Match(typeIR?, (_))   -> ``typeIR^?^`` is defined

    /// Describes a pattern check using its specialized list and option wording.
    fn of_match_exp(collisions: &Collisions, exp: &pl::Exp, pattern: &pl::Pattern) -> Prose {
        let prose_scrut = Prose::of_exp(collisions, exp);
        match pattern {
            Pattern::Case(mixop) if mixop.arity() == 0 => {
                let code_pattern = Code::of_pattern(pattern);
                Prose::seq([prose_scrut, Prose::text(" is "), Prose::code(code_pattern)])
            }
            Pattern::List(ListPattern::Nil) => {
                Prose::seq([prose_scrut, Prose::text(" is an empty list")])
            }
            Pattern::List(ListPattern::Cons) => {
                Prose::seq([prose_scrut, Prose::text(" is a non-empty list")])
            }
            Pattern::List(ListPattern::Fixed(num_elems)) => {
                Prose::seq([prose_scrut, Prose::text(format!(" is a list of length {num_elems}"))])
            }
            Pattern::Opt(OptPattern::None) => Prose::seq([prose_scrut, Prose::text(" is none")]),
            Pattern::Opt(OptPattern::Some) => Prose::seq([prose_scrut, Prose::text(" is some")]),
            Pattern::Case(_) => {
                let code_pattern = Code::of_pattern(pattern);
                Prose::seq([
                    prose_scrut,
                    Prose::text(" matches pattern "),
                    Prose::code(code_pattern),
                ])
            }
        }
    }

    // - Tuple expressions
    //
    //   (n, m)   -> ( ``n``, ``m`` )

    fn of_tuple_exp(collisions: &Collisions, exps: &[pl::Exp]) -> Prose {
        let prose_exps = Prose::join(", ", exps.iter().map(|exp| Prose::of_exp(collisions, exp)));
        Prose::seq([Prose::text("( "), prose_exps, Prose::text(" )")])
    }

    // - Case expressions
    //
    //   INT n   -> ``+INT+`` ``n``

    fn of_case_exp(collisions: &Collisions, exp: &pl::Exp, not_exp: &pl::NotExp) -> Prose {
        // Hinted variant values link their prose to the type definition
        if let (Some(hint), pl::TypKind::Var(name_typ, _)) =
            (&exp.hints.node.prose, exp.node.note.as_ref())
        {
            let exps = not_exp.args().iter().collect::<Vec<_>>();
            let prose_case = alternate(
                hint,
                &|text_body| reindent_lines(0, text_body),
                &|&exp| Prose::of_exp(collisions, exp),
                &exps,
                false,
            );
            // A type parameter has no anchor
            let Some(qid) = name_typ.as_qualified() else {
                return prose_case;
            };
            let mut qid_link = qid.clone();
            qid_link.id.span = hint.span;
            return Prose::link(Link::Subject(Subject::Type(qid_link)), prose_case);
        }

        Prose::code(Code::of_case_exp(collisions, not_exp))
    }

    // - Struct expressions
    //
    //   {LEFT n, RIGHT m}   -> {+LEFT+ ``n``, +RIGHT+ ``m``}

    fn of_str_exp(collisions: &Collisions, fields: &[(pl::Atom, pl::Exp)]) -> Prose {
        let proses_field = fields.iter().map(|(atom, exp_field)| {
            let prose_atom = Prose::PlainCode(Code::of_atom(atom));
            let prose_field = Prose::of_exp(collisions, exp_field);
            Prose::seq([prose_atom, Prose::text(" "), prose_field])
        });
        let prose_fields = Prose::join(", ", proses_field);
        Prose::seq([Prose::text("{"), prose_fields, Prose::text("}")])
    }

    // - Option expressions
    //
    //   eps   -> ``·``
    //   n     -> ``n``

    fn of_opt_exp(collisions: &Collisions, exp_opt: Option<&pl::Exp>) -> Prose {
        match exp_opt {
            None => Prose::code(Code::of_opt_exp(collisions, None)),
            Some(exp_inner) => Prose::of_exp(collisions, exp_inner),
        }
    }

    // - List expressions
    //
    //   [n, m]   -> ``+[+`` ``n,`` ``m`` ``+]+``

    fn of_list_exp(collisions: &Collisions, exps: &[pl::Exp]) -> Prose {
        Prose::code(Code::of_list_exp(collisions, exps))
    }

    // - Cons expressions
    //
    //   n :: n'*   -> ``n`` ``{two-colons}`` ``n'^{asterisk}^``

    fn of_cons_exp(collisions: &Collisions, exp_head: &pl::Exp, exp_tail: &pl::Exp) -> Prose {
        Prose::code(Code::of_cons_exp(collisions, exp_head, exp_tail))
    }

    // - Concatenation expressions
    //
    //   n* ++ m*   -> ``n^{asterisk}^`` concatenated with ``m^{asterisk}^``

    fn of_cat_exp(collisions: &Collisions, exp_l: &pl::Exp, exp_r: &pl::Exp) -> Prose {
        let prose_l = Prose::of_exp(collisions, exp_l);
        let prose_r = Prose::of_exp(collisions, exp_r);
        Prose::seq([prose_l, Prose::text(" concatenated with "), prose_r])
    }

    // - Membership expressions
    //
    //   n <- m*   -> ``n`` is in ``m^{asterisk}^``

    fn of_mem_exp(collisions: &Collisions, exp_elem: &pl::Exp, exp_set: &pl::Exp) -> Prose {
        let prose_elem = Prose::of_exp(collisions, exp_elem);
        let prose_set = Prose::of_exp(collisions, exp_set);
        Prose::seq([prose_elem, Prose::text(" is in "), prose_set])
    }

    // - Length expressions
    //
    //   |n*|   -> the length of ``n^{asterisk}^``

    fn of_len_exp(collisions: &Collisions, exp_inner: &pl::Exp) -> Prose {
        let prose_inner = Prose::of_exp(collisions, exp_inner);
        Prose::seq([Prose::text("the length of "), prose_inner])
    }

    // - Field-access expressions
    //
    //   p.LEFT   -> ``p.+LEFT+``

    fn of_dot_exp(collisions: &Collisions, exp_base: &pl::Exp, atom: &pl::Atom) -> Prose {
        Prose::code(Code::of_dot_exp(collisions, exp_base, atom))
    }

    // - Index expressions
    //
    //   n*[m]   -> ``n^{asterisk}^[m]``

    fn of_idx_exp(collisions: &Collisions, exp_base: &pl::Exp, exp_idx: &pl::Exp) -> Prose {
        Prose::code(Code::of_idx_exp(collisions, exp_base, exp_idx))
    }

    // - Slice expressions
    //
    //   n*[m : n']   -> ``n^{asterisk}^[m`` ``:`` ``n']``

    fn of_slice_exp(
        collisions: &Collisions,
        exp_base: &pl::Exp,
        exp_idx: &pl::Exp,
        exp_len: &pl::Exp,
    ) -> Prose {
        Prose::code(Code::of_slice_exp(collisions, exp_base, exp_idx, exp_len))
    }

    // - Update expressions
    //
    //   p[.LEFT = n]   -> ``p`` with ``+LEFT+`` set to ``n``

    fn of_upd_exp(
        collisions: &Collisions,
        exp_base: &pl::Exp,
        path: &pl::Path,
        exp_field: &pl::Exp,
    ) -> Prose {
        let code_base = Code::of_exp(collisions, exp_base);
        let code_path = Code::of_path(collisions, path);
        let code_field = Code::of_exp(collisions, exp_field);
        Prose::seq([
            Prose::code(code_base),
            Prose::text(" with "),
            Prose::code(code_path),
            Prose::text(" set to "),
            Prose::code(code_field),
        ])
    }

    // - Function calls
    //
    //   $modulo(n, 42), hinted %0 "mod" %1   -> ``n`` mod ``42``<sup>$A#modulo</sup>
    //   $e_num(n), unhinted                  -> xref:#A.e_num[``$e_num(n)``]

    fn of_call_exp(
        collisions: &Collisions,
        exp: &pl::Exp,
        name: &pl::Name,
        targs: &[pl::Targ],
        args: &[pl::Arg],
    ) -> Prose {
        // Unhinted calls keep their code form
        let Some(hint) = exp
            .hints
            .node
            .prose_in
            .as_ref()
            .or(exp.hints.node.prose_true.as_ref())
        else {
            return Prose::code(Code::of_call_exp(collisions, &exp.hints.span, name, targs, args));
        };
        let prose_call = alternate(
            hint,
            &|text_body| reindent_lines(0, text_body),
            &|arg| Prose::of_arg(collisions, arg),
            args,
            false,
        );
        // A local function parameter has no anchor
        let Some(qid) = name.as_qualified() else {
            return prose_call;
        };
        let mut qid_link = qid.clone();
        qid_link.id.span = hint.span;
        let link = Link::Subject(Subject::Function(qid_link));
        Prose::seq([prose_call, Prose::hint_name(link, string_of_defname(qid))])
    }

    // - Iterated expressions
    //
    //   $e_num(n)*, unhinted   -> xref:#A.e_num[``$e_num(n)``]``^{asterisk}^``
    //   $is_x(v)*, hinted      -> (xref:#A.is_x[``v`` is x], for each ``v`` in ``v^{asterisk}^``)

    fn of_iter_exp(collisions: &Collisions, exp_inner: &pl::Exp, iter_exp: &pl::ExpIter) -> Prose {
        // Iterations without variables render as their body
        if iter_exp.vars.is_empty() {
            return Prose::of_exp(collisions, exp_inner);
        }
        // Hinted calls read as their template over each element
        let hints = &exp_inner.hints.node;
        let is_hinted_call = matches!(exp_inner.node.node, ExpKind::Call(..))
            && (hints.prose_in.is_some() || hints.prose_true.is_some());
        if is_hinted_call {
            let prose_vars = Prose::of_in_itervars(collisions, iter_exp.iter, &iter_exp.vars);
            return Prose::seq([
                Prose::text("("),
                Prose::of_exp(collisions, exp_inner),
                Prose::text(", for each "),
                prose_vars,
                Prose::text(")"),
            ]);
        }

        Prose::code(Code::of_iter_exp(collisions, exp_inner, iter_exp))
    }
}

// == Patterns
//
//   Nil        -> ``[]``
//   Cons       -> ``_`` ``::`` ``_``
//   Fixed(2)   -> ``[`` ``_/2`` ``]``
//   Some       -> ``(_)``
//   None       -> ``()``

impl Code {
    /// Renders a pattern in its prose-backend notation.
    fn of_pattern(pattern: &pl::Pattern) -> Code {
        match pattern {
            Pattern::Case(mixop) => {
                let mixfix = notation::Mixfix::fill(Rc::clone(mixop), |_| ());
                Code::of_mixfix(mixfix.as_ref(), &|()| Code::token("%"))
            }
            Pattern::List(ListPattern::Cons) => Code::token("_ :: _"),
            Pattern::List(ListPattern::Fixed(num_elems)) => {
                Code::token(format!("[ _/{num_elems} ]"))
            }
            Pattern::List(ListPattern::Nil) => Code::token("[]"),
            Pattern::Opt(OptPattern::Some) => Code::token("(_)"),
            Pattern::Opt(OptPattern::None) => Code::token("()"),
        }
    }
}

// == Paths

impl Code {
    // - Path
    //
    //   p[.LEFT = n]           -> ``p`` with ``+LEFT+`` set to ``n``
    //   t[ [n_len] = t_new ]   -> ``t`` with ``[n~len~]`` set to ``t~new~``

    /// Renders an update path.
    fn of_path(collisions: &Collisions, path: &pl::Path) -> Code {
        match &path.node {
            pl::PathKind::Root => Code::of_root_path(),
            pl::PathKind::Idx(path_base, exp_idx) => {
                Code::of_idx_path(collisions, path_base, exp_idx)
            }
            pl::PathKind::Slice(path_base, exp_idx, exp_len) => {
                Code::of_slice_path(collisions, path_base, exp_idx, exp_len)
            }
            pl::PathKind::Dot(path_base, atom) => Code::of_dot_path(collisions, path_base, atom),
        }
    }

    // - Root paths
    //
    //   (root)   -> (empty)

    fn of_root_path() -> Code {
        Code::Empty
    }

    // - Index paths
    //
    //   t[ [n_len] = t_new ]   -> ``t`` with ``[n~len~]`` set to ``t~new~``

    fn of_idx_path(collisions: &Collisions, path_base: &pl::Path, exp_idx: &pl::Exp) -> Code {
        let code_base = Code::of_path(collisions, path_base);
        let code_idx = Code::of_exp(collisions, exp_idx);
        Code::seq([code_base, Code::token("{startsb}"), code_idx, Code::token("]")])
    }

    // - Slice paths
    //
    //   p[[i : j] = n]   -> ``p`` with ``[i`` ``:`` ``j]`` set to ``n``

    fn of_slice_path(
        collisions: &Collisions,
        path_base: &pl::Path,
        exp_idx: &pl::Exp,
        exp_len: &pl::Exp,
    ) -> Code {
        let code_base = Code::of_path(collisions, path_base);
        let code_idx = Code::of_exp(collisions, exp_idx);
        let code_len = Code::of_exp(collisions, exp_len);
        Code::seq([
            code_base,
            Code::token("{startsb}"),
            code_idx,
            Code::token(" : "),
            code_len,
            Code::token("]"),
        ])
    }

    // - Field paths
    //
    //   p[.LEFT = n]   -> ``p`` with ``+LEFT+`` set to ``n``

    fn of_dot_path(collisions: &Collisions, path_base: &pl::Path, atom: &pl::Atom) -> Code {
        let code_atom = Code::of_atom(atom);
        // The first field in a path has no leading dot
        if matches!(path_base.node, pl::PathKind::Root) {
            return code_atom;
        }

        let code_base = Code::of_path(collisions, path_base);
        Code::seq([code_base, Code::token("."), code_atom])
    }
}

// == Parameters
//
//   $i_if(n, m), unhinted                    -> xref:#A.i_if[$i_if(n, m)]
//   table $is_defaultable_typeIR(typeIR'')   -> | (``typeIR''``) | Result

impl Code {
    fn of_param(collisions: &Collisions, param: &pl::Param) -> Code {
        match &param.node {
            pl::ParamKind::Exp(_, exp) => Code::of_exp(collisions, exp),
            pl::ParamKind::Def(id, _, _, _) => Code::token(string_of_defname(id)),
        }
    }

    fn of_params(collisions: &Collisions, params: &[pl::Param]) -> Code {
        if params.is_empty() {
            return Code::Empty;
        }

        let code_params =
            Code::join(", ", params.iter().map(|param| Code::of_param(collisions, param)));
        Code::seq([Code::token("("), code_params, Code::token(")")])
    }
}

impl Prose {
    fn of_param(collisions: &Collisions, param: &pl::Param) -> Prose {
        match &param.node {
            pl::ParamKind::Exp(_, exp) => Prose::of_exp(collisions, exp),
            pl::ParamKind::Def(id, _, _, _) => Prose::code(Code::token(string_of_defname(id))),
        }
    }

    fn of_params(collisions: &Collisions, params: &[pl::Param]) -> Prose {
        if params.is_empty() {
            return Prose::Empty;
        }

        let prose_params = Prose::join(
            ", ",
            params
                .iter()
                .map(|param| Prose::of_param(collisions, param)),
        );
        Prose::seq([Prose::text("("), prose_params, Prose::text(")")])
    }
}

// == Type arguments
//
//   <nat, text>   -> <nat, text>
//   (none)        -> (empty)

fn string_of_targs(collisions: &Collisions, targs: &[pl::Targ]) -> String {
    if targs.is_empty() {
        return String::new();
    }

    let texts_targ: Vec<String> = targs
        .iter()
        .map(|targ| {
            targ.map_names(&|name_typ| collisions.typ(name_typ))
                .to_string()
        })
        .collect();
    let text_targs = texts_targ.join(", ");
    format!("<{text_targs}>")
}

// == Arguments
//
//   $e_num(n)   -> xref:#A.e_num[``$e_num(n)``]

impl Code {
    fn of_arg(collisions: &Collisions, arg: &pl::Arg) -> Code {
        match &arg.node {
            pl::ArgKind::Exp(exp) => Code::of_exp(collisions, exp),
            pl::ArgKind::Def(name) => Code::token(string_of_defname(name)),
        }
    }

    /// Renders a nonempty argument list with parentheses.
    fn of_args(collisions: &Collisions, args: &[pl::Arg]) -> Code {
        if args.is_empty() {
            return Code::Empty;
        }

        let code_args = Code::join(", ", args.iter().map(|arg| Code::of_arg(collisions, arg)));
        Code::seq([Code::token("("), code_args, Code::token(")")])
    }
}

impl Prose {
    fn of_arg(collisions: &Collisions, arg: &pl::Arg) -> Prose {
        match &arg.node {
            pl::ArgKind::Exp(exp) => Prose::of_exp(collisions, exp),
            pl::ArgKind::Def(name) => Prose::code(Code::token(string_of_defname(name))),
        }
    }
}

// == Case analysis

impl Prose {
    // - Guard
    //
    //   t'* matches []   -> ``t'^{asterisk}^`` matches pattern ``[]``
    //   let t_h be t'*   -> let ``t~h~`` be ``t'^{asterisk}^``

    /// Describes a case guard against its scrutinee.
    fn of_guard(collisions: &Collisions, exp_scrut: &pl::Exp, guard: &pl::Guard) -> Prose {
        match guard {
            pl::Guard::Bool(true) => Prose::of_true_guard(collisions, exp_scrut),
            pl::Guard::Bool(false) => Prose::of_false_guard(collisions, exp_scrut),
            pl::Guard::Cmp(op, _, exp) => Prose::of_cmp_guard(collisions, exp_scrut, op, exp),
            pl::Guard::Sub(typ) => Prose::of_sub_guard(collisions, exp_scrut, typ),
            pl::Guard::LetSub(typ, exp_l) => {
                Prose::of_let_sub_guard(collisions, exp_scrut, typ, exp_l)
            }
            pl::Guard::Match(pattern) => Prose::of_match_guard(collisions, exp_scrut, pattern),
            pl::Guard::LetMatch(_, exp_l) => {
                Prose::of_let_match_guard(collisions, exp_scrut, exp_l)
            }
            pl::Guard::Mem(exp) => Prose::of_mem_guard(collisions, exp_scrut, exp),
        }
    }

    // - True guards
    //
    //   b, guarded by true   -> ``b``

    fn of_true_guard(collisions: &Collisions, exp_scrut: &pl::Exp) -> Prose {
        Prose::of_exp(collisions, exp_scrut)
    }

    // - False guards
    //
    //   n <- m*, guarded by false   -> ``n`` is not in ``m^{asterisk}^``

    fn of_false_guard(collisions: &Collisions, exp_scrut: &pl::Exp) -> Prose {
        Prose::of_negated_exp(collisions, exp_scrut)
    }

    // - Comparison guards
    //
    //   b, guarded by = true   -> ``b`` is equal to ``true``

    fn of_cmp_guard(
        collisions: &Collisions,
        exp_scrut: &pl::Exp,
        op: &pl::CmpOp,
        exp: &pl::Exp,
    ) -> Prose {
        let prose_scrut = Prose::of_exp(collisions, exp_scrut);
        let text_op = string_of_cmpop(*op);
        let prose_exp = Prose::of_exp(collisions, exp);
        Prose::seq([prose_scrut, Prose::text(format!(" {text_op} ")), prose_exp])
    }

    // - Subtype guards
    //
    //   v, guarded by <: datum   -> ``v`` has type ``datum``

    fn of_sub_guard(collisions: &Collisions, exp_scrut: &pl::Exp, typ: &pl::Typ) -> Prose {
        let code_scrut = Code::of_exp(collisions, exp_scrut);
        let code_typ = Code::of_typ(collisions, typ);
        Prose::seq([Prose::code(code_scrut), Prose::text(" has type "), Prose::code(code_typ)])
    }

    // - Subtype binding guards
    //
    //   v, guarded by let x <: datum   -> ``v`` is a ``datum``, call it ``x``

    fn of_let_sub_guard(
        collisions: &Collisions,
        exp_scrut: &pl::Exp,
        typ: &pl::Typ,
        exp_l: &pl::Exp,
    ) -> Prose {
        Prose::of_sub_binding(collisions, exp_l, exp_scrut, typ)
    }

    // - Pattern guards
    //
    //   t'*, guarded by []   -> ``t'^{asterisk}^`` has the form ``[]``

    fn of_match_guard(
        collisions: &Collisions,
        exp_scrut: &pl::Exp,
        pattern: &pl::Pattern,
    ) -> Prose {
        let prose_scrut = Prose::of_exp(collisions, exp_scrut);
        let code_pattern = Code::of_pattern(pattern);
        Prose::seq([prose_scrut, Prose::text(" has the form "), Prose::code(code_pattern)])
    }

    // - Pattern binding guards
    //
    //   v, guarded by let ?()   -> ``v`` has the form ``?()``

    fn of_let_match_guard(collisions: &Collisions, exp_scrut: &pl::Exp, exp_l: &pl::Exp) -> Prose {
        Prose::of_form_binding(collisions, exp_l, exp_scrut)
    }

    // - Membership guards
    //
    //   n, guarded by <- m*   -> ``n`` is in ``m^{asterisk}^``

    fn of_mem_guard(collisions: &Collisions, exp_scrut: &pl::Exp, exp: &pl::Exp) -> Prose {
        let prose_scrut = Prose::of_exp(collisions, exp_scrut);
        let prose_exp = Prose::of_exp(collisions, exp);
        Prose::seq([prose_scrut, Prose::text(" is in "), prose_exp])
    }
}

// == Rendering context

/// Renders prose bodies with shared document anchors and markup warnings.
///
/// Inputs retain prosify's validated hints, synthesized relation outputs,
/// and stamped fallthrough destinations.
pub struct Renderer<'ctx, 'a> {
    anchor_ctx: &'ctx mut AnchorContext<'a>,
    collisions: &'ctx Collisions,
    warnings: &'ctx mut Vec<Report>,
}

/// A tier instruction ready to fold inline or nest below its enclosing head.
enum Rendered {
    /// Appends prose directly to the optional enclosing heading.
    Inline(Prose),
    /// Appends a dispatch target and capitalizes the composed heading.
    InlineGoto(Prose),
    /// Keeps a block below the heading instead of folding it into prose.
    Nested(Block),
}

/// Renders one tier payload while preserving the shared renderer state.
type RenderTier<'ctx, 'a, Tier> =
    fn(&mut Renderer<'ctx, 'a>, &Context, usize, bool, &pl::Instr<Tier>, &Tier) -> Rendered;

impl<'ctx, 'a> Renderer<'ctx, 'a> {
    /// Starts a renderer sharing the document's link resolution and warnings.
    pub fn new(
        anchor_ctx: &'ctx mut AnchorContext<'a>,
        collisions: &'ctx Collisions,
        warnings: &'ctx mut Vec<Report>,
    ) -> Self {
        Self { anchor_ctx, collisions, warnings }
    }

    /// Borrows the renderer with `collisions` in place, as inside a relation or function.
    fn scoped<'b>(&'b mut self, collisions: &'b Collisions) -> Renderer<'b, 'a> {
        Renderer { anchor_ctx: &mut *self.anchor_ctx, collisions, warnings: &mut *self.warnings }
    }

    /// Renders a stamped destination as a marker, or nothing for an infallible step.
    fn of_fallthrough(&self, ctx: &Context, fallthrough_opt: Option<&pl::Fallthrough>) -> Prose {
        Prose::of_fallthrough_opt(self.anchor_ctx, ctx, fallthrough_opt)
    }
}

// == Instructions

impl<'ctx, 'a> Renderer<'ctx, 'a> {
    // - Tier results
    //
    //   Inline under ". If ``b`` is equal to ``true``:"
    //   -> . If ``b`` is equal to ``true``: return ``X~t~``.
    //
    //   InlineGoto under ". If ``nat'^{asterisk}^`` matches pattern ``[]``:"
    //   -> ... matches pattern ``[]``: goto xref:#A.Even-nil[nil]
    //
    //   Nested under ". Else:"
    //   -> . Else:
    //       .. Let ``t~h~`` ``{two-colons}`` ``t~t~^{asterisk}^`` be ``t^{asterisk}^``.

    /// Composes a tier result with the enclosing instruction head.
    fn compose(block_head: Option<Block>, singleton: bool, rendered: Rendered) -> Block {
        match rendered {
            Rendered::Inline(prose_tail) => {
                let block_tail = Block::inline(prose_tail);
                match block_head {
                    Some(block_head) => Block::concat([block_head, block_tail]),
                    None => block_tail,
                }
            }
            Rendered::InlineGoto(prose_tail) => {
                let block_tail = Block::inline(prose_tail);
                let block = match block_head {
                    Some(block_head) => Block::concat([block_head, block_tail]),
                    None => block_tail,
                };
                block.capitalize_first()
            }
            Rendered::Nested(block) if !singleton => block,
            Rendered::Nested(block) => match block_head {
                Some(block_head) => Block::seq([block_head, block]),
                None => Block::concat([Block::raw("\n"), Block::seq([block])]),
            },
        }
    }

    // - Instruction
    //
    //   -- if $(n < m)   -> . Check that ``n`` is less than ``m``.
    //   -- debug n       -> . (debug: ``n``)

    /// Renders one shared or tier-specific instruction.
    fn render_instr<Tier>(
        &mut self,
        ctx: &Context,
        level: usize,
        render_tier: RenderTier<'ctx, 'a, Tier>,
        instr: &pl::Instr<Tier>,
    ) -> Block {
        let prose_fallthrough = self.of_fallthrough(ctx, instr.node.note.as_ref());
        match &instr.node.node {
            pl::InstrKind::If(if_instr) => {
                self.render_if_instr(ctx, level, render_tier, prose_fallthrough, if_instr)
            }
            pl::InstrKind::IfLetSub(instr) => {
                self.render_if_let_sub_instr(ctx, level, render_tier, prose_fallthrough, instr)
            }
            pl::InstrKind::IfLetMatch(instr) => {
                self.render_if_let_match_instr(ctx, level, render_tier, prose_fallthrough, instr)
            }
            pl::InstrKind::Check(check_instr) => {
                self.render_check_instr(ctx, level, render_tier, prose_fallthrough, check_instr)
            }
            pl::InstrKind::CheckLetMatch(instr) => {
                self.render_check_let_match_instr(ctx, level, render_tier, prose_fallthrough, instr)
            }
            pl::InstrKind::Hold(hold_instr) => self.render_hold_instr(
                ctx,
                level,
                render_tier,
                instr,
                prose_fallthrough,
                hold_instr,
            ),
            pl::InstrKind::Case(case_instr) => {
                self.render_case_instr(ctx, level, render_tier, instr, case_instr)
            }
            pl::InstrKind::Let(let_instr) => {
                Self::render_let_instr(self.collisions, level, prose_fallthrough, let_instr)
            }
            pl::InstrKind::LetEach(let_each_instr) => Self::render_let_each_instr(
                self.collisions,
                level,
                prose_fallthrough,
                let_each_instr,
            ),
            pl::InstrKind::Debug(debug_instr) => {
                Self::render_debug_instr(self.collisions, level, prose_fallthrough, debug_instr)
            }
            pl::InstrKind::Destruct(destruct_instr) => Self::render_destruct_instr(
                self.collisions,
                level,
                prose_fallthrough,
                destruct_instr,
            ),
            pl::InstrKind::DestructEach(destruct_each_instr) => Self::render_destruct_each_instr(
                self.collisions,
                level,
                prose_fallthrough,
                destruct_each_instr,
            ),
            pl::InstrKind::Tier(tier_instr) => {
                self.render_tier_instr(ctx, level, render_tier, instr, tier_instr)
            }
        }
    }

    // - Instruction sequences
    //
    //   $ite<X>(true, X_t, X_f) = X_t   -> . If ``b`` is equal to ``true``: return ``X~t~``.

    /// Renders instructions under an optional heading.
    fn render_instrs<Tier>(
        &mut self,
        ctx: &Context,
        level: usize,
        block_head: Option<Block>,
        render_tier: RenderTier<'ctx, 'a, Tier>,
        block: &pl::Block<Tier>,
    ) -> Block {
        // Fold a lone tier instruction into the enclosing heading
        if let [instr] = block.instrs.as_slice()
            && let pl::InstrKind::Tier(tier_instr) = &instr.node.node
        {
            let rendered = render_tier(self, ctx, level, true, instr, &tier_instr.tier);
            return Self::compose(block_head, true, rendered);
        }

        // Render general blocks as a sequence below the optional heading
        let blocks_rendered: Vec<Block> = block
            .instrs
            .iter()
            .map(|instr| self.render_instr(ctx, level, render_tier, instr))
            .collect();
        match block_head {
            Some(block_head) => Block::seq(std::iter::once(block_head).chain(blocks_rendered)),
            None => Block::concat([Block::raw("\n"), Block::seq(blocks_rendered)]),
        }
    }

    /// Appends continuation instructions below a check heading at the same level.
    fn render_continuation<Tier>(
        &mut self,
        ctx: &Context,
        level: usize,
        block_head: Block,
        render_tier: RenderTier<'ctx, 'a, Tier>,
        block: &pl::Block<Tier>,
    ) -> Block {
        // Empty continuations leave the heading alone
        if block.instrs.is_empty() {
            return block_head;
        }

        let blocks_rendered = block
            .instrs
            .iter()
            .map(|instr| self.render_instr(ctx, level, render_tier, instr));
        Block::seq(std::iter::once(block_head).chain(blocks_rendered))
    }

    // - Otherwise blocks
    //
    //   def $starts_with(t, t_prefix) = false
    //     -- otherwise
    //   -> . +++<span id="func:A.starts_with-else"></span>+++Otherwise: return ``false``.

    /// Serializes an otherwise block with its definition-based destination.
    fn render_elseblock<Tier>(
        &mut self,
        def_kind: DefKind,
        qid_def: &pl::QId,
        render_tier: RenderTier<'ctx, 'a, Tier>,
        block_opt: Option<&pl::Block<Tier>>,
    ) -> String {
        // Omit absent and empty otherwise blocks
        let Some(block) = block_opt.filter(|block| !block.instrs.is_empty()) else {
            return String::new();
        };
        // Declare each definition's otherwise destination once per document batch
        let anchor_else = self.anchor_ctx.otherwise(def_kind, &qid_def.to_string());
        let text_anchor = if self.anchor_ctx.claim_anchor(&anchor_else) {
            format!("+++<span id=\"{anchor_else}\"></span>+++")
        } else {
            String::new()
        };
        // Nothing recovers from a failure inside the otherwise block
        let ctx = Context::new(def_kind, qid_def);
        let block_body = self.render_instrs(&ctx, 1, None, render_tier, block);
        let text_body = serialize::ser_block(self.anchor_ctx, self.warnings, &block_body);
        let text_bullet = serialize::adoc_ordered_bullet(0);
        format!("\n\n{text_bullet}{text_anchor}Otherwise:{text_body}")
    }
}

impl Prose {
    // - Iteration suffixes
    //
    //   -- if typeIR? matches (_), iterated over typeIR?*
    //   -> Check that ``typeIR^?^`` is defined, for all ``typeIR^?^`` in ``typeIR^?^^{asterisk}^``.

    fn of_iterexp_suffix(collisions: &Collisions, iter_exps: &[pl::ExpIter]) -> Prose {
        // Collect every expression iterator binding in source order
        let proses: Vec<Prose> = iter_exps
            .iter()
            .flat_map(|iter_exp| {
                let iter = iter_exp.iter;
                iter_exp
                    .vars
                    .iter()
                    .map(move |var| Prose::of_in_itervar(collisions, iter, var))
            })
            .collect();
        // Omit the quantifier when no variables are bound
        if proses.is_empty() {
            return Prose::Empty;
        }

        let prose_vars = Prose::of_list(proses);
        Prose::seq([Prose::text(", for all "), prose_vars])
    }

    fn of_iterinstr_suffix(collisions: &Collisions, iter_instrs: &[pl::InstrIter]) -> Prose {
        // Collect every instruction iterator binding in source order
        let proses: Vec<Prose> = iter_instrs
            .iter()
            .flat_map(|iter_instr| {
                let iter = iter_instr.iter;
                iter_instr
                    .vars_bound
                    .iter()
                    .map(move |var| Prose::of_in_itervar(collisions, iter, var))
            })
            .collect();
        // Omit the quantifier when no variables are bound
        if proses.is_empty() {
            return Prose::Empty;
        }

        let prose_vars = Prose::of_list(proses);
        Prose::seq([Prose::text(", for each "), prose_vars])
    }

    /// Renders the `, for each` suffix of an each-iteration.
    fn of_eachiter_suffix(collisions: &Collisions, each_iter: &pl::EachIter) -> Prose {
        // Omit the quantifier when no variables are bound
        if each_iter.vars_bound.is_empty() {
            return Prose::Empty;
        }

        let prose_vars = Prose::of_in_itervars(collisions, each_iter.iter, &each_iter.vars_bound);
        Prose::seq([Prose::text(", for each "), prose_vars])
    }
}

impl<'ctx, 'a> Renderer<'ctx, 'a> {
    // - Iteration blocks
    //
    //   -- (if m = $(n + 1))*   -> . For each ``n`` in ``n^{asterisk}^``:
    //                              +
    //                              --
    //                               ** Let ``m`` be ``n`` ``{plus}`` ``1``.
    //                              --
    //                              +
    //                              Let ``m^{asterisk}^`` be the resulting list.

    /// Wraps a body in nested iteration blocks and binds visible outputs.
    fn render_iterinstrs(
        collisions: &Collisions,
        level: usize,
        prose_fallthrough: Prose,
        iter_instrs: &[pl::InstrIter],
        render_body: &dyn Fn(usize) -> Block,
    ) -> Block {
        Self::render_iterinstr_levels(
            collisions,
            level,
            true,
            &prose_fallthrough,
            iter_instrs,
            render_body,
        )
    }

    /// Opens one iteration block per level, marking the outermost one with the fallthrough.
    fn render_iterinstr_levels(
        collisions: &Collisions,
        level: usize,
        outermost: bool,
        prose_fallthrough: &Prose,
        iter_instrs: &[pl::InstrIter],
        render_body: &dyn Fn(usize) -> Block,
    ) -> Block {
        // Finish recursion at the caller-supplied body
        let Some((iter_instr, iter_instrs_tail)) = iter_instrs.split_last() else {
            return render_body(level);
        };
        // Keep only outputs that appear in the rendered binding
        let vars_output: Vec<&pl::Var> = iter_instr
            .vars_bind
            .iter()
            .filter(|var| !var.name.id().node.starts_with('_'))
            .collect();
        // Render inner iteration levels before their enclosing open block
        let block_inner = Self::render_iterinstr_levels(
            collisions,
            level + 1,
            false,
            prose_fallthrough,
            iter_instrs_tail,
            render_body,
        );
        let prose_vars_bound =
            Prose::of_in_itervars(collisions, iter_instr.iter, &iter_instr.vars_bound);
        // Only the outermost iteration carries the step's fallthrough
        let prose_label = if outermost { prose_fallthrough.clone() } else { Prose::Empty };
        let prose_head =
            Prose::seq([Prose::text("For each "), prose_vars_bound, Prose::text(":"), prose_label]);
        // Bind visible outputs after closing the iteration body
        let block_body = if vars_output.is_empty() {
            Block::concat([Block::raw("+\n--\n"), block_inner, Block::raw("\n--\n")])
        } else {
            let prose_vars_output =
                Prose::of_out_itervars(collisions, iter_instr.iter, &vars_output);
            let text_noun = string_of_iter(iter_instr.iter);
            let text_suffix = if vars_output.len() > 1 { "s" } else { "" };
            let prose_binding = Prose::seq([
                Prose::text("Let "),
                prose_vars_output,
                Prose::text(format!(" be the resulting {text_noun}{text_suffix}.")),
            ]);
            Block::concat([
                Block::raw("+\n--\n"),
                block_inner,
                Block::raw("\n--\n+\n"),
                Block::inline(prose_binding),
            ])
        };
        Block::item(level, ItemKind::Ordered(None), prose_head, block_body)
    }

    // - Conditions

    /// Renders a conditional with its body nested under the heading.
    fn render_if_instr<Tier>(
        &mut self,
        ctx: &Context,
        level: usize,
        render_tier: RenderTier<'ctx, 'a, Tier>,
        prose_fallthrough: Prose,
        instr_if: &pl::IfInstr<Tier>,
    ) -> Block {
        let prose_cond = Prose::of_exp(self.collisions, &instr_if.exp);
        let prose_suffix = Prose::of_iterexp_suffix(self.collisions, &instr_if.iter_exps);
        let prose_head = Prose::seq([
            Prose::text("If "),
            prose_cond,
            prose_suffix,
            Prose::text(":"),
            prose_fallthrough,
        ]);
        let block_head = Block::item_ordered(level, prose_head);
        self.render_instrs(ctx, level + 1, Some(block_head), render_tier, &instr_if.block)
    }

    /// Renders an explicit subtype binding and its nested body.
    fn render_if_let_sub_instr<Tier>(
        &mut self,
        ctx: &Context,
        level: usize,
        render_tier: RenderTier<'ctx, 'a, Tier>,
        prose_fallthrough: Prose,
        instr: &pl::IfLetSubInstr<Tier>,
    ) -> Block {
        let prose_binding =
            Prose::of_sub_binding(self.collisions, &instr.exp_l, &instr.exp_r, &instr.target);
        let prose_head =
            Prose::seq([Prose::text("If "), prose_binding, Prose::text(":"), prose_fallthrough]);
        let block_head = Block::item_ordered(level, prose_head);
        self.render_instrs(ctx, level + 1, Some(block_head), render_tier, &instr.block)
    }

    /// Renders an explicit pattern binding and its nested body.
    fn render_if_let_match_instr<Tier>(
        &mut self,
        ctx: &Context,
        level: usize,
        render_tier: RenderTier<'ctx, 'a, Tier>,
        prose_fallthrough: Prose,
        instr: &pl::IfLetMatchInstr<Tier>,
    ) -> Block {
        // Read an option unwrap as "e is some y"
        let prose_binding = match (&instr.pattern, &instr.exp_l.node.node) {
            (Pattern::Opt(OptPattern::Some), ExpKind::Opt(Some(exp_value))) => Prose::seq([
                Prose::of_exp(self.collisions, &instr.exp_r),
                Prose::text(" is some "),
                Prose::of_exp(self.collisions, exp_value),
            ]),
            _ => Prose::of_form_binding(self.collisions, &instr.exp_l, &instr.exp_r),
        };
        let prose_head =
            Prose::seq([Prose::text("If "), prose_binding, Prose::text(":"), prose_fallthrough]);
        let block_head = Block::item_ordered(level, prose_head);
        self.render_instrs(ctx, level + 1, Some(block_head), render_tier, &instr.block)
    }

    /// Renders a required pattern binding followed by its body at the same level.
    fn render_check_let_match_instr<Tier>(
        &mut self,
        ctx: &Context,
        level: usize,
        render_tier: RenderTier<'ctx, 'a, Tier>,
        prose_fallthrough: Prose,
        instr: &pl::CheckLetMatchInstr<Tier>,
    ) -> Block {
        // Read an option unwrap as "let some y be e"
        let prose_binding = match (&instr.pattern, &instr.exp_l.node.node) {
            (Pattern::Opt(OptPattern::Some), ExpKind::Opt(Some(exp_value))) => Prose::seq([
                Prose::text("let some "),
                Prose::of_exp(self.collisions, exp_value),
                Prose::text(" be "),
                Prose::of_exp(self.collisions, &instr.exp_r),
            ]),
            _ => Prose::of_binding(self.collisions, &instr.exp_l, &instr.exp_r),
        };
        let prose_head =
            Prose::seq([prose_binding, Prose::text("."), prose_fallthrough]).capitalize_first();
        let block_head = Block::item_ordered(level, prose_head);
        self.render_continuation(ctx, level, block_head, render_tier, &instr.block)
    }

    /// Renders a required condition followed by its body at the same level.
    fn render_check_instr<Tier>(
        &mut self,
        ctx: &Context,
        level: usize,
        render_tier: RenderTier<'ctx, 'a, Tier>,
        prose_fallthrough: Prose,
        instr_check: &pl::CheckInstr<Tier>,
    ) -> Block {
        let prose_cond = Prose::of_exp(self.collisions, &instr_check.exp);
        let prose_suffix = Prose::of_iterexp_suffix(self.collisions, &instr_check.iter_exps);
        let prose_head = Prose::seq([
            Prose::text("Check that "),
            prose_cond,
            prose_suffix,
            Prose::text("."),
            prose_fallthrough,
        ]);
        let block_head = Block::item_ordered(level, prose_head);
        self.render_continuation(ctx, level, block_head, render_tier, &instr_check.block)
    }

    // - Hold instructions
    //
    //   rule Even/cons: |- n_a :: n_b :: n*
    //     -- Even: |- n*
    //   -> . If ``n^{asterisk}^`` has even length<sup>A#Even</sup>: then, the relation holds.

    /// Builds the heading of a positive or negative relation holding branch.
    fn render_hold_head<Tier>(
        collisions: &Collisions,
        level: usize,
        instr: &pl::Instr<Tier>,
        prose_fallthrough: Prose,
        hold_instr: &pl::HoldInstr<Tier>,
        hold: bool,
    ) -> Block {
        let hint_opt =
            if hold { &instr.hints.node.prose_true } else { &instr.hints.node.prose_false };
        let span = hint_opt
            .as_ref()
            .map_or(&instr.hints.span, |hint| &hint.span);
        let mut qid_link = hold_instr.qid.clone();
        qid_link.id.span = *span;
        let link = Link::Subject(Subject::Relation(qid_link));
        let prose_cond = match hint_opt {
            // Hinted relations describe the branch condition in prose
            Some(hint) => {
                let exps = hold_instr.not_exp.args().iter().collect::<Vec<_>>();
                let prose_hint = alternate(
                    hint,
                    &|text_body| reindent_lines(0, text_body),
                    &|&exp| Prose::of_exp(collisions, exp),
                    &exps,
                    false,
                );
                let prose_name = Prose::hint_name(link, hold_instr.qid.to_string());
                Prose::seq([prose_hint, prose_name])
            }
            // Unhinted relations show their notation followed by the verdict
            None => {
                let code_not = Code::of_mixfix(hold_instr.not_exp.as_ref(), &|exp| {
                    Code::of_exp(collisions, exp)
                });
                let prose_rel = Prose::link(link, Prose::code(code_not));
                let text_verdict = if hold { " holds" } else { " does not hold" };
                Prose::seq([prose_rel, Prose::text(text_verdict)])
            }
        };
        let prose_suffix = Prose::of_iterexp_suffix(collisions, &hold_instr.iter_exps);
        let prose_head = Prose::seq([
            Prose::text("If "),
            prose_cond,
            prose_suffix,
            Prose::text(":"),
            prose_fallthrough,
        ]);
        Block::item_ordered(level, prose_head)
    }

    /// Renders positive, negative, or two-sided relation holding branches.
    fn render_hold_instr<Tier>(
        &mut self,
        ctx: &Context,
        level: usize,
        render_tier: RenderTier<'ctx, 'a, Tier>,
        instr: &pl::Instr<Tier>,
        prose_fallthrough: Prose,
        hold_instr: &pl::HoldInstr<Tier>,
    ) -> Block {
        // Render the selected one-sided or two-sided branch structure
        match &hold_instr.hold_case {
            pl::HoldCase::Hold(block, _) => {
                let block_head = Self::render_hold_head(
                    self.collisions,
                    level,
                    instr,
                    prose_fallthrough,
                    hold_instr,
                    true,
                );
                self.render_instrs(ctx, level + 1, Some(block_head), render_tier, block)
            }
            pl::HoldCase::NotHold(block, _) => {
                let block_head = Self::render_hold_head(
                    self.collisions,
                    level,
                    instr,
                    prose_fallthrough,
                    hold_instr,
                    false,
                );
                self.render_instrs(ctx, level + 1, Some(block_head), render_tier, block)
            }
            pl::HoldCase::Both(block_hold, block_not_hold) => {
                let block_head_hold = Self::render_hold_head(
                    self.collisions,
                    level,
                    instr,
                    prose_fallthrough,
                    hold_instr,
                    true,
                );
                let block_branch_hold = self.render_instrs(
                    ctx,
                    level + 1,
                    Some(block_head_hold),
                    render_tier,
                    block_hold,
                );
                let block_head_else = Block::item_ordered(level, Prose::text("Else:"));
                let block_branch_else = self.render_instrs(
                    ctx,
                    level + 1,
                    Some(block_head_else),
                    render_tier,
                    block_not_hold,
                );
                Block::seq([block_branch_hold, block_branch_else])
            }
        }
    }

    // - Case instructions
    //
    //   def $join_text(eps, t_sep) = ""
    //   def $join_text([ t_h ], t_sep) = t_h
    //   -> . If ``t'^{asterisk}^`` matches pattern ``[]``: return ``""``.
    //      . Else if let ``t~h~`` be ``t'^{asterisk}^``: return ``t~h~``.

    /// Renders an if/else-if case ladder with explicit guards.
    fn render_case_instr<Tier>(
        &mut self,
        ctx: &Context,
        level: usize,
        render_tier: RenderTier<'ctx, 'a, Tier>,
        instr: &pl::Instr<Tier>,
        case_instr: &pl::CaseInstr<Tier>,
    ) -> Block {
        let num_cases = case_instr.cases.len();
        let mut blocks_case = Vec::with_capacity(num_cases);
        for (idx, case) in case_instr.cases.iter().enumerate() {
            let is_else =
                idx > 0 && idx + 1 == num_cases && case_instr.totality == pl::Totality::Total;
            let keyword = if idx == 0 { "If " } else { "Else if " };
            // The first heading also evaluates the scrutinee
            let fallthrough_opt = if idx == 0 {
                instr.node.note.as_ref().or(case.fallthrough.as_ref())
            } else {
                case.fallthrough.as_ref()
            };
            let prose_fallthrough = self.of_fallthrough(ctx, fallthrough_opt);
            let prose_head = if is_else {
                Prose::seq([Prose::text("Else:"), prose_fallthrough])
            } else {
                let prose_guard = Prose::of_guard(self.collisions, &case_instr.exp, &case.guard);
                Prose::seq([Prose::text(keyword), prose_guard, Prose::text(":"), prose_fallthrough])
            };
            let block_head = Block::item_ordered(level, prose_head);
            // Eliding a final guard still leaves its binding in the body
            let block_case = if is_else
                && let pl::Guard::LetSub(_, exp_l) | pl::Guard::LetMatch(_, exp_l) = &case.guard
            {
                let prose_binding = Prose::seq([
                    Prose::text("Let "),
                    Prose::code(Code::of_exp(self.collisions, exp_l)),
                    Prose::text(" be "),
                    Prose::of_exp(self.collisions, &case_instr.exp),
                    Prose::text("."),
                ]);
                let block_binding = Block::item_ordered(level + 1, prose_binding);
                let block_body = self.render_continuation(
                    ctx,
                    level + 1,
                    block_binding,
                    render_tier,
                    &case.block,
                );
                Block::seq([block_head, block_body])
            } else {
                self.render_instrs(ctx, level + 1, Some(block_head), render_tier, &case.block)
            };
            blocks_case.push(block_case);
        }
        Block::seq(blocks_case)
    }
}

impl Prose {
    // - Group dispatch links
    //
    //   Even/nil   -> goto xref:#A.Even-nil[nil]

    fn of_group_dispatch(
        anchor_ctx: &AnchorContext<'_>,
        span: &Span,
        qid_rel: &pl::QId,
        id_group: &pl::Id,
    ) -> Prose {
        let anchor_group = anchor_ctx.group(&qid_rel.to_string(), &id_group.node);
        let prose_group = Prose::link(
            Link::Direct(crate::phrase! { node: anchor_group.into(), span: *span }),
            Prose::text(id_group.node.to_string()),
        );
        Prose::seq([Prose::text("goto "), prose_group])
    }
}

impl<'ctx, 'a> Renderer<'ctx, 'a> {
    // - Group dispatch instructions
    //
    //   lone Even/nil under a check   -> ... goto xref:#A.Even-nil[nil]
    //   nested Sign/zero              -> . Goto xref:#A.Sign-zero[zero]

    fn render_group_instr_dispatch(
        &self,
        span: &Span,
        level: usize,
        singleton: bool,
        group_instr: &pl::RuleGroupInstr,
    ) -> Rendered {
        let prose_dispatch = Prose::of_group_dispatch(
            self.anchor_ctx,
            span,
            &group_instr.qid_rel,
            &group_instr.id_group,
        );
        // A lone dispatch folds onto its heading
        if singleton {
            return Rendered::InlineGoto(Prose::seq([Prose::text(" "), prose_dispatch]));
        }

        Rendered::Nested(Block::item_ordered(level, prose_dispatch.capitalize_first()))
    }

    // - Let instructions
    //
    //   -- if m = $(n + 1)            -> . Let ``m`` be ``n`` ``{plus}`` ``1``.
    //   -- if {LEFT n, RIGHT m} = p   -> . Let ``{+LEFT+`` ``n,`` ``+RIGHT+`` ``m}`` be ``p``.

    /// Renders a binding and any instruction iterations around it.
    fn render_let_instr(
        collisions: &Collisions,
        level: usize,
        prose_fallthrough: Prose,
        let_instr: &pl::LetInstr,
    ) -> Block {
        // Detect outputs that require explicit iteration blocks
        let has_output = let_instr
            .iter_instrs
            .iter()
            .flat_map(|iter_instr| &iter_instr.vars_bind)
            .any(|var| !var.name.id().node.starts_with('_'));
        // Keep output-free bindings inline with their iterator suffix
        if !has_output {
            let code_l = Code::of_exp(collisions, &let_instr.exp_l);
            let prose_r = Prose::of_value_exp(collisions, &let_instr.exp_r);
            let prose_suffix = Prose::of_iterinstr_suffix(collisions, &let_instr.iter_instrs);
            let prose_head = Prose::seq([
                Prose::text("Let "),
                Prose::code(code_l),
                Prose::text(" be "),
                prose_r,
                prose_suffix,
                Prose::text("."),
                prose_fallthrough,
            ]);
            return Block::item_ordered(level, prose_head);
        }

        // Nest output-producing bindings under their iteration scopes
        Self::render_iterinstrs(
            collisions,
            level,
            prose_fallthrough,
            &let_instr.iter_instrs,
            &|level| {
                let code_l = Code::of_exp(collisions, &let_instr.exp_l);
                let prose_r = Prose::of_value_exp(collisions, &let_instr.exp_r);
                let prose_head = Prose::seq([
                    Prose::text("Let "),
                    Prose::code(code_l),
                    Prose::text(" be "),
                    prose_r,
                    Prose::text("."),
                ]);
                Block::item_unordered(level, prose_head)
            },
        )
    }

    // - Let-each instructions
    //
    //   -- (if m = $(n + 1))*   -> . Let ``m^{asterisk}^`` be ``n`` ``{plus}`` ``1``,
    //                                for each ``n`` in ``n^{asterisk}^``.

    /// Renders a let-each as one binding with its iterator suffix.
    fn render_let_each_instr(
        collisions: &Collisions,
        level: usize,
        prose_fallthrough: Prose,
        let_each_instr: &pl::LetEachInstr,
    ) -> Block {
        let pl::LetEachInstr { var, exp_r, iter } = let_each_instr;
        let prose_head = Prose::seq([
            Prose::text("Let "),
            Prose::of_out_itervars(collisions, iter.iter, &[var]),
            Prose::text(" be "),
            Prose::of_value_exp(collisions, exp_r),
            Prose::of_eachiter_suffix(collisions, iter),
            Prose::text("."),
            prose_fallthrough,
        ]);
        Block::item_ordered(level, prose_head)
    }

    // - Rule instructions
    //
    //   -- Double: n_t* ~> m*   -> . Let xref:#A.Double[``n~t~^{asterisk}^`` ``+~>+`` ``m^{asterisk}^``].

    /// Renders a relation application and its bound outputs.
    fn render_rule_instr(
        collisions: &Collisions,
        level: usize,
        instr: &pl::Instr<pl::GroupInstr>,
        prose_fallthrough: Prose,
        rule_instr: &pl::RuleInstr,
    ) -> Block {
        // Split the notation into input and output expressions
        let exps = rule_instr.not_exp.args().iter().collect();
        let (exps_input, exps_output) =
            input::split(&rule_instr.input_hint, exps).expect("validated rule input hint");
        // Detect outputs collected by an enclosing iteration
        let has_output = rule_instr
            .iter_instrs
            .iter()
            .flat_map(|iter_instr| &iter_instr.vars_bind)
            .any(|var| !var.name.id().node.starts_with('_'));
        // Apply paired relation hints when both sides are available
        let span = match (&instr.hints.node.prose_in, &instr.hints.node.prose_out) {
            (Some(hint_input), Some(_)) => &hint_input.span,
            _ => &instr.hints.span,
        };
        let mut qid_link = rule_instr.qid.clone();
        qid_link.id.span = *span;
        let link = Link::Subject(Subject::Relation(qid_link));
        let prose_rule = if let (Some(hint_input), Some(hint_output)) =
            (&instr.hints.node.prose_in, &instr.hints.node.prose_out)
        {
            let prose_output = alternate(
                hint_output,
                &unindent_lines,
                &|&exp| Prose::of_exp(collisions, exp),
                &exps_output,
                false,
            );
            let prose_input = alternate(
                hint_input,
                &unindent_lines,
                &|&exp| Prose::of_exp(collisions, exp),
                &exps_input,
                false,
            );
            Prose::seq([
                Prose::text("Let "),
                prose_output,
                Prose::text(" be the result of "),
                prose_input,
                Prose::hint_name(link, rule_instr.qid.to_string()),
            ])
        } else {
            let code_not =
                Code::of_mixfix(rule_instr.not_exp.as_ref(), &|exp| Code::of_exp(collisions, exp));
            Prose::seq([Prose::text("Let "), Prose::link(link, Prose::code(code_not))])
        };
        // Wrap bindings that produce iterated outputs in open blocks
        if !has_output {
            let prose_suffix = Prose::of_iterinstr_suffix(collisions, &rule_instr.iter_instrs);
            let prose_head =
                Prose::seq([prose_rule, prose_suffix, Prose::text("."), prose_fallthrough]);
            return Block::item_ordered(level, prose_head);
        }

        Self::render_iterinstrs(
            collisions,
            level,
            prose_fallthrough,
            &rule_instr.iter_instrs,
            &|level| {
                let prose_head = Prose::seq([prose_rule.clone(), Prose::text(".")]);
                Block::item_unordered(level, prose_head)
            },
        )
    }
}

impl Prose {
    // - Results
    //
    //   n* ~> true   -> the result is ``true``.
    //   |- eps       -> then, the relation holds.

    /// Describes a relation result according to its output shape and hints.
    fn of_result(
        collisions: &Collisions,
        hints: &Hints,
        signature: &pl::RelSignature,
        exps: &[pl::Exp],
    ) -> Prose {
        let typs = signature.not_typ.node.args();
        let is_conditional = input::is_conditional(&signature.input_hint, typs)
            .expect("validated relation input hint");
        if is_conditional {
            Prose::text("then, the relation holds.")
        } else if let Some(hint) = &hints.node.prose_out {
            let prose_output = alternate(
                hint,
                &|text_body| reindent_lines(0, text_body),
                &|exp| Prose::of_exp(collisions, exp),
                exps,
                false,
            );
            Prose::seq([Prose::text("the result is "), prose_output, Prose::text(".")])
        } else if exps.is_empty() {
            Prose::text("the relation holds.")
        } else {
            let prose_exps = Prose::of_exps(collisions, exps);
            Prose::seq([Prose::text("the result is "), prose_exps, Prose::text(".")])
        }
    }
}

impl<'ctx, 'a> Renderer<'ctx, 'a> {
    // - Result instructions
    //
    //   rule Even/nil: |- eps
    //   -> ``·`` has even length<sup>A#Even</sup>:
    //       then, the relation holds.
    //
    //   rule Double/cons: n_h :: n_t* ~> n_h :: n_h :: m*
    //   -> . The result is ``n~h~`` ``{two-colons}`` ``n~h~`` ``{two-colons}`` ``m^{asterisk}^``.

    fn render_result_instr(
        collisions: &Collisions,
        level: usize,
        singleton: bool,
        instr: &pl::Instr<pl::GroupInstr>,
        prose_fallthrough: Prose,
        result_instr: &pl::ResultInstr,
    ) -> Rendered {
        let prose_result = Prose::of_result(
            collisions,
            &instr.hints,
            &result_instr.rel_signature,
            &result_instr.exps_output,
        );
        // A short lone result folds onto its heading
        if singleton && prose_result.width() <= ADOC_WIDTH_SHORT {
            let prose_tail = Prose::seq([Prose::text(" "), prose_result, prose_fallthrough]);
            return Rendered::Inline(prose_tail);
        }

        let prose_head = Prose::seq([prose_result.capitalize_first(), prose_fallthrough]);
        Rendered::Nested(Block::item_ordered(level, prose_head))
    }

    // - Return instructions
    //
    //   def $e_bool(n) = true                 -> xref:#A.e_bool[$e_bool(n)]
    //
    //                                             return ``true``.
    //   def $i_if(n, m) = n  -- if $(n < m)   -> . Return ``n``.

    fn render_return_instr(
        collisions: &Collisions,
        level: usize,
        singleton: bool,
        prose_fallthrough: Prose,
        return_instr: &pl::ReturnInstr,
    ) -> Rendered {
        let prose_exp = Prose::of_value_exp(collisions, &return_instr.exp);
        // A short lone return folds onto its heading
        if singleton && prose_exp.width() <= ADOC_WIDTH_SHORT {
            let prose_tail = Prose::seq([
                Prose::text(" return "),
                prose_exp,
                Prose::text("."),
                prose_fallthrough,
            ]);
            return Rendered::Inline(prose_tail);
        }

        let prose_head =
            Prose::seq([Prose::text("Return "), prose_exp, Prose::text("."), prose_fallthrough]);
        Rendered::Nested(Block::item_ordered(level, prose_head))
    }

    // - Debug instructions
    //
    //   -- debug n   -> . (debug: ``n``)

    fn render_debug_instr(
        collisions: &Collisions,
        level: usize,
        prose_fallthrough: Prose,
        debug_instr: &pl::DebugInstr,
    ) -> Block {
        let prose_exp = Prose::of_exp(collisions, &debug_instr.exp);
        let prose_head =
            Prose::seq([Prose::text("(debug: "), prose_exp, Prose::text(")"), prose_fallthrough]);
        Block::item_ordered(level, prose_head)
    }

    // - Destruct instructions
    //
    //   one named projection   -> . Let ``expressionIR`` be the expression of ``typedExpressionIR``.
    //   iterated projection    -> . Let ``typeIR^{asterisk}^`` be the type of ``parameterIR``,
    //                               for each ``parameterIR`` in ``parameterIR^{asterisk}^``.

    /// Renders named destructuring projections.
    fn render_destruct_instr(
        collisions: &Collisions,
        level: usize,
        prose_fallthrough: Prose,
        destruct_instr: &pl::DestructInstr,
    ) -> Block {
        // Discard unnamed projections from the prose binding
        let projections = destruct_instr
            .bindings
            .iter()
            .filter_map(|(name, exp)| {
                name.as_ref()
                    .map(|name| (name, Prose::of_exp(collisions, exp)))
            })
            .collect();
        let prose_source = Prose::of_exp(collisions, &destruct_instr.exp);
        Self::render_destructure(level, prose_fallthrough, projections, prose_source, Prose::Empty)
    }

    /// Renders named projections collected over an each-iteration.
    fn render_destruct_each_instr(
        collisions: &Collisions,
        level: usize,
        prose_fallthrough: Prose,
        destruct_each_instr: &pl::DestructEachInstr,
    ) -> Block {
        let pl::DestructEachInstr { fields, exp, iter } = destruct_each_instr;
        // Show each named field as its collected variable
        let projections = fields
            .iter()
            .filter_map(|(name, var)| {
                name.as_ref()
                    .map(|name| (name, Prose::of_out_itervars(collisions, iter.iter, &[var])))
            })
            .collect();
        let prose_suffix = Prose::of_eachiter_suffix(collisions, iter);
        Self::render_destructure(
            level,
            prose_fallthrough,
            projections,
            Prose::of_exp(collisions, exp),
            prose_suffix,
        )
    }

    /// Renders "Let t be the name of e" for one projection, or a list for several.
    fn render_destructure(
        level: usize,
        prose_fallthrough: Prose,
        projections: Vec<(&String, Prose)>,
        prose_source: Prose,
        prose_suffix: Prose,
    ) -> Block {
        // Use dedicated singular prose for one named projection
        if let [(name, _)] = projections.as_slice() {
            let text_name = format!(" be the {name} of ");
            let (_, prose_target) = projections.into_iter().next().expect("one projection");
            let prose_head = Prose::seq([
                Prose::text("Let "),
                prose_target,
                Prose::text(text_name),
                prose_source,
                prose_suffix,
                Prose::text("."),
                prose_fallthrough,
            ]);
            return Block::item_ordered(level, prose_head);
        }

        // Pair multiple targets with their projection names
        let proses_name = projections
            .iter()
            .map(|(name, _)| Prose::text(format!("the {name}")))
            .collect();
        let prose_names = Prose::of_list(proses_name);
        let proses_target = projections
            .into_iter()
            .map(|(_, prose_target)| prose_target)
            .collect();
        let prose_targets = Prose::of_list(proses_target);
        let prose_head = Prose::seq([
            Prose::text("Let "),
            prose_targets,
            Prose::text(" be "),
            prose_names,
            Prose::text(" of "),
            prose_source,
            prose_suffix,
            Prose::text("."),
            prose_fallthrough,
        ]);
        Block::item_ordered(level, prose_head)
    }

    // - Tier instructions
    //
    //   return n   -> . Return ``n``.

    fn render_tier_instr<Tier>(
        &mut self,
        ctx: &Context,
        level: usize,
        render_tier: RenderTier<'ctx, 'a, Tier>,
        instr: &pl::Instr<Tier>,
        tier_instr: &pl::TierInstr<Tier>,
    ) -> Block {
        let rendered = render_tier(self, ctx, level, false, instr, &tier_instr.tier);
        Self::compose(None, false, rendered)
    }
}

// == Relations

impl<'ctx, 'a> Renderer<'ctx, 'a> {
    // - Synthesized outputs
    //
    //   SL Iter(Id(m), *)   -> PL Iter(Id(m), *) with the same note and span

    /// Lifts a synthesized SL output expression into an unhinted PL expression.
    fn lift_synthesized_exp(exp_sl: &sl::ast::Exp) -> pl::Exp {
        let exp_kind = match &exp_sl.node {
            sl::ast::ExpKind::Name(name) => ExpKind::Name(name.clone()),
            sl::ast::ExpKind::Iter(exp_inner_sl, iter_exp) => {
                let exp_inner = Self::lift_synthesized_exp(exp_inner_sl);
                ExpKind::Iter(Box::new(exp_inner), iter_exp.clone())
            }
            _ => panic!("relation title outputs are synthesized variables"),
        };
        crate::annotated_note_phrase! {
            node: exp_kind,
            note: exp_sl.note.clone(),
            span: exp_sl.span,
        }
    }
}

impl Prose {
    // - Relation notation titles
    //
    //   Double: nat* ~> nat*, input %0   -> ``nat^{asterisk}^`` ``+~>+`` ``%``

    /// Fills relation inputs and leaves output positions as percent holes.
    fn of_rel_title_math(
        collisions: &Collisions,
        signature: &pl::RelSignature,
        exps: &[pl::Exp],
    ) -> Prose {
        let num_outputs = signature.not_typ.node.arity() - exps.len();
        let codes_input: Vec<Code> = exps
            .iter()
            .map(|exp| Code::of_exp(collisions, exp))
            .collect();
        let codes_output: Vec<Code> = (0..num_outputs).map(|_| Code::token("%")).collect();
        let codes_args = input::combine(&signature.input_hint, codes_input, codes_output)
            .expect("validated relation input hint");
        let not_exp = notation::Mixfix::new(Rc::clone(signature.not_typ.node.mixop()), codes_args)
            .expect("relation title fills its notation");
        let code_not = Code::of_mixfix(not_exp.as_ref(), &Clone::clone);
        Prose::code(code_not)
    }
}

impl<'ctx, 'a> Renderer<'ctx, 'a> {
    // - Relation titles
    //
    //   relation Even: |- nat*, hinted prose_true
    //   -> xref:#A.Even[Even]:
    //
    //      * ``nat'^{asterisk}^`` has even length
    //
    //   relation Double: nat* ~> nat*, unhinted
    //   -> xref:#A.Double[Double: ``nat^{asterisk}^`` ``+~>+`` ``%``]

    /// Builds a relation title from input, output, truth, or notation prose.
    fn render_rel_title(
        collisions: &Collisions,
        hints: &Hints,
        qid_rel: &pl::QId,
        signature: &pl::RelSignature,
        exps: &[pl::Exp],
    ) -> Block {
        // Prefer synthesized inputs when prosification changed title bindings
        let exps_synthesized = hints.node.prose_input_exps.as_ref().map(|exps| {
            exps.iter()
                .map(Self::lift_synthesized_exp)
                .collect::<Vec<_>>()
        });
        let exps_input = exps_synthesized.as_deref().unwrap_or(exps);
        // Build the shared linked heading before selecting the title form
        let mut qid_link = qid_rel.clone();
        qid_link.id.span = hints.span;
        let link = Link::Subject(Subject::Relation(qid_link));
        let prose_name = Prose::link(link.clone(), Prose::text(qid_rel.to_string()));
        let prose_header = Prose::seq([prose_name, Prose::text(":")]);
        let block_header = Block::concat([Block::inline(prose_header), Block::raw("\n\n")]);
        // Select paired, input-only, truth, or notation prose
        match (
            &hints.node.prose_in,
            &hints.node.prose_out,
            &hints.node.prose_output_exps,
            &hints.node.prose_true,
        ) {
            // Reject incomplete paired output hints
            (Some(_), Some(_), None, _) => panic!("prose_out title requires synthesized outputs"),
            (Some(hint_input), Some(hint_output), Some(exps_output_sl), _) => {
                // Render paired input and synthesized output prose
                let exps_output: Vec<pl::Exp> = exps_output_sl
                    .iter()
                    .map(Self::lift_synthesized_exp)
                    .collect();
                let prose_input = alternate(
                    hint_input,
                    &|text_body| reindent_lines(1, text_body),
                    &|exp| Prose::of_exp(collisions, exp),
                    exps_input,
                    true,
                );
                let prose_output = alternate(
                    hint_output,
                    &|text_body| reindent_lines(1, text_body),
                    &|exp| Prose::of_exp(collisions, exp),
                    &exps_output,
                    false,
                );
                let prose_result = Prose::seq([Prose::text("The result is "), prose_output]);
                Block::concat([
                    block_header,
                    Block::item_unordered(0, prose_input),
                    Block::raw(":\n"),
                    Block::item_unordered(0, prose_result),
                    Block::raw("."),
                ])
            }
            // Render input prose without a synthesized result
            (Some(hint_input), _, _, _) => {
                let prose_input = alternate(
                    hint_input,
                    &|text_body| reindent_lines(1, text_body),
                    &|exp| Prose::of_exp(collisions, exp),
                    exps_input,
                    true,
                );
                Block::concat([
                    block_header,
                    Block::item_unordered(0, prose_input),
                    Block::raw("."),
                ])
            }
            // Render a direct truth description
            (_, _, _, Some(hint_true)) => {
                let prose_true = alternate(
                    hint_true,
                    &|text_body| reindent_lines(0, text_body),
                    &|exp| Prose::of_exp(collisions, exp),
                    exps,
                    true,
                );
                Block::concat([block_header, Block::item_unordered(0, prose_true)])
            }
            // Fall back to the filled relation notation
            _ => {
                let prose_math = Prose::of_rel_title_math(collisions, signature, exps);
                let prose_title =
                    Prose::seq([Prose::text(format!("{}: ", qid_rel.to_string())), prose_math]);
                Block::inline(Prose::link(link, prose_title))
            }
        }
    }
}

// == External relations

impl<'ctx, 'a> Renderer<'ctx, 'a> {
    // - External relation definition
    //
    //   extern relation Oracle: nat ~> nat   -> xref:#A.Oracle[Oracle: ``nat`` ``+~>+`` ``%``]

    fn render_extern_rel_def(collisions: &Collisions, hints: &Hints, rel: &pl::ExternRel) -> Block {
        Self::render_rel_title(collisions, hints, &rel.qid, &rel.rel_signature, &rel.exps_input)
    }
}

// == Tier renderers

impl<'ctx, 'a> Renderer<'ctx, 'a> {
    // - Backtracking arms
    //
    //   def $modulo(n_a, n_b) = $(n_a \ n_b)
    //     -- if n_b =/= 0
    //   def $modulo(n_a, n_b) = eps
    //     -- if n_b = 0
    //   -> . Try:
    //       .. Check that ``n~b~`` is not equal to ``0``.
    //       .. Return ``n~a~`` ``\`` ``n~b~``.
    //      . Then, try:
    //       .. Check that ``n~b~`` is equal to ``0``.
    //       .. Return ``·``.

    /// Renders ordered alternatives as anchored Try and Then, try blocks.
    ///
    /// Each arm falls through to its successor; the last arm to the enclosing one.
    fn render_block_arms<Arm>(
        &mut self,
        ctx: &Context,
        level: usize,
        arms: &[Arm],
        render_arm: &dyn Fn(&mut Renderer<'ctx, 'a>, &Context, &Arm) -> Block,
    ) -> Block {
        // Allocate one shared anchor prefix for every arm target
        let anchor_block = self.anchor_ctx.block_fresh();
        let num_arms = arms.len();
        let mut blocks_arm = Vec::with_capacity(num_arms);
        // Keep the alternative order and nest each body under its heading
        for (idx, arm) in arms.iter().enumerate() {
            let text_head = if idx == 0 { "Try:" } else { "Then, try:" };
            // Point each arm at its successor or the enclosing destination
            let anchor_next_opt = if idx + 1 < num_arms {
                Some(self.anchor_ctx.arm(&anchor_block, idx + 1))
            } else {
                ctx.next.clone()
            };
            let ctx_arm = ctx.with_next(anchor_next_opt);
            let block_body = render_arm(self, &ctx_arm, arm);
            let anchor_arm = self.anchor_ctx.arm(&anchor_block, idx);
            blocks_arm.push(Block::item(
                level,
                ItemKind::Ordered(Some(anchor_arm)),
                Prose::text(text_head),
                block_body,
            ));
        }
        Block::seq(blocks_arm)
    }

    // - Group-body tier
    //
    //   return n           -> . Return ``n``.
    //   then n* ~> false   -> the result is ``false``.

    /// Renders a group-tier instruction.
    fn render_instr_group(
        &mut self,
        ctx: &Context,
        level: usize,
        singleton: bool,
        instr: &pl::Instr<pl::GroupInstr>,
        tier: &pl::GroupInstr,
    ) -> Rendered {
        let prose_fallthrough = self.of_fallthrough(ctx, instr.node.note.as_ref());
        match tier {
            pl::GroupInstr::Return(return_instr) => Self::render_return_instr(
                self.collisions,
                level,
                singleton,
                prose_fallthrough,
                return_instr,
            ),
            pl::GroupInstr::Result(result_instr) => Self::render_result_instr(
                self.collisions,
                level,
                singleton,
                instr,
                prose_fallthrough,
                result_instr,
            ),
            pl::GroupInstr::Rule(rule_instr) => Rendered::Nested(Self::render_rule_instr(
                self.collisions,
                level,
                instr,
                prose_fallthrough,
                rule_instr,
            )),
            pl::GroupInstr::Backtrack(backtrack_instr) => {
                self.render_backtrack_instr(ctx, level, backtrack_instr)
            }
        }
    }

    // - Backtrack instructions
    //
    //   two $modulo clauses
    //   -> . Try:
    //       .. ...
    //      . Then, try:
    //       .. ...

    fn render_backtrack_instr(
        &mut self,
        ctx: &Context,
        level: usize,
        backtrack_instr: &pl::BacktrackInstr,
    ) -> Rendered {
        let level_body = level + 1;
        let block_arms = self.render_block_arms(
            ctx,
            level,
            &backtrack_instr.blocks,
            &|renderer, ctx_arm, arm| {
                let blocks_rendered = arm.instrs.iter().map(|instr| {
                    renderer.render_instr(ctx_arm, level_body, Self::render_instr_group, instr)
                });
                Block::seq(blocks_rendered)
            },
        );
        Rendered::Nested(block_arms)
    }

    // - Dispatch tier
    //
    //   Even dispatch, first group
    //   -> . If ``nat'^{asterisk}^`` matches pattern ``[]``: goto xref:#A.Even-nil[nil]
    //
    //   Sign dispatch, last group
    //   -> . Goto xref:#A.Sign-zero[zero]

    /// Renders a dispatch-tier instruction.
    fn render_instr_dispatch(
        &mut self,
        ctx: &Context,
        level: usize,
        singleton: bool,
        instr: &pl::Instr<pl::DispatchInstr>,
        tier: &pl::DispatchInstr,
    ) -> Rendered {
        match tier {
            pl::DispatchInstr::Group(group_instr) => {
                self.render_group_instr_dispatch(&instr.node.span, level, singleton, group_instr)
            }
            pl::DispatchInstr::Route(route_instr) => {
                self.render_route_instr(ctx, level, route_instr)
            }
        }
    }

    // - Route instructions
    //
    //   Parity/even and Parity/odd
    //   -> . Try:
    //       .. Goto xref:#A.Parity-even[even]
    //      . Then, try:
    //       .. Goto xref:#A.Parity-odd[odd]

    fn render_route_instr(
        &mut self,
        ctx: &Context,
        level: usize,
        route_instr: &pl::RouteInstr,
    ) -> Rendered {
        let level_body = level + 1;
        let block_arms =
            self.render_block_arms(ctx, level, &route_instr.blocks, &|renderer, ctx_arm, arm| {
                let blocks_rendered = arm.instrs.iter().map(|instr| {
                    renderer.render_instr(ctx_arm, level_body, Self::render_instr_dispatch, instr)
                });
                Block::seq(blocks_rendered)
            });
        Rendered::Nested(block_arms)
    }

    // - Inline dispatch tier
    //
    //   rule Sign/other: i ~> "nonzero"  -- otherwise
    //   -> .. xref:#A.Sign[``i`` ``+~>+`` ``%``]: the result is ``"nonzero"``.

    /// Renders an otherwise dispatch group with its body inline.
    fn render_instr_dispatch_inline(
        &mut self,
        ctx: &Context,
        level: usize,
        singleton: bool,
        instr: &pl::Instr<pl::DispatchInstr>,
        tier: &pl::DispatchInstr,
    ) -> Rendered {
        match tier {
            pl::DispatchInstr::Group(group_instr) => {
                self.render_group_instr_inline(ctx, level, instr, group_instr)
            }
            pl::DispatchInstr::Route(_) => {
                self.render_instr_dispatch(ctx, level, singleton, instr, tier)
            }
        }
    }

    // - Inline group instructions
    //
    //   rule Sign/other: i ~> "nonzero"  -- otherwise
    //   -> .. xref:#A.Sign[``i`` ``+~>+`` ``%``]: the result is ``"nonzero"``.

    fn render_group_instr_inline(
        &mut self,
        ctx: &Context,
        level: usize,
        instr: &pl::Instr<pl::DispatchInstr>,
        group_instr: &pl::RuleGroupInstr,
    ) -> Rendered {
        // Select hinted prose or filled relation notation for the title
        let hint_opt = instr
            .hints
            .node
            .prose_in
            .as_ref()
            .or(instr.hints.node.prose_true.as_ref());
        let prose_body = match hint_opt {
            Some(hint) => alternate(
                hint,
                &|text_body| reindent_lines(0, text_body),
                &|exp| Prose::of_exp(self.collisions, exp),
                &group_instr.exps_input,
                true,
            ),
            None => Prose::of_rel_title_math(
                self.collisions,
                &group_instr.rel_signature,
                &group_instr.exps_input,
            ),
        };
        let span = hint_opt.map_or(&instr.hints.span, |hint| &hint.span);
        let mut qid_link = group_instr.qid_rel.clone();
        qid_link.id.span = *span;
        let link = Link::Subject(Subject::Relation(qid_link));
        // Hinted titles read as prose, named after it
        let prose_title = match hint_opt {
            Some(_) => {
                let prose_name = Prose::hint_name(link, group_instr.qid_rel.to_string());
                Prose::seq([prose_body, prose_name])
            }
            None => Prose::link(link, prose_body),
        };
        // Render the group body below its title
        let block_head = Block::item_ordered(level, Prose::seq([prose_title, Prose::text(":")]));
        let block_group = self.render_instrs(
            ctx,
            level + 1,
            Some(block_head),
            Self::render_instr_group,
            &group_instr.block,
        );
        Rendered::Nested(block_group)
    }
}

// == Defined relations

impl<'ctx, 'a> Renderer<'ctx, 'a> {
    // - Rule group fragments
    //
    //   rule Even/nil: |- eps   -> ``·`` has even length<sup>A#Even</sup>:
    //                               then, the relation holds.

    /// Renders a rule group, reserving arm anchors within this document.
    pub fn render_rulegroup(
        &mut self,
        hints: &Hints,
        qid_rel: &pl::QId,
        signature: &pl::RelSignature,
        exps: &[pl::Exp],
        vars_local: &[pl::VarDecl],
        block: &pl::GroupBlock,
    ) -> String {
        // Local declarations scope over the title and the body
        let collisions = self.collisions.scoped_pl(vars_local);
        let mut renderer = self.scoped(&collisions);
        // Select hinted prose or filled relation notation for the title
        let hint_opt = hints
            .node
            .prose_in
            .as_ref()
            .or(hints.node.prose_true.as_ref());
        let prose_body = match hint_opt {
            Some(hint) => alternate(
                hint,
                &|text_body| reindent_lines(0, text_body),
                &|exp| Prose::of_exp(renderer.collisions, exp),
                exps,
                true,
            ),
            None => Prose::of_rel_title_math(renderer.collisions, signature, exps),
        };
        let span = hint_opt.map_or(&hints.span, |hint| &hint.span);
        let mut qid_link = qid_rel.clone();
        qid_link.id.span = *span;
        let link = Link::Subject(Subject::Relation(qid_link));
        // Hinted titles read as prose, named after it
        let prose_title = match hint_opt {
            Some(_) => Prose::seq([prose_body, Prose::hint_name(link, qid_rel.to_string())]),
            None => Prose::link(link, prose_body),
        };
        // Render local arms while keeping relation fragment targets fixed
        let ctx = Context::new(DefKind::Rel, qid_rel);
        let block_body = renderer.render_instrs(&ctx, 0, None, Renderer::render_instr_group, block);
        let text_title = serialize::ser_prose(renderer.anchor_ctx, renderer.warnings, &prose_title);
        match Prose::of_var_decls(renderer.collisions, vars_local) {
            // Declarations stand between the title and a body of their own
            Some(prose_vars) => {
                let text_vars =
                    serialize::ser_prose(renderer.anchor_ctx, renderer.warnings, &prose_vars);
                let block_body = block_body.capitalize_first();
                let text_body =
                    serialize::ser_block(renderer.anchor_ctx, renderer.warnings, &block_body);
                format!("{text_title}\n\n{text_vars}\n\n{}", text_body.trim_start())
            }
            // The body continues the title
            None => {
                let text_body =
                    serialize::ser_block(renderer.anchor_ctx, renderer.warnings, &block_body);
                format!("{text_title}:\n{text_body}")
            }
        }
    }

    // - Otherwise fragments
    //
    //   rule Sign/other: i ~> "nonzero"  -- otherwise
    //   -> . +++<span id="rel:A.Sign-else"></span>+++Otherwise:
    //       .. xref:#A.Sign[``i`` ``+~>+`` ``%``]: the result is ``"nonzero"``.

    /// Renders a relation otherwise fragment with its shared destination.
    pub fn render_rulegroup_else(
        &mut self,
        qid_rel: &pl::QId,
        vars_local: &[pl::VarDecl],
        block: &pl::DispatchBlock,
    ) -> String {
        // Relation declarations scope over the otherwise group
        let collisions = self.collisions.scoped_pl(vars_local);
        let mut renderer = self.scoped(&collisions);
        let text_else = renderer.render_elseblock(
            DefKind::Rel,
            qid_rel,
            Renderer::render_instr_dispatch_inline,
            Some(block),
        );
        let text_else = text_else.trim();
        // Declarations precede a nonempty otherwise list
        match Prose::of_var_decls(renderer.collisions, vars_local) {
            Some(prose_vars) if !text_else.is_empty() => {
                let text_vars =
                    serialize::ser_prose(renderer.anchor_ctx, renderer.warnings, &prose_vars);
                format!("{text_vars}\n\n{text_else}")
            }
            _ => text_else.to_owned(),
        }
    }

    // - Dispatch fragments
    //
    //   relation Sign   -> xref:#A.Sign[A#Sign] dispatch:
    //
    //                      . Check that ``i`` is equal to ``0``.
    //                      . Goto xref:#A.Sign-zero[zero]

    /// Renders relation dispatch with local arms and shared group destinations.
    pub fn render_defined_rel_def_dispatch(&mut self, rel: &pl::DefinedRel) -> String {
        let ctx = Context::new(DefKind::Rel, &rel.qid);
        let block_dispatch =
            self.render_instrs(&ctx, 0, None, Self::render_instr_dispatch, &rel.block);
        // Link the relation name as the title does
        let link = Link::Subject(Subject::Relation(rel.qid.clone()));
        let prose_name = Prose::link(link, Prose::text(rel.qid.to_string()));
        let prose_header = Prose::seq([prose_name, Prose::text(" dispatch:")]);
        let block = Block::concat([Block::inline(prose_header), Block::raw("\n"), block_dispatch]);
        serialize::ser_block(self.anchor_ctx, self.warnings, &block)
    }

    // - Defined relation definition
    //
    //   relation Sign: int ~> text
    //   rule Sign/zero: 0 ~> "zero"
    //   rule Sign/other: i ~> "nonzero"
    //     -- otherwise
    //   -> xref:#A.Sign[Sign: ``i`` ``+~>+`` ``%``]
    //
    //      xref:#A.Sign[``0`` ``+~>+`` ``%``]:
    //       the result is ``"zero"``.
    //
    //      . +++<span id="rel:A.Sign-else"></span>+++Otherwise:
    //       .. xref:#A.Sign[``i`` ``+~>+`` ``%``]: the result is ``"nonzero"``.
    //
    //      xref:#A.Sign[A#Sign] dispatch:
    //
    //      . Check that ``i`` is equal to ``0``.
    //      . Goto xref:#A.Sign-zero[zero]

    /// Builds a relation body with dispatch arms numbered before group arms.
    fn render_defined_rel_def(&mut self, hints: &Hints, rel: &pl::DefinedRel) -> Block {
        // Allocate dispatch arms, then otherwise arms, before rendering rule groups
        let text_dispatch = self.render_defined_rel_def_dispatch(rel);
        let text_else = match rel.block_else_opt.as_ref() {
            Some(block_else) => {
                let text_else = self.render_rulegroup_else(&rel.qid, &rel.vars_local, block_else);
                if text_else.is_empty() { text_else } else { format!("\n\n{text_else}") }
            }
            None => String::new(),
        };
        // Extract each rule group from the dispatch tree in document order
        let rule_groups = rule_group::collect_rule_groups(&rel.block);
        let mut texts_group = Vec::with_capacity(rule_groups.len());
        for rule_group in rule_groups {
            let text_group = self.render_rulegroup(
                rule_group.hints,
                rule_group.qid_rel,
                rule_group.rel_signature,
                rule_group.exps_input,
                &rel.vars_local,
                rule_group.block,
            );
            texts_group.push(text_group);
        }
        let text_groups = texts_group.join("\n\n");
        // Assemble fragments in their displayed order
        let block_title = Self::render_rel_title(
            self.collisions,
            hints,
            &rel.qid,
            &rel.rel_signature,
            &rel.exps_input,
        );
        Block::concat([
            block_title,
            Block::raw("\n\n"),
            Block::raw(text_groups),
            Block::raw(text_else),
            Block::raw(format!("\n\n{text_dispatch}")),
        ])
    }
}

// == Function definitions

impl<'ctx, 'a> Renderer<'ctx, 'a> {
    // - Function headers
    //
    //   dec $modulo(nat, nat) : nat?, hinted %0 "mod" %1   -> ``n~a~`` mod ``n~b~``<sup>$A#modulo</sup>
    //   dec $i_if(nat, nat) : nat, unhinted                -> xref:#A.i_if[$i_if(n, m)]

    /// Builds the inline header used before a body or table.
    fn render_func_title(
        collisions: &Collisions,
        hints: &Hints,
        qid_func: &pl::QId,
        tparams: &[pl::TParam],
        params: &[pl::Param],
    ) -> Block {
        let hint_opt = hints
            .node
            .prose_in
            .as_ref()
            .or(hints.node.prose_true.as_ref());
        // Keep nested links visible to the final serializer
        let prose_body = match hint_opt {
            Some(hint) => alternate(
                hint,
                &|text_body| reindent_lines(0, text_body),
                &|param| Prose::of_param(collisions, param),
                params,
                true,
            ),
            // Preserve plain signature text without pre-serializing its code
            None => {
                let text_name = string_of_defname(qid_func);
                let text_tparams = if tparams.is_empty() {
                    String::new()
                } else {
                    let texts_tparam: Vec<String> = tparams.iter().map(Print::to_string).collect();
                    let text_tparams = texts_tparam.join(", ");
                    format!("<{text_tparams}>")
                };
                let code_params = Code::of_params(collisions, params);
                let code_signature =
                    Code::seq([Code::token(text_name), Code::token(text_tparams), code_params]);
                Prose::PlainCode(code_signature)
            }
        };
        let span = hint_opt.map_or(&hints.span, |hint| &hint.span);
        let mut qid_link = qid_func.clone();
        qid_link.id.span = *span;
        let link = Link::Subject(Subject::Function(qid_link));
        // Hinted titles read as prose, named after it
        let prose_title = match hint_opt {
            Some(_) => {
                let prose_name = Prose::hint_name(link, string_of_defname(qid_func));
                Prose::seq([prose_body, prose_name])
            }
            None => Prose::link(link, prose_body),
        };
        Block::inline(prose_title)
    }

    // - External function definition
    //
    //   extern $check(x), hinted "checking" %0   -> Checking value ``x``<sup>$A#check</sup>

    fn render_extern_func_def(
        collisions: &Collisions,
        hints: &Hints,
        func: &pl::ExternFunc,
    ) -> Block {
        Self::render_func_title(collisions, hints, &func.qid, &func.tparams, &func.params)
    }

    // - Builtin function definition
    //
    //   builtin dec $sum_nat(nat*) : nat   -> xref:#A.sum_nat[Sum``+`(+`` ``nat^{asterisk}^`` ``+`)+``]

    fn render_builtin_func_def(
        collisions: &Collisions,
        hints: &Hints,
        func: &pl::BuiltinFunc,
    ) -> Block {
        Self::render_func_title(collisions, hints, &func.qid, &func.tparams, &func.params)
    }

    // - Table function definition
    //
    //   tbl def $is_defaultable_typeIR =
    //     | BOOL => true
    //     | ERROR => true
    //   -> ``typeIR''`` can be default-initialized<sup>$A#is_defaultable_typeIR</sup>:
    //      [cols="2", options="header"]
    //      |===
    //      | (``typeIR''``) | Result
    //
    //      | +BOOL+ | true
    //      | +ERROR+ | true
    //      ...

    /// Builds a table function with argument and result columns.
    fn render_table_func_def(
        collisions: &Collisions,
        hints: &Hints,
        func: &pl::TableFunc,
    ) -> Block {
        // Retain code links until the enclosing document resolves its anchors
        let rows_table = func
            .rows
            .iter()
            .map(|row| {
                vec![
                    Code::of_exps(collisions, &row.exps_input, ", "),
                    Code::of_exp(collisions, &row.exp),
                ]
            })
            .collect();
        // Assemble the linked header and table with one result column
        let block_header = Self::render_func_title(collisions, hints, &func.qid, &[], &func.params);
        let prose_params = Prose::of_params(collisions, &func.params);
        let block_table = Block::Table(Table {
            header: vec![prose_params, Prose::text("Result")],
            rows: rows_table,
        });
        Block::concat([block_header, Block::raw(":\n"), block_table])
    }

    // - Defined function definition
    //
    //   def $c_sign(0) = "zero"
    //   def $c_sign(i) = "pos"
    //     -- if $(i > 0)
    //   def $c_sign(i) = "neg"
    //     -- otherwise
    //   -> xref:#A.c_sign[$c_sign(i)]
    //
    //      . Try:
    //       .. Check that ``i`` is equal to ``0``.
    //       .. Return ``"zero"``.
    //      . Then, try:
    //       .. Check that ``i`` is greater than ``0``.
    //       .. Return ``"pos"``.
    //
    //      . +++<span id="func:A.c_sign-else"></span>+++Otherwise: return ``"neg"``.

    /// Builds a function body and its optional otherwise clause.
    fn render_defined_func_def(&mut self, hints: &Hints, func: &pl::DefinedFunc) -> Block {
        // Local declarations scope over the title and the body
        let collisions = self.collisions.scoped_pl(&func.vars_local);
        let mut renderer = self.scoped(&collisions);
        // Choose the compact boolean or general body form
        let block_body = match func.block.instrs.as_slice() {
            [instr]
                if let pl::InstrKind::Tier(tier_instr) = &instr.node.node
                    && let pl::GroupInstr::Return(return_instr) = &tier_instr.tier
                    && matches!(return_instr.exp.node.node, ExpKind::Bool(_)) =>
            {
                // Render a lone boolean return as inline prose
                let code_exp = Code::of_exp(renderer.collisions, &return_instr.exp);
                let prose_tail =
                    Prose::seq([Prose::text(" return "), Prose::code(code_exp), Prose::text(".")]);
                Block::inline(prose_tail)
            }
            _ => {
                // Render the general instruction sequence
                let ctx = Context::new(DefKind::Func, &func.qid);
                let blocks_rendered: Vec<Block> = func
                    .block
                    .instrs
                    .iter()
                    .map(|instr| {
                        renderer.render_instr(&ctx, 0, Renderer::render_instr_group, instr)
                    })
                    .collect();
                Block::seq(blocks_rendered)
            }
        };
        // Append the otherwise clause after the selected body form
        let block_header = Self::render_func_title(
            renderer.collisions,
            hints,
            &func.qid,
            &func.tparams,
            &func.params,
        );
        let text_else = renderer.render_elseblock(
            DefKind::Func,
            &func.qid,
            Renderer::render_instr_group,
            func.block_else_opt.as_ref(),
        );
        // Declarations follow the title as their own sentence
        let block_header = match Prose::of_var_decls(renderer.collisions, &func.vars_local) {
            Some(prose_vars) => {
                Block::concat([block_header, Block::raw("\n\n"), Block::inline(prose_vars)])
            }
            None => block_header,
        };
        Block::concat([block_header, Block::raw("\n\n"), block_body, Block::raw(text_else)])
    }
}

// == Definitions

impl<'ctx, 'a> Renderer<'ctx, 'a> {
    // - Definition
    //
    //   syntax rec = {LEFT nat, RIGHT nat}   -> None
    //   extern relation Oracle: nat ~> nat   -> Some("xref:#A.Oracle[Oracle: ``nat`` ``+~>+`` ``%``]")

    /// Renders a definition with destinations derived from its identifier.
    pub fn render_def(&mut self, def: &pl::Def) -> Option<String> {
        let block = match &def.node.node {
            pl::DefKind::Typ(_) | pl::DefKind::Var(_) => return None,
            pl::DefKind::Rel(pl::RelDef::Extern(rel)) => {
                Self::render_extern_rel_def(self.collisions, &def.hints, rel)
            }
            pl::DefKind::Rel(pl::RelDef::Defined(rel)) => {
                self.render_defined_rel_def(&def.hints, rel)
            }
            pl::DefKind::MetaFunc(pl::MetaFuncDef::Extern(func)) => {
                Self::render_extern_func_def(self.collisions, &def.hints, func)
            }
            pl::DefKind::MetaFunc(pl::MetaFuncDef::Builtin(func)) => {
                Self::render_builtin_func_def(self.collisions, &def.hints, func)
            }
            pl::DefKind::MetaFunc(pl::MetaFuncDef::Table(func)) => {
                Self::render_table_func_def(self.collisions, &def.hints, func)
            }
            pl::DefKind::MetaFunc(pl::MetaFuncDef::Defined(func)) => {
                self.render_defined_func_def(&def.hints, func)
            }
        };
        Some(serialize::ser_block(self.anchor_ctx, self.warnings, &block))
    }
}

// == Entry point
//
//   render_spec([Oracle, Sign])   -> the two definitions joined by a blank line

/// Renders a function or relation title without its defined body.
pub fn render_def_title(
    anchor_ctx: &mut AnchorContext<'_>,
    collisions: &Collisions,
    warnings: &mut Vec<Report>,
    def: &pl::Def,
) -> Option<String> {
    let block = match &def.node.node {
        pl::DefKind::Rel(pl::RelDef::Extern(rel)) => {
            Renderer::render_extern_rel_def(collisions, &def.hints, rel)
        }
        pl::DefKind::Rel(pl::RelDef::Defined(rel)) => Renderer::render_rel_title(
            collisions,
            &def.hints,
            &rel.qid,
            &rel.rel_signature,
            &rel.exps_input,
        ),
        pl::DefKind::MetaFunc(pl::MetaFuncDef::Extern(func)) => {
            Renderer::render_extern_func_def(collisions, &def.hints, func)
        }
        pl::DefKind::MetaFunc(pl::MetaFuncDef::Builtin(func)) => {
            Renderer::render_builtin_func_def(collisions, &def.hints, func)
        }
        pl::DefKind::MetaFunc(pl::MetaFuncDef::Defined(func)) => Renderer::render_func_title(
            collisions,
            &def.hints,
            &func.qid,
            &func.tparams,
            &func.params,
        ),
        _ => return None,
    };
    Some(serialize::ser_block(anchor_ctx, warnings, &block))
}

/// Renders one definition, omitting type and variable declarations.
///
/// Share the anchor context to suppress repeated destination declarations.
pub fn render_def(
    anchor_ctx: &mut AnchorContext<'_>,
    collisions: &Collisions,
    warnings: &mut Vec<Report>,
    def: &pl::Def,
) -> Option<String> {
    Renderer::new(anchor_ctx, collisions, warnings).render_def(def)
}

/// Renders a complete prose specification and collects markup warnings.
pub fn render_spec(warnings: &mut Vec<Report>, spec: &pl::Spec) -> String {
    let resolve_typ = |id: &str| Some(id.to_owned());
    let resolve = |_, id: &str| Some(id.to_owned());
    let mut anchor_ctx = AnchorContext::new(&resolve_typ, &resolve, &resolve);
    let collisions = Collisions::of_pl(spec);
    spec.iter()
        .flat_map(|module| &module.defs)
        .filter_map(|def| render_def(&mut anchor_ctx, &collisions, warnings, def))
        .collect::<Vec<_>>()
        .join("\n\n")
}
