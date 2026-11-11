//! Minimalist parser which turns a token stream into an object tree.

use std::borrow::Cow;
use std::collections::{BTreeMap, VecDeque};
use std::ops::Range;
use std::str::FromStr;

use crate::annotation::{Annotation, AnnotationTree};
use crate::ast::*;
use crate::docs::{DocCollection, DocComment, DocTarget};
use crate::lexer::{LocatedToken, Punctuation, StringKind, Token};
use crate::objtree::{ObjectTree, ObjectTreeBuilder, TypeIndex};
use crate::{Context, DMError, FileId, HasLocation, Location, Severity};

// ----------------------------------------------------------------------------
// Error handling

type Status<T> = Result<Option<T>, DMError>;
// Ok(Some(x)) = the thing was parsed successfully
// Ok(None) = there isn't one of those here, nothing was read, try another
// Err(e) = an unrecoverable error

#[inline]
fn success<T>(t: T) -> Status<T> {
    Ok(Some(t))
}

#[inline]
fn try_another<T>() -> Status<T> {
    Ok(None)
}

const SUCCESS: Status<()> = Ok(Some(()));

/// One alternative in a "got X, expected one of: ..." error.
/// We only format when the error happens since alternatives are recorded for every token.
#[derive(PartialEq, Eq, Hash)]
enum Expected {
    Text(Cow<'static, str>),
    Keyword(Ident),
}

impl std::fmt::Display for Expected {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Expected::Text(text) => f.write_str(text),
            Expected::Keyword(ident) => write!(f, "`{ident}`"),
        }
    }
}

macro_rules! require {
    ($self:ident.$($rest:tt)*) => {{
        let v = $self.$($rest)*;
        $self.require(v)?
    }}
}

macro_rules! leading {
    ($e:expr) => {
        match $e? {
            Some(x) => x,
            None => return try_another(),
        }
    };
}

macro_rules! take_match {
    (
        $self:ident {
            $(
                $p:pat $( if $condition:expr )? => $branch:expr,
            )*
        }
        // else mandatory because you should never be matching on every option
        else $else:expr
    ) => {
        // Both $p introduce bindings. The first set are by-ref, the second set
        // are by-move. It'd be nice to warn if *both* were unused, but warning
        // when just one is unused is too much, so don't warn.
        {
            #[allow(unused_variables)]
            match $self.peek() {
                $(
                    $p $( if $condition )? => {
                        // inner match that moves instead of refs
                        match $self.take() {
                            // no duplicate `if` because types are different
                            $p => {
                                #[warn(unused_variables)]
                                $branch
                            }
                            // might be unreachable because of missing `if`
                            #[allow(unreachable_patterns)]
                            _ => panic!("take_match inner match failed somehow"),
                        }
                    }
                )*
                _ => $else
            }
        }
    }
}

// ----------------------------------------------------------------------------
// Convenience functions

impl Context {
    /// Parse a token stream into an expression.
    ///
    /// Fatal errors will be directly returned and miscellaneous diagnostics will
    /// be registered with this context.
    pub fn parse_expression<I>(&self, location: Location, iter: I) -> Result<Expression, DMError>
    where
        I: IntoIterator<Item = LocatedToken>,
    {
        let mut parser = Parser::new_direct(self, iter);
        parser.location = location;
        Ok(require!(parser.expression()))
    }
}

// ----------------------------------------------------------------------------
// Operator precedence table

#[derive(Debug, Clone, Copy)]
struct OpInfo {
    strength: Strength,
    token: Punctuation,
    oper: Op,
}

impl OpInfo {
    fn matches(self, token: &Token) -> bool {
        match *token {
            Token::Punct(p) => self.token == p,
            _ => false,
        }
    }
}

#[derive(Debug, Clone, Copy)]
// Too much effort to change now, and it matches the ast naming, so whatever
#[allow(clippy::enum_variant_names)]
enum Op {
    BinaryOp(BinaryOp),
    AssignOp(AssignOp),
    TernaryOp(TernaryOp),
}

impl Op {
    fn build(self, lhs: Box<Expression>, rhs: Box<Expression>) -> Expression {
        match self {
            Op::BinaryOp(op) => Expression::BinaryOp { op, lhs, rhs },
            Op::AssignOp(op) => Expression::AssignOp { op, lhs, rhs },
            Op::TernaryOp(_) => unreachable!(),
        }
    }
}

macro_rules! oper_table {
    (@elem ($strength:ident) ($kind:ident, $op:ident)) => {
        OpInfo {
            strength: Strength::$strength,
            token: Punctuation::$op,
            oper: Op::$kind($kind::$op),
        }
    };
    (@elem ($strength:ident) ($kind:ident, $op:ident = $punct:ident)) => {
        OpInfo {
            strength: Strength::$strength,
            token: Punctuation::$punct,
            oper: Op::$kind($kind::$op),
        }
    };
    ($name:ident; $($strength:ident {$($child:tt,)*})*) => {
        #[derive(Debug, Clone, Copy, Eq, PartialEq, Ord, PartialOrd)]
        enum Strength {
            $($strength),*
        }

        const $name: &'static [OpInfo] = &[
            $($(
                oper_table!(@elem ($strength) $child),
            )*)*
        ];
    }
}

// Highest precedence is first in the list, to match the reference.
oper_table! { BINARY_OPS;
    // () . : /        // here . : / are path operators
    // [] ?[]
    // . : ?. :
    // ~ ! - ++ --     // unary operators
    // **
    Pow {
        (BinaryOp, Pow),
    }
    // * / % %%
    Mul {
        (BinaryOp, Mul), //
        (BinaryOp, Div = Slash), //
        (BinaryOp, Mod),
        (BinaryOp, FloatMod),
    }
    // + -
    Add {
        (BinaryOp, Add),
        (BinaryOp, Sub),
    }
    // < <= > >=
    Compare {
        (BinaryOp, Less),
        (BinaryOp, Greater),
        (BinaryOp, LessEq),
        (BinaryOp, GreaterEq),
        (BinaryOp, LessOrGreater),
    }
    // << >>
    Shift {
        (BinaryOp, LShift),
        (BinaryOp, RShift),
    }
    // == != <> ~= ~!
    Equality {
        (BinaryOp, Eq),
        (BinaryOp, NotEq), //
        (BinaryOp, NotEq = LessGreater),
        (BinaryOp, Equiv),
        (BinaryOp, NotEquiv),
    }
    // &
    BitAnd {
        (BinaryOp, BitAnd),
    }
    // ^
    BitXor {
        (BinaryOp, BitXor),
    }
    // |
    BitOr {
        (BinaryOp, BitOr),
    }
    // &&
    And {
        (BinaryOp, And),
    }
    // ||
    Or {
        (BinaryOp, Or),
    }
    // ?               // ternary a ? b : c
    Conditional {
        (TernaryOp, Conditional = QuestionMark),
    }
    // = += -= -= *= /= %= %%= &= |= ^= <<= >>=
    Assign {
        (AssignOp, Assign),
        (AssignOp, AddAssign),
        (AssignOp, SubAssign),
        (AssignOp, MulAssign),
        (AssignOp, DivAssign),
        (AssignOp, ModAssign),
        (AssignOp, FloatModAssign),
        (AssignOp, BitAndAssign),
        (AssignOp, BitOrAssign),
        (AssignOp, BitXorAssign),
        (AssignOp, LShiftAssign),
        (AssignOp, RShiftAssign),
        (AssignOp, AssignInto),
        (AssignOp, AndAssign),
        (AssignOp, OrAssign),
    }
    // "in" is special and has different precedence in different contexts
    In {
        // N.B. the RHS of "in" is evaluated before the LHS
        (BinaryOp, In),
    }
}

impl Strength {
    fn right_binding(self) -> bool {
        matches!(self, Strength::Assign)
    }
}

// ----------------------------------------------------------------------------
// Token-tree-based skip and recovery handling

#[derive(Debug, Copy, Clone)]
enum TTKind {
    Paren,   // ()
    Brace,   // {}
    Bracket, // []
}

impl TTKind {
    fn from_token(token: &Token) -> Option<TTKind> {
        match *token {
            Token!['('] => Some(TTKind::Paren),
            Token!['{'] => Some(TTKind::Brace),
            Token!['['] => Some(TTKind::Bracket),
            _ => None,
        }
    }

    fn end(self) -> &'static str {
        match self {
            TTKind::Paren => "`)`",
            TTKind::Brace => "`}`",
            TTKind::Bracket => "`]`",
        }
    }

    fn is_end(self, token: &Token) -> bool {
        matches!(
            (self, token),
            (TTKind::Paren, &Token![')'])
                | (TTKind::Brace, &Token!['}'])
                | (TTKind::Bracket, &Token![']'])
        )
    }
}

// ----------------------------------------------------------------------------
// The parser

/// A single-lookahead, recursive-descent DM parser.
///
/// Results are accumulated into an inner [ObjectTree].
/// To parse an entire environment, use [Context::parse_environment].
///
/// To parse an expression, use [Context::parse_expression].
pub struct Parser<'ctx, 'an, 'inp> {
    context: &'ctx Context,
    annotations: Option<&'an mut AnnotationTree>,
    tree: ObjectTreeBuilder,
    fatal_errored: bool,

    input: Box<dyn Iterator<Item = LocatedToken> + 'inp>,
    eof: bool,
    possible_indentation_error: bool,
    /// Lookahead buffer. Usually one token, sometimes two in error handling.
    next: VecDeque<LocatedToken>,
    location: Location,
    expected: Vec<Expected>,
    skipping_location: Option<Location>,

    doc_comments_pending: VecDeque<(Location, DocComment)>,
    module_docs: BTreeMap<FileId, Vec<(u32, DocComment)>>,

    procs: bool,
    procs_bad: u64,
    procs_good: u64,
}

impl<'ctx, 'an, 'inp> HasLocation for Parser<'ctx, 'an, 'inp> {
    fn location(&self) -> Location {
        self.location
    }
}

impl<'ctx, 'an, 'inp> Parser<'ctx, 'an, 'inp> {
    /// Construct a new parser using the given input stream.
    pub fn new<I: IntoIterator<Item = LocatedToken> + 'inp>(
        context: &'ctx Context,
        input: I,
    ) -> Self
    where
        'ctx: 'inp,
    {
        Self::new_direct(
            context,
            crate::indents::IndentProcessor::new(context, input),
        )
    }

    /// Construct a new parser directly from the given input stream, without
    /// processing indentation.
    fn new_direct<I: IntoIterator<Item = LocatedToken> + 'inp>(
        context: &'ctx Context,
        input: I,
    ) -> Self {
        Parser {
            context,
            annotations: None,
            tree: Default::default(),
            fatal_errored: false,

            input: Box::new(input.into_iter()),
            eof: false,
            possible_indentation_error: false,
            next: Default::default(),
            location: Location::UNKNOWN,
            expected: Vec::new(),
            skipping_location: None,

            doc_comments_pending: Default::default(),
            module_docs: Default::default(),

            procs: false,
            procs_bad: 0,
            procs_good: 0,
        }
    }

    pub fn enable_procs(&mut self) {
        self.procs = true;
    }

    pub fn annotate_to(&mut self, annotations: &'an mut AnnotationTree) {
        self.annotations = Some(annotations);
        self.procs = true;
    }

    pub fn parse_object_tree(mut self) -> ObjectTree {
        self.tree.register_builtins();
        self.run();
        self.finalize_object_tree()
    }

    pub fn parse_object_tree_2(mut self) -> (bool, ObjectTree) {
        self.tree.register_builtins();
        self.run();
        (self.fatal_errored, self.finalize_object_tree())
    }

    #[doc(hidden)]
    pub fn parse_object_tree_without_builtins(mut self) -> ObjectTree {
        self.run();
        self.tree.skip_finish()
    }

    pub fn parse_with_module_docs(
        mut self,
    ) -> (ObjectTree, BTreeMap<FileId, Vec<(u32, DocComment)>>) {
        self.tree.register_builtins();
        self.run();
        let docs = std::mem::take(&mut self.module_docs);
        (self.finalize_object_tree(), docs)
    }

    pub fn parse_annotations_only(mut self, annotations: &'an mut AnnotationTree) {
        self.annotate_to(annotations);
        self.run();
    }

    fn run(&mut self) {
        let root = self.root();
        if let Err(mut e) = self.require(root) {
            let loc = e.location();
            e = e.with_severity(Severity::Error);
            e.add_note(loc, "fatal error: the parser cannot continue");
            e.add_note(loc, "constant evaluation will be skipped");
            self.fatal_errored = true;
            self.context.register_error(e);
        }
    }

    fn finalize_object_tree(self) -> ObjectTree {
        let procs_total = self.procs_good + self.procs_bad;
        if self.procs_bad > 0 {
            eprintln!(
                "parsed {}/{} proc bodies ({}%)",
                self.procs_good,
                procs_total,
                (self.procs_good * 100 / procs_total)
            );
        }

        self.tree.finish(self.context, self.fatal_errored)
    }

    // ------------------------------------------------------------------------
    // Basic setup

    // Call this to get a DMError in the event of an entry point returning None
    fn parse_error(&mut self) -> DMError {
        let expected = self
            .expected
            .iter()
            .collect::<indexmap::IndexSet<_>>() // Deduplicate
            .iter()
            .map(ToString::to_string)
            .collect::<Vec<_>>()
            .join(", ");
        if self.eof {
            let mut error = self.error(format!("got EOF, expected one of: {expected}"));
            if let Some(loc) = self.skipping_location {
                error.add_note(loc, "unmatched pair here");
            }
            error
        } else {
            let got = self.peek();
            let message = format!("got `{got:#}`, expected one of: {expected}");
            let mut error = self.error(message);
            if self.possible_indentation_error {
                let next = self.peek_n(1);
                error.add_note(
                    next.start,
                    "check for extra indentation at the start of the next line",
                );
                self.possible_indentation_error = false;
            }
            error
        }
    }

    fn require<T>(&mut self, t: Result<Option<T>, DMError>) -> Result<T, DMError> {
        match t {
            Ok(Some(v)) => Ok(v),
            Ok(None) => Err(self.parse_error()),
            Err(e) => Err(e),
        }
    }

    /// Push an alternative to the "got X, expected one of: ..." list.
    fn expected(&mut self, expected: impl Into<Cow<'static, str>>) {
        let expected = expected.into();
        if !expected.is_empty() {
            // Deduped when the error is reported
            self.expected.push(Expected::Text(expected));
        }
    }

    /// Peek next token without consuming it, and update location.
    fn peek(&mut self) -> &Token {
        self.peek_n(0);
        let t = self.next.front().unwrap();
        self.location = t.start;
        &t.token
    }

    fn peek_n(&mut self, n: usize) -> &LocatedToken {
        while n >= self.next.len() {
            match self.input.next() {
                Some(LocatedToken {
                    start: location,
                    end: _,
                    token: Token::DocComment(comment),
                }) => {
                    self.doc_comments_pending.push_back((location, comment));
                },
                Some(token) => {
                    self.next.push_back(token);
                },
                None => {
                    if !self.eof {
                        self.eof = true;
                        self.next.push_back(LocatedToken {
                            start: self.location,
                            end: self.location,
                            token: Token::Eof,
                        });
                    } else {
                        panic!("internal parser error: kept parsing after EOF");
                    }
                },
            }
        }
        self.next.get(n).unwrap()
    }

    /// Consume next token unconditionally. Cannot be undone. Try `take_match!` instead.
    fn take(&mut self) -> Token {
        self.peek(); // Always populates self.next, so .take().unwrap() is OK
        self.doc_comments_pending.clear();
        self.expected.clear();
        self.next.pop_front().unwrap().token
    }

    fn next_comment_of_target(&mut self, target: DocTarget) -> Status<DocComment> {
        loop {
            if let Some((location, comment)) = self.doc_comments_pending.pop_front() {
                if comment.target == target {
                    self.location = location;
                    return success(comment);
                } else if comment.target == DocTarget::FollowingItem {
                    //^ out-of-position `//!` comments have to be dropped or they infect later declarations
                    self.doc_comments_pending.push_front((location, comment));
                    return Ok(None);
                }
            }
            if !self.next.is_empty() {
                return Ok(None);
            }
            match self.input.next() {
                Some(LocatedToken {
                    start: location,
                    end: _,
                    token: Token::DocComment(comment),
                }) => {
                    if comment.target == target {
                        self.location = location;
                        return success(comment);
                    } else if comment.target == DocTarget::FollowingItem {
                        //^ out-of-position `//!` comments have to be dropped or they infect later declarations
                        self.doc_comments_pending.push_front((location, comment));
                        return Ok(None);
                    }
                },
                Some(other) => {
                    self.next.push_back(other);
                    return Ok(None);
                },
                None => return Ok(None),
            }
        }
    }

    fn updated_location(&mut self) -> Location {
        self.peek();
        self.location
    }

    #[inline]
    fn annotate<F: FnOnce() -> Annotation>(&mut self, start: Location, f: F) {
        let end = self.updated_location();
        self.annotate_precise(start..end, f);
    }

    fn annotate_precise<F: FnOnce() -> Annotation>(&mut self, range: Range<Location>, f: F) {
        if let Some(dest) = self.annotations.as_mut() {
            dest.insert(range, f());
        }
    }

    fn exact(&mut self, tok: impl AsRef<Token>) -> Status<()> {
        self.expected(tok.as_ref().single_quoted());
        if self.peek() == tok.as_ref() {
            self.take();
            SUCCESS
        } else {
            try_another()
        }
    }

    fn ident(&mut self) -> Status<Ident> {
        self.expected("identifier");
        take_match!(self {
            Token::Ident(i, _) => success(i),
        } else try_another())
    }

    fn ident_in_seq(&mut self, idx: usize) -> Status<Ident> {
        let start = self.updated_location();
        self.expected("identifier");
        take_match!(self {
            Token::Ident(i, _) => {
                self.annotate(start, || Annotation::InSequence(idx));
                success(i)
            },
            Token::Int(i) => {
                // Handles `var/const/OPEN = 1` in some old codebases.
                DMError::new(start, format!("got `{i}`, expected identifier")).register(self.context);
                let i = Ident::from_nonstatic(&i.to_string());
                self.annotate(start, || Annotation::InSequence(idx));
                success(i)
            },
            Token![..] => {
                // Handles unscoped `..()` in some old codebases.
                DMError::new(start, "got `..`, expected identifier").register(self.context);
                let i = ident!("..");
                self.annotate(start, || Annotation::InSequence(idx));
                success(i)
            },
        } else try_another())
    }

    fn exact_ident(&mut self, ident: Ident) -> Status<()> {
        self.expected.push(Expected::Keyword(ident.clone()));
        take_match!(self {
            Token::Ident(i, _) if *i == ident => SUCCESS,
        } else try_another())
    }

    // ------------------------------------------------------------------------
    // Doc comment tracking

    fn following_doc_comment(&mut self) -> Status<DocComment> {
        //self.expected("`///`");
        //self.expected("`/**`");
        self.next_comment_of_target(DocTarget::FollowingItem)
    }

    fn enclosing_doc_comment(&mut self) -> Status<DocComment> {
        //self.expected("`//!`");
        //self.expected("`/*!`");
        self.next_comment_of_target(DocTarget::EnclosingItem)
    }

    // ------------------------------------------------------------------------
    // Object tree - root

    fn root(&mut self) -> Status<()> {
        self.tree_entries(self.tree.root_index(), None, None, Token::Eof)
    }

    fn tree_entries(
        &mut self,
        current: TypeIndex,
        proc_builder: Option<ProcDeclBuilder>,
        var_type: Option<VarTypeBuilder>,
        terminator: Token,
    ) -> Status<()> {
        loop {
            self.expected("`;`");
            if terminator != Token::Eof {
                self.expected(terminator.single_quoted());
            }

            if current == self.tree.root_index() {
                self.expected("`//!`");
                self.expected("`/*!`");
                if let Some(module_comment) = self.enclosing_doc_comment()? {
                    // If we're not inside a type, this is where module `//!` comments appear.
                    self.module_docs
                        .entry(self.location.file)
                        .or_default()
                        .push((self.location.line, module_comment));
                    continue;
                }
            }

            take_match!(self {
                Token::Eof => break,
                tok if tok == &terminator => break,
                Token![;] => continue,
            } else {
                require!(self.tree_entry(current, proc_builder, var_type.clone()));
            });
        }
        SUCCESS
    }

    // ------------------------------------------------------------------------
    // Object tree - types

    fn tree_path(&mut self, always_absolute: bool) -> Status<(bool, Vec<Ident>)> {
        // path :: '/'? ident ('/' ident?)*

        // handle leading slash
        let start = self.updated_location();
        let (absolute, spurious_lead) = self.possible_leading_slash()?;
        let mut slash_loc = self.location;

        // 2 is ~66.0%, 4 is ~83.4%, 8 is ~99.9%
        let mut parts: Vec<Ident> = Vec::with_capacity(2);
        // expect at least one ident
        match self.ident_in_seq(parts.len())? {
            Some(i) => parts.push(i),
            None if !(absolute || spurious_lead) => return Ok(None),
            None => {
                slash_loc.column += 1;
                self.annotate_precise(slash_loc..slash_loc, || {
                    Annotation::IncompleteTreePath(absolute, parts.clone())
                });
                self.context
                    .register_error(self.error("path has no effect"));
                return success((absolute, Vec::new()));
            },
        }
        // followed by ('/' ident)*
        while self.slash()?.is_some() {
            let mut slash_loc = self.location;
            if let Some(i) = self.ident_in_seq(parts.len())? {
                parts.push(i);
            } else {
                // .../operator/<non-ident> = ... / "operator/"
                // but .../operator/ident = ... / "operator" / "ident"
                let last: &mut Ident = parts.last_mut().unwrap();
                if *last == ident!("operator") {
                    *last = ident!("operator/");
                }

                slash_loc.column += 1;
                self.annotate_precise(slash_loc..slash_loc, || {
                    Annotation::IncompleteTreePath(absolute || always_absolute, parts.clone())
                });
            }
        }

        self.annotate(start, || {
            Annotation::TreePath(absolute || always_absolute, parts.clone())
        });
        success((absolute, parts))
    }

    /// Look for nothing, silently accept `/`, and complain but continue if we see a `.` or `:`.
    ///
    /// Return: `(absolute, spurious_lead)`
    fn possible_leading_slash(&mut self) -> Result<(bool, bool), DMError> {
        self.expected("`/`");
        take_match!(self {
            Token![/] => Ok((true, false)),
            t @ Token![.] |
            t @ Token![CloseColon] |
            t @ Token![:] => {
                self.error(format!("path started by {}, should be unprefixed", t.single_quoted()))
                    .with_severity(Severity::Warning)
                    .register(self.context);
                Ok((false, true))
            },
        } else Ok((false, false)))
    }

    /// Look for a `/`, and complain but continue if we see a `.` or `:`.
    fn slash(&mut self) -> Status<()> {
        self.expected("`/`");
        take_match!(self {
            Token![/] => SUCCESS,
            t @ Token![.] |
            t @ Token![CloseColon] |
            t @ Token![:] => {
                self.error(format!("path separated by {}, should be `/`", t.single_quoted()))
                    .with_severity(Severity::Warning)
                    .register(self.context);
                SUCCESS
            },
        } else try_another())
    }

    #[allow(clippy::too_many_arguments)]
    fn traverse_tree(
        &mut self,
        current: &mut TypeIndex,
        proc_builder: &mut Option<ProcDeclBuilder>,
        var_type: &mut Option<VarTypeBuilder>,
        path_len: usize,
        absolute: bool,
        relative_type_location: &mut Option<Location>,
        each: &Ident,
    ) {
        if *each == ident!("var") {
            *var_type = Some(VarTypeBuilder::default());
        } else if let Some(var_type) = var_type.as_mut() {
            if let Some(flag) = VarTypeFlags::from_ident(each) {
                var_type.flags |= flag;
            } else {
                var_type.type_path.push(each.to_owned());
            }
        } else if let Some(kind) = ProcDeclKind::from_name(each) {
            *proc_builder = Some(ProcDeclBuilder::new(kind, None));
        } else if let Some(builder) = proc_builder.as_mut() {
            let flags = ProcFlags::from_ident(each);
            if let Some(found) = flags {
                builder.flags |= found
            } else {
                self.error("cannot have sub-blocks of `proc/` block")
                    .register(self.context);
            }
        } else {
            let len = self
                .tree
                .get_path(*current)
                .chars()
                .filter(|&c| c == '/')
                .count()
                + path_len;
            *current = self.tree.subtype_or_add(self.location, *current, each, len);

            if !absolute
                && self
                    .context
                    .config()
                    .code_standards
                    .disallow_relative_type_definitions
            {
                *relative_type_location = Some(self.location);
            }
        }
    }

    fn tree_entry(
        &mut self,
        mut current: TypeIndex,
        mut proc_builder: Option<ProcDeclBuilder>,
        mut var_type: Option<VarTypeBuilder>,
    ) -> Status<()> {
        // tree_entry :: path ';'
        // tree_entry :: path '{' tree_entry* '}'
        // tree_entry :: path '=' expression ';'
        // tree_entry :: path '(' argument_list ')' ';'
        // tree_entry :: path '(' argument_list ')' code_block

        let entry_start = self.updated_location();

        let mut docs = DocCollection::default();
        while let Some(doc_comment) = self.following_doc_comment()? {
            docs.push(doc_comment);
        }

        // Handle spurious `{;}` at the tree level in case of misindented block comments.
        let mut garbage: bool = false;
        while *self.peek() == Token!['{'] {
            if !garbage {
                self.expected("`/`");
                self.expected("identifier");
                self.parse_error().register(self.context);
            }
            garbage = true;
            self.take();
            while *self.peek() == Token![;] {
                self.take();
            }
            require!(self.exact(Token!['}']));
        }

        // read and calculate the current path
        let (absolute, mut path) = if docs.is_empty() && !garbage {
            leading!(self.tree_path(false))
        } else {
            require!(self.tree_path(false))
        };

        if absolute && current != self.tree.root_index() {
            DMError::new(
                entry_start,
                format!(
                    "nested absolute path inside {}",
                    self.tree.get_path(current)
                ),
            )
            .with_severity(Severity::Warning)
            .register(self.context);
            current = self.tree.root_index();
        }

        let path_len = path.len();
        let Some((last_part, traverse)) = path.split_last_mut() else {
            self.error("tree entry appears to have no name")
                .register(self.context);
            return SUCCESS;
        };

        let mut relative_type_location = None;
        macro_rules! handle_relative_type_error {
            () => {
                if let Some(loc) = relative_type_location {
                    DMError::new(loc, "relatively pathed type defined here")
                        .with_severity(Severity::Warning)
                        .register(self.context);
                }
            };
        }

        for each in traverse {
            self.traverse_tree(
                &mut current,
                &mut proc_builder,
                &mut var_type,
                path_len,
                absolute,
                &mut relative_type_location,
                each,
            );
        }

        // parse operator overloading definitions
        if *last_part == ident!("operator")
            && let Some(operator_x) = self.try_read_operator_name()?
        {
            *last_part = operator_x;
        }

        let var_suffix = if var_type.is_some() {
            require!(self.var_suffix())
        } else {
            Default::default()
        };

        // Same-line `//!` comment for types.
        // Also incidentally allows putting `/*!` in weird places, but that's probably fine.
        while let Some(doc_comment) = self.enclosing_doc_comment()? {
            docs.push(doc_comment);
        }

        // read the contents for real
        self.expected("`=`");
        self.expected("`(`");
        self.expected("`{`");
        match self.peek() {
            Token!['{'] => {
                self.take();
                // `thing{` - block
                self.traverse_tree(
                    &mut current,
                    &mut proc_builder,
                    &mut var_type,
                    path_len,
                    absolute,
                    &mut relative_type_location,
                    last_part,
                );
                handle_relative_type_error!();
                let start = self.updated_location();

                // Inside-block `//!` comments for types.
                while let Some(comment) = self.enclosing_doc_comment()? {
                    docs.push(comment);
                }
                if !docs.is_empty() && (proc_builder.is_some() || var_type.is_some()) {
                    // Can't apply docs to `var/` or `proc/` blocks.
                    DMError::new(
                        start,
                        "docs on `var/` or `proc/` block will be applied to their type",
                    )
                    .with_severity(Severity::Warning)
                    .register(self.context);
                }
                self.tree.extend_docs(current, docs);

                require!(self.tree_entries(current, proc_builder, var_type.clone(), Token!['}']));

                let node = self.tree.get_path(current).to_owned();
                self.annotate(start, || {
                    Annotation::TreeBlock(reconstruct_path(
                        &node,
                        proc_builder,
                        var_type.as_ref(),
                        "",
                    ))
                });
                SUCCESS
            },
            Token![=] => {
                self.take();
                // `something=` - var
                handle_relative_type_error!();
                let location = self.location;

                let expression = require!(self.expression());
                // TODO: save `in` expression?
                let (input_type, _) = require!(self.input_specifier());

                // We have to annotate prior to consuming the statement terminator, as we
                // will otherwise consume following whitespace resulting in a bad annotation range
                let node = self.tree.get_path(current).to_owned();
                self.annotate(entry_start, || {
                    Annotation::Variable(reconstruct_path(
                        &node,
                        proc_builder,
                        var_type.as_ref(),
                        last_part,
                    ))
                });

                // Allow `//!` doc comments at the end of the line.
                while let Some(comment) = self.enclosing_doc_comment()? {
                    docs.push(comment);
                }

                require!(self.statement_terminator());

                if let Some(mut var_type) = var_type {
                    var_type.suffix(&var_suffix);
                    var_type.input_type = input_type;
                    self.tree.declare_var(
                        current,
                        last_part,
                        location,
                        docs,
                        var_type.build(),
                        Some(expression),
                    );
                } else {
                    self.tree
                        .override_var(current, last_part, location, docs, expression);
                }

                SUCCESS
            },
            Token!['('] => {
                // `something(` - proc
                require!(self.proc_params_and_body(
                    current,
                    proc_builder,
                    last_part,
                    entry_start,
                    absolute,
                    docs
                ));
                SUCCESS
            },
            _ => {
                // usually `thing;` - a contentless declaration

                let input_type = if var_type.is_some() {
                    // TODO: save `in` expression?
                    require!(self.input_specifier()).0
                } else {
                    None
                };

                // Same-line `//!` comment AFTER
                while let Some(comment) = self.enclosing_doc_comment()? {
                    docs.push(comment);
                }

                if *last_part == ident!("var") {
                    self.error("`var;` item has no effect")
                        .with_severity(Severity::Warning)
                        .register(self.context);
                } else if let Some(mut var_type) = var_type.take() {
                    if VarTypeFlags::from_ident(last_part).is_some() {
                        self.error(format!("`var/{last_part};` item has no effect"))
                            .with_severity(Severity::Warning)
                            .register(self.context);
                    } else {
                        var_type.suffix(&var_suffix);
                        var_type.input_type = input_type;
                        let node = self.tree.get_path(current).to_owned();
                        self.annotate(entry_start, || {
                            Annotation::Variable(reconstruct_path(
                                &node,
                                proc_builder,
                                Some(&var_type),
                                last_part,
                            ))
                        });
                        self.tree.declare_var(
                            current,
                            last_part,
                            self.location,
                            docs,
                            var_type.build(),
                            var_suffix.into_initializer(),
                        );
                    }
                } else if ProcDeclKind::from_name(last_part).is_some() {
                    self.error("`proc;` item has no effect")
                        .with_severity(Severity::Warning)
                        .register(self.context);
                } else if proc_builder.is_some() {
                    self.error("child of `proc/` without body")
                        .register(self.context);
                } else {
                    handle_relative_type_error!();
                    let len = self
                        .tree
                        .get_path(current)
                        .chars()
                        .filter(|&c| c == '/')
                        .count()
                        + path_len;
                    current = self
                        .tree
                        .subtype_or_add(self.location, current, last_part, len);
                    self.tree.extend_docs(current, docs);
                }

                SUCCESS
            },
        }
    }

    // ------------------------------------------------------------------------
    // Object tree - Vars

    // ------------------------------------------------------------------------
    // Object tree - Procs

    fn try_read_operator_name(&mut self) -> Result<Option<Ident>, DMError> {
        if self.exact(Token![%])?.is_some() {
            Ok(Some(ident!("operator%")))
        } else if self.exact(Token![%=])?.is_some() {
            Ok(Some(ident!("operator%=")))
        } else if self.exact(Token![%%])?.is_some() {
            Ok(Some(ident!("operator%%")))
        } else if self.exact(Token![%%=])?.is_some() {
            Ok(Some(ident!("operator%%=")))
        } else if self.exact(Token![&])?.is_some() {
            Ok(Some(ident!("operator&")))
        } else if self.exact(Token![&=])?.is_some() {
            Ok(Some(ident!("operator&=")))
        } else if self.exact(Token![*])?.is_some() {
            Ok(Some(ident!("operator*")))
        } else if self.exact(Token![**])?.is_some() {
            Ok(Some(ident!("operator**")))
        } else if self.exact(Token![*=])?.is_some() {
            Ok(Some(ident!("operator*=")))
        } else if self.exact(Token![/])?.is_some() {
            // Here for completeness, but REALLY handled in tree_path().
            Ok(Some(ident!("operator/")))
        } else if self.exact(Token![/=])?.is_some() {
            Ok(Some(ident!("operator/=")))
        } else if self.exact(Token![+])?.is_some() {
            Ok(Some(ident!("operator+")))
        } else if self.exact(Token![++])?.is_some() {
            Ok(Some(ident!("operator++")))
        } else if self.exact(Token![+=])?.is_some() {
            Ok(Some(ident!("operator+=")))
        } else if self.exact(Token![-])?.is_some() {
            Ok(Some(ident!("operator-")))
        } else if self.exact(Token![--])?.is_some() {
            Ok(Some(ident!("operator--")))
        } else if self.exact(Token![-=])?.is_some() {
            Ok(Some(ident!("operator-=")))
        } else if self.exact(Token![<])?.is_some() {
            Ok(Some(ident!("operator<")))
        } else if self.exact(Token![<<])?.is_some() {
            Ok(Some(ident!("operator<<")))
        } else if self.exact(Token![<<=])?.is_some() {
            Ok(Some(ident!("operator<<=")))
        } else if self.exact(Token![<=])?.is_some() {
            Ok(Some(ident!("operator<=")))
        } else if self.exact(Token![<=>])?.is_some() {
            Ok(Some(ident!("operator<=>")))
        } else if self.exact(Token![>])?.is_some() {
            Ok(Some(ident!("operator>")))
        } else if self.exact(Token![>=])?.is_some() {
            Ok(Some(ident!("operator>=")))
        } else if self.exact(Token![>>])?.is_some() {
            Ok(Some(ident!("operator>>")))
        } else if self.exact(Token![>>=])?.is_some() {
            Ok(Some(ident!("operator>>=")))
        } else if self.exact(Token![^])?.is_some() {
            Ok(Some(ident!("operator^")))
        } else if self.exact(Token![^=])?.is_some() {
            Ok(Some(ident!("operator^=")))
        } else if self.exact(Token![|])?.is_some() {
            Ok(Some(ident!("operator|")))
        } else if self.exact(Token![|=])?.is_some() {
            Ok(Some(ident!("operator|=")))
        } else if self.exact(Token![~])?.is_some() {
            Ok(Some(ident!("operator~")))
        } else if self.exact(Token![~=])?.is_some() {
            Ok(Some(ident!("operator~=")))
        } else if self.exact(Token![:=])?.is_some() {
            Ok(Some(ident!("operator:=")))
        } else if self.exact(Token!['['])?.is_some() {
            require!(self.exact(Token![']']));
            if self.exact(Token![=])?.is_some() {
                Ok(Some(ident!("operator[]=")))
            } else {
                Ok(Some(ident!("operator[]")))
            }
        } else if self.exact(Token::empty_string())?.is_some() {
            Ok(Some(ident!("operator\"\"")))
        } else {
            Ok(None)
        }
    }

    fn proc_params_and_body(
        &mut self,
        current: TypeIndex,
        proc_builder: Option<ProcDeclBuilder>,
        name: &Ident,
        entry_start: Location,
        absolute: bool,
        mut docs: DocCollection,
    ) -> Status<()> {
        leading!(self.exact(Token!['(']));

        let location = self.location;
        let parameters =
            require!(self.separated(Token![,], Token![')'], None, Parser::proc_parameter));
        let return_type = self.return_type(proc_builder)?.unwrap_or_default();

        // split off a subparser so we can keep parsing the objtree
        // even when the proc body doesn't parse
        let mut body_tt = Vec::new();
        let body_start = self.updated_location();

        // Accept `//!` comments right after the `)` of the proc.
        while let Some(comment) = self.enclosing_doc_comment()? {
            docs.push(comment);
        }

        if let Some(()) = self.statement_terminator()? {
            // proc has no body and just ends with `;`
            body_tt.push(LocatedToken::new(self.location, Token![;]));
        } else if let Some(()) = self.exact(Token!['{'])? {
            // proc has a body starting with `{`
            body_tt.push(LocatedToken::new(self.location, Token!['{']));

            // enclosing doc comments `//!` can appear after the `{`
            while let Some(comment) = self.enclosing_doc_comment()? {
                docs.push(comment);
            }

            // read the rest of the line
            while self.exact(Token!['}'])?.is_none() {
                require!(self.read_any_tt(&mut body_tt));
            }
            body_tt.push(LocatedToken::new(self.location, Token!['}']));
        } else {
            // proc has a same-line body, read until statement terminator
            while self.statement_terminator()?.is_none() {
                require!(self.read_any_tt(&mut body_tt));
            }
            body_tt.push(LocatedToken::new(self.location, Token![;]));
        }

        let code = if self.procs {
            let result = {
                let mut subparser: Parser<'ctx, '_, '_> = Parser::new(self.context, body_tt);
                if let Some(a) = self.annotations.as_mut() {
                    subparser.annotations = Some(*a);
                }
                let block = subparser.block();
                subparser.require(block)
            };
            if result.is_ok() {
                self.procs_good += 1;
            } else {
                self.procs_bad += 1;
            }
            match result {
                Err(err) => {
                    self.context.register_error(err);
                    None
                },
                Ok(code) => Some(code),
            }
        } else {
            None
        };

        match self.tree.register_proc(
            self.context,
            location,
            current,
            name,
            proc_builder,
            parameters,
            return_type,
            code,
            Some(body_start..self.location),
        ) {
            Ok((idx, proc)) => {
                proc.docs.extend(docs);
                // manually performed for borrowck reasons
                if let Some(dest) = self.annotations.as_mut() {
                    let new_stack =
                        reconstruct_path(self.tree.get_path(current), proc_builder, None, name);
                    dest.insert(
                        entry_start..body_start,
                        Annotation::ProcHeader(new_stack.to_vec(), idx),
                    );
                    dest.insert(
                        body_start..self.location,
                        Annotation::ProcBody(new_stack.to_vec(), idx),
                    );
                }
                if !absolute
                    && self
                        .context
                        .config()
                        .code_standards
                        .disallow_relative_proc_definitions
                {
                    DMError::new(location, "relatively pathed proc defined here")
                        .with_severity(Severity::Warning)
                        .register(self.context);
                }
            },
            Err(e) => self.context.register_error(e),
        };

        SUCCESS
    }

    fn proc_parameter(&mut self) -> Status<Parameter> {
        if let Some(()) = self.exact(Token![...])? {
            return success(Parameter {
                var_type: Default::default(),
                name: ident!("..."),
                default: None,
                in_list: None,
                location: self.location,
            });
        }

        // `name` or `obj/name` or `var/obj/name` or ...
        let leading_loc = self.updated_location();
        let (_absolute, mut path) = leading!(self.tree_path(true));
        let name = match path.pop() {
            Some(name) => name,
            None => {
                self.parse_error().register(self.context);
                crate::ast::Ident::default()
            },
        };
        if path.first().is_some_and(|i| *i == ident!("var")) {
            path.remove(0);
            DMError::new(leading_loc, "`var/` is unnecessary here")
                .with_severity(Severity::Hint)
                .with_errortype("var_in_proc_parameter")
                .register(self.context);
        }
        let mut var_type: VarTypeBuilder = path.into_iter().collect();
        if var_type.flags.is_static() {
            DMError::new(leading_loc, "`static/` has no effect here")
                .with_severity(Severity::Warning)
                .with_errortype("static_in_proc_parameter")
                .register(self.context);
        }
        let location = self.location;
        // In parameters, the expression within the annotation is ignored.
        var_type.suffix(&require!(self.var_suffix()));
        // = <expr>
        let default = if let Some(()) = self.exact(Token![=])? {
            Some(require!(self.expression()))
        } else {
            None
        };
        let (input_type, in_list) = require!(self.input_specifier());
        var_type.input_type = input_type;

        // Allow a trailing `;` since BYOND accepts it, but this is dumb
        if let Some(()) = self.exact(Token![;])? {
            DMError::new(self.updated_location(), "extraneous `;` in proc parameter")
                .with_severity(Severity::Warning)
                .with_errortype("semicolon_in_proc_parameter")
                .register(self.context);
        }

        success(Parameter {
            var_type: var_type.build(),
            name,
            default,
            in_list,
            location,
        })
    }

    // ------------------------------------------------------------------------
    // Statements

    /// Parse list size declarations.
    fn var_suffix(&mut self) -> Status<VarSuffix> {
        let mut list = Vec::new();
        while let Some(()) = self.exact(Token!['['])? {
            list.push(self.expression()?);
            require!(self.exact(Token![']']));
        }
        success(VarSuffix { list })
    }

    /// Parse an optional 'as' input_type and 'in' expression pair.
    fn input_specifier(&mut self) -> Status<(Option<InputType>, Option<Expression>)> {
        // as obj|turf
        let input_type = if let Some(()) = self.exact_ident(ident!("as"))? {
            Some(require!(self.input_type()))
        } else {
            None
        };
        // `in view(7)` or `in list("a", "b")` or ...
        let in_list;
        if let Some(()) = self.exact(Token![in])? {
            in_list = Some(require!(self.expression()));
            // in case it is out of order
            if let Some(()) = self.exact_ident(ident!("as"))? {
                self.error("`as` clause should precede `in` clause, and is being ignored")
                    .with_errortype("in_precedes_as")
                    .with_severity(Severity::Warning)
                    .register(self.context);
                let _ = require!(self.input_type());
            }
        } else {
            in_list = None;
        }
        success((input_type, in_list))
    }

    /// Parse an optional as return type signifier (for procs)
    fn return_type(&mut self, proc_builder: Option<ProcDeclBuilder>) -> Status<ProcReturnType> {
        if self.exact_ident(ident!("as"))?.is_none() {
            return try_another();
        }

        if proc_builder.is_none() {
            self.error("cannot specify a return type for a proc override")
                .register(self.context);
        }

        // Alternative one: a traditional input type as usually follows `as`.
        if let Some(input_type) = self.input_type()? {
            return success(ProcReturnType::InputType(input_type));
        }

        // Option two: a typepath.
        require!(self.exact(Token![/]));
        let mut path_vec = vec![require!(self.ident())];
        while let Some(()) = self.exact(Token![/])? {
            path_vec.push(require!(self.ident()));
        }

        success(ProcReturnType::TypePath(path_vec.into_iter().collect()))
    }

    /// Parse a verb input type. Used by proc params and the input() form.
    fn input_type(&mut self) -> Status<InputType> {
        // Not supporting `as((mob|obj)|turf)` constructs right now.
        if self.exact(Token!['('])?.is_some() {
            require!(self.exact(Token![')']));
            return success(InputType::empty());
        }

        let ident = leading!(self.ident());
        let mut as_what = match InputType::from_str(&ident) {
            Ok(what) => what,
            Err(()) => {
                self.context
                    .register_error(self.error(format!("bad input type: `{ident}`")));
                InputType::empty()
            },
        };
        while let Some(()) = self.exact(Token![|])? {
            let ident = require!(self.ident());
            match InputType::from_str(&ident) {
                Ok(what) => as_what |= what,
                Err(()) => {
                    self.context
                        .register_error(self.error(format!("bad input type: `{ident}`")));
                },
            }
        }
        success(as_what)
    }

    /// Parse a block
    fn block(&mut self) -> Status<Block> {
        let mut vars = Vec::new();
        let result = if let Some(()) = self.exact(Token!['{'])? {
            let mut statements = Vec::new();
            loop {
                if let Some(()) = self.exact(Token!['}'])? {
                    break;
                } else if let Some(()) = self.exact(Token![;])? {
                    continue;
                } else {
                    statements.push(require!(self.statement(&mut vars)));
                }
            }
            statements
        } else if let Some(()) = self.statement_terminator()? {
            // empty blocks: proc/foo();
            Vec::new()
        } else {
            // and one-line blocks: if(1) neat();
            let statement = require!(self.statement(&mut vars));
            vec![statement]
        };
        for (loc, var_type, name) in vars {
            self.annotate(loc, || Annotation::LocalVarScope(var_type, name));
        }
        success(result.into_boxed_slice())
    }

    fn statement(
        &mut self,
        vars: &mut Vec<(Location, VarType, Ident)>,
    ) -> Status<Spanned<Statement>> {
        let start = self.location();
        let spanned = |v| success(Spanned::new(start, v));

        // BLOCK STATEMENTS
        if let Some(()) = self.exact_ident(ident!("if"))? {
            // statement :: 'if' '(' expression ')' block ('else' 'if' '(' expression ')' block)* ('else' block)?
            require!(self.exact(Token!['(']));
            let expr = Spanned::new(self.location(), require!(self.expression()));
            require!(self.exact(Token![')']));
            let block = require!(self.block());
            let mut arms = vec![(expr, block)];

            let mut else_arm = None;
            self.skip_phantom_semicolons()?;
            while let Some(()) = self.exact_ident(ident!("else"))? {
                if let Some(()) = self.exact_ident(ident!("if"))? {
                    require!(self.exact(Token!['(']));
                    let expr = Spanned::new(self.location(), require!(self.expression()));
                    require!(self.exact(Token![')']));
                    let block = require!(self.block());
                    arms.push((expr, block));
                } else {
                    else_arm = Some(require!(self.block()));
                    break;
                }
                self.skip_phantom_semicolons()?;
            }

            spanned(Statement::If { arms, else_arm })
        } else if let Some(()) = self.exact_ident(ident!("while"))? {
            // statement :: 'while' '(' expression ')' block
            require!(self.exact(Token!['(']));
            let condition = Spanned::new(self.location, require!(self.expression()));
            require!(self.exact(Token![')']));
            let block = require!(self.block());
            spanned(Statement::While {
                condition: Box::new(condition),
                block,
            })
        } else if let Some(()) = self.exact_ident(ident!("do"))? {
            // statement :: 'do' block 'while' '(' expression ')' ';'
            let block = require!(self.block());
            self.skip_phantom_semicolons()?;
            require!(self.exact_ident(ident!("while")));
            require!(self.exact(Token!['(']));
            let condition = Spanned::new(self.location(), require!(self.expression()));
            require!(self.exact(Token![')']));
            require!(self.statement_terminator());
            spanned(Statement::DoWhile {
                block,
                condition: Box::new(condition),
            })
        } else if let Some(()) = self.exact_ident(ident!("for"))? {
            // for ()
            // for (Var [as Type] [in List]) Statement
            // for (Init, Test, Inc) Statement
            // for (Var in Low to High)
            // for (Var = Low to High)
            require!(self.exact(Token!['(']));
            let init = self.simple_statement(true, vars)?;

            // We do this here otherwise it's consumed after the comma (for key-value loops with typed keys)
            let key_input_type = if let Some(()) = self.exact_ident(ident!("as"))? {
                Some(require!(self.input_type()))
            } else {
                None
            };

            // three-pronged loop form ("for loop")
            if let Some(()) = self.semicolon()? {
                // for(init; test; [inc])
                let test = self.expression()?;
                let inc = match self.semicolon()? {
                    Some(()) => self.simple_statement(false, vars)?,
                    None => None,
                };
                require!(self.exact(Token![')']));
                spanned(Statement::ForLoop {
                    init: init.map(Box::new),
                    test: test.map(Box::new),
                    inc: inc.map(Box::new),
                    block: require!(self.block()),
                })
            // ... copypasted but with commas
            } else if let Some(()) = self.comma()? {
                // for(init, test [, inc])
                let test = self.expression()?;
                let inc = match self.comma()? {
                    Some(()) => self.simple_statement(false, vars)?,
                    None => None,
                };
                // Increment exists
                if inc.is_some() {
                    require!(self.exact(Token![')']));
                    spanned(Statement::ForLoop {
                        init: init.map(Box::new),
                        test: test.map(Box::new),
                        inc: inc.map(Box::new),
                        block: require!(self.block()),
                    })
                } else {
                    // for (..., ... in ...)
                    match test {
                        // This should necessarily be caught because the expression is going be
                        //for(k, [v in x]) and [v in x] will be passed as BinaryOp::In
                        // This is a bit ugly but it workss
                        Some(Expression::BinaryOp {
                            op: BinaryOp::In,
                            lhs,
                            rhs,
                        }) => {
                            // Just... throws an error and pulls some type info if it's there
                            let (var_type, key) = match init {
                                Some(Statement::Var(var_statement)) => match var_statement.value {
                                    None => (Some(var_statement.var_type), var_statement.name),
                                    _ => return Err(self.error("cannot assign a value to key in a for(key, value) statement")),
                                },
                                Some(Statement::Expr(expr)) => match expr.into_ident() {
                                    Some(name) => (None, name),
                                    _ => return Err(self.error("for-list must start with variable")),
                                },
                                _ => return Err(self.error("for-list must start with variable")),
                            };
                            // Value is the lhs of for(k, [v in x])
                            // It should also pass only if it's an ident
                            let Some(value) = lhs.into_ident() else {
                                return Err(self.error(
                                    "value must be a variable in a for (key, value) statement",
                                ));
                            };
                            // TODO : check if `x` is an ident/a "list()" or "alist()" statement ?
                            require!(self.exact(Token![')']));
                            // Returns a for(k,v)
                            spanned(Statement::ForKeyValue(Box::new(ForKeyValueStatement {
                                var_type,
                                key,
                                key_input_type,
                                value,
                                in_list: Some(*rhs), // We'll assume the rhs of [v in x] is a list. Any other case, DM will catch anyway.
                                block: require!(self.block()),
                            })))
                        },
                        // We will just assume everything else for(k, [...]) is a two-pronged for loop
                        // for (init, test) {...}
                        _ => {
                            require!(self.exact(Token![')']));
                            spanned(Statement::ForLoop {
                                init: init.map(Box::new),
                                test: test.map(Box::new),
                                inc: inc.map(Box::new),
                                block: require!(self.block()),
                            })
                        },
                    }
                }
            } else if let Some(init) = init {
                // in-list form ("for list")
                let (var_type, name) = match init {
                    // this is a really terrible way to do this
                    Statement::Var(vs) => match vs.value {
                        None => (Some(vs.var_type), vs.name),
                        Some(value) => {
                            // for(var/a = 1 to
                            require!(self.exact_ident(ident!("to")));
                            let rhs = require!(self.expression());
                            return spanned(require!(self.for_range(
                                Some(vs.var_type),
                                vs.name,
                                value,
                                rhs
                            )));
                        },
                    },
                    Statement::Expr(Expression::AssignOp {
                        op: AssignOp::Assign,
                        lhs,
                        rhs,
                    }) => {
                        // for(a = 1 to
                        let Some(name) = lhs.into_ident() else {
                            return Err(self.error("for-list must start with variable"));
                        };
                        require!(self.exact_ident(ident!("to")));
                        let to_rhs = require!(self.expression());
                        return spanned(require!(self.for_range(None, name, *rhs, to_rhs)));
                    },
                    Statement::Expr(Expression::BinaryOp {
                        op: BinaryOp::In,
                        lhs,
                        rhs,
                    }) => {
                        let Some(name) = lhs.into_ident() else {
                            return Err(self.error("for-list must start with variable"));
                        };
                        match *rhs {
                            Expression::BinaryOp {
                                op: BinaryOp::To,
                                lhs,
                                rhs,
                            } => {
                                return spanned(require!(self.for_range(None, name, *lhs, *rhs)));
                            },
                            rhs => {
                                // I love code duplication, don't you?
                                require!(self.exact(Token![')']));
                                return spanned(Statement::ForList(Box::new(ForListStatement {
                                    var_type: None,
                                    name,
                                    input_type: None,
                                    in_list: Some(rhs),
                                    block: require!(self.block()),
                                })));
                            },
                        }
                    },
                    Statement::Expr(expr) => match expr.into_ident() {
                        Some(name) => (None, name),
                        _ => return Err(self.error("for-list must start with variable")),
                    },
                    _ => return Err(self.error("for-list must start with variable")),
                };

                let input_type = if let Some(()) = self.exact_ident(ident!("as"))? {
                    // for(var/a as obj
                    Some(require!(self.input_type()))
                } else {
                    // The type clause was already parsed as a potential key type.
                    key_input_type
                };

                let in_list = if let Some(()) = self.exact(Token![in])? {
                    let value = require!(self.expression());
                    if let Some(()) = self.exact_ident(ident!("to"))? {
                        let rhs = require!(self.expression());
                        return spanned(require!(self.for_range(var_type, name, value, rhs)));
                    }
                    Some(value)
                } else {
                    None
                };

                require!(self.exact(Token![')']));
                spanned(Statement::ForList(Box::new(ForListStatement {
                    var_type,
                    name,
                    input_type,
                    in_list,
                    block: require!(self.block()),
                })))
            } else {
                require!(self.exact(Token![')']));
                spanned(Statement::ForInfinite {
                    block: require!(self.block()),
                })
            }
        } else if let Some(()) = self.exact_ident(ident!("spawn"))? {
            let expr;
            if let Some(()) = self.exact(Token!['('])? {
                expr = self.expression()?;
                require!(self.exact(Token![')']));
            } else {
                expr = None;
            }
            spanned(Statement::Spawn {
                delay: expr,
                block: require!(self.block()),
            })
        } else if let Some(()) = self.exact_ident(ident!("switch"))? {
            require!(self.exact(Token!['(']));
            let expr = require!(self.expression());
            require!(self.exact(Token![')']));
            require!(self.exact(Token!['{']));
            let mut cases = Vec::new();
            let default = loop {
                if let Some(()) = self.exact_ident(ident!("if"))? {
                    require!(self.exact(Token!['(']));
                    let what = require!(self.separated(Token![,], Token![')'], None, Parser::case));
                    if what.is_empty() {
                        self.context
                            .register_error(self.error("switch case cannot be empty"));
                    }
                    let block = require!(self.block());
                    cases.push((Spanned::new(self.location(), what), block));
                } else if let Some(()) = self.exact_ident(ident!("else"))? {
                    break Some(require!(self.block()));
                } else if let Some(()) = self.exact(Token![;])? {
                    // Tolerate stray semicolons here because inert doc
                    // comments might synthesize them.
                } else {
                    break None;
                }
            };
            require!(self.exact(Token!['}']));
            spanned(Statement::Switch {
                input: Box::new(expr),
                cases: cases.into_boxed_slice(),
                default,
            })
        } else if let Some(()) = self.exact_ident(ident!("try"))? {
            let try_block = require!(self.block());
            self.skip_phantom_semicolons()?;
            require!(self.exact_ident(ident!("catch")));
            let catch_params = if let Some(()) = self.exact(Token!['('])? {
                require!(self.separated(Token![,], Token![')'], None, |this| {
                    // TODO: improve upon this cheap approximation
                    let (_, path) = leading!(this.tree_path(true));
                    success(AbsolutePath::from_iter(path))
                }))
            } else {
                Vec::new()
            };
            let catch_block = require!(self.block());
            spanned(Statement::TryCatch {
                try_block,
                catch_params: catch_params.into_boxed_slice(),
                catch_block,
            })
        // SINGLE-LINE STATEMENTS
        } else if let Some(()) = self.exact_ident(ident!("set"))? {
            let name = require!(self.ident());
            let mode = if let Some(()) = self.exact(Token![=])? {
                SettingMode::Assign
            } else if let Some(()) = self.exact(Token![in])? {
                SettingMode::In
            } else {
                return Err(self.parse_error());
            };
            let value = require!(self.expression());
            require!(self.statement_terminator());
            spanned(Statement::Setting { name, mode, value })
        } else if let Some(()) = self.exact_ident(ident!("break"))? {
            let label = self.ident()?;
            require!(self.statement_terminator());
            spanned(Statement::Break(label))
        } else if let Some(()) = self.exact_ident(ident!("continue"))? {
            let label = self.ident()?;
            require!(self.statement_terminator());
            spanned(Statement::Continue(label))
        } else if let Some(()) = self.exact_ident(ident!("del"))? {
            let expr = require!(self.expression());
            require!(self.statement_terminator());
            spanned(Statement::Del(expr))
        } else {
            let result = leading!(self.simple_statement(false, vars));

            // check for a label `ident:`
            if let Statement::Expr(ref expr) = result
                && let Some(Term::Ident(name)) = expr.as_term()
                && let Some(()) = self.exact(Token![:])?
            {
                // it's a label! check for a block
                return spanned(Statement::Label {
                    name: name.to_owned(),
                    block: require!(self.block()),
                });
            }

            require!(self.statement_terminator());
            spanned(result)
        }
    }

    fn statement_terminator(&mut self) -> Status<()> {
        self.expected("`;`");
        match self.peek() {
            Token![;] => {
                self.take();
                SUCCESS
            },
            // Handle if(1){a=1;b=2} without a trailing semicolon
            Token!['}'] => SUCCESS,
            Token!['{'] => {
                self.possible_indentation_error = true;
                try_another()
            },
            _ => try_another(),
        }
    }

    fn skip_phantom_semicolons(&mut self) -> Result<(), DMError> {
        // Indent processor inserts these semicolons which should be ignored:
        //   if(cond){block}  ;
        //   else if(cond){block}  ;
        //   else {block}  ;
        // In other situations, we really want those semicolons:
        //   thing1 = /obj{name="prefab"}  ;
        //   thing2 = "foo"  ;
        // So it's easiest to just ignore them when it makes sense.
        while let Some(()) = self.exact(Token![;])? {}
        Ok(())
    }

    // Single-line statements. Can appear in for loops. Followed by a semicolon.
    fn simple_statement(
        &mut self,
        in_for: bool,
        vars: &mut Vec<(Location, VarType, Ident)>,
    ) -> Status<Statement> {
        if let Some(()) = self.exact_ident(ident!("var"))? {
            // statement :: 'var' type_path name ('=' value)
            let mut var_stmts = Vec::new();
            loop {
                let type_path_start = self.location();
                let (_, mut tree_path) = require!(self.tree_path(true));
                let Some(name) = tree_path.pop() else {
                    return Err(self.error("`var` must be followed by a name"));
                };

                let mut var_type = tree_path.into_iter().collect::<VarTypeBuilder>();
                if var_type.flags.is_tmp() {
                    DMError::new(type_path_start, "var/tmp has no effect here")
                        .with_severity(Severity::Warning)
                        .with_errortype("tmp_no_effect")
                        .register(self.context);
                }
                if var_type.flags.is_final() {
                    DMError::new(type_path_start, "var/final has no effect here")
                        .with_severity(Severity::Warning)
                        .with_errortype("final_no_effect")
                        .register(self.context);
                }
                if var_type.flags.is_private() {
                    DMError::new(
                        type_path_start,
                        "var/SpacemanDMM_private has no effect here",
                    )
                    .with_errortype("private_var")
                    .with_severity(Severity::Warning)
                    .register(self.context);
                }
                if var_type.flags.is_protected() {
                    DMError::new(
                        type_path_start,
                        "var/SpacemanDMM_protected has no effect here",
                    )
                    .with_errortype("protected_var")
                    .with_severity(Severity::Warning)
                    .register(self.context);
                }
                let var_suffix = require!(self.var_suffix());
                var_type.suffix(&var_suffix);

                if self.annotations.is_some() {
                    vars.push((self.location, var_type.clone().build(), name.clone()));
                }

                let value = if let Some(()) = self.exact(Token![=])? {
                    Some(require!(self.expression()))
                } else {
                    var_suffix.into_initializer()
                };
                let (input_types, in_list) = if !in_for {
                    require!(self.input_specifier())
                } else {
                    (None, None)
                };
                if input_types.is_some() || in_list.is_some() {
                    self.error("`as` clause has no effect on local variables")
                        .with_severity(Severity::Warning)
                        .with_errortype("as_local_var")
                        .register(self.context);
                }

                var_stmts.push(VarStatement {
                    var_type: var_type.build(),
                    name,
                    value,
                });
                if in_for || self.exact(Token![,])?.is_none() {
                    break;
                }
            }
            if var_stmts.len() == 1 {
                success(Statement::Var(Box::new(var_stmts.remove(0))))
            } else {
                success(Statement::Vars(var_stmts))
            }
        } else if let Some(()) = self.exact_ident(ident!("return"))? {
            // statement :: 'return' ';'
            // statement :: 'return' expression ';'
            let expression = self.expression()?;
            success(Statement::Return(expression))
        } else if let Some(()) = self.exact_ident(ident!("CRASH"))? {
            // statement :: 'CRASH' '(' ')'
            // statement :: 'CRASH' '(' expression ')'
            require!(self.exact(Token!['(']));
            let expression = self.expression()?;
            require!(self.exact(Token![')']));
            success(Statement::Crash(expression))
        } else if let Some(()) = self.exact_ident(ident!("throw"))? {
            // statement :: 'throw' expression ';'
            let expression = require!(self.expression());
            success(Statement::Throw(expression))
        } else if let Some(()) = self.exact_ident(ident!("goto"))? {
            // statement :: 'goto' ident ';'
            let label_name = require!(self.ident());
            success(Statement::Goto(label_name))
        // EXPRESSION STATEMENTS
        } else {
            // statement :: expression ';'
            let expr = leading!(self.expression());
            success(Statement::Expr(expr))
        }
    }

    // for(var/a = 1 to 20
    // for(var/a in 1 to 20
    // This... isn't a boxed local, it's method arguments. Clippy??
    fn for_range(
        &mut self,
        var_type: Option<VarType>,
        name: Ident,
        start: Expression,
        end: Expression,
    ) -> Status<Statement> {
        // step 2
        let step = if let Some(()) = self.exact_ident(ident!("step"))? {
            Some(require!(self.expression()))
        } else {
            None
        };
        // )
        require!(self.exact(Token![')']));
        // {...}
        success(Statement::ForRange(Box::new(ForRangeStatement {
            var_type,
            name,
            start,
            end,
            step,
            block: require!(self.block()),
        })))
    }

    fn comma(&mut self) -> Status<()> {
        if let Some(()) = self.exact(Token![,])? {
            SUCCESS
        } else {
            Ok(None)
        }
    }

    fn semicolon(&mut self) -> Status<()> {
        if let Some(()) = self.exact(Token![;])? {
            SUCCESS
        } else {
            Ok(None)
        }
    }

    fn case(&mut self) -> Status<Case> {
        let first = require!(self.expression());
        if let Some(()) = self.exact_ident(ident!("to"))? {
            success(Case::Range(first, require!(self.expression())))
        } else {
            success(Case::Exact(first))
        }
    }

    // ------------------------------------------------------------------------
    // Expressions

    fn path_separator(&mut self) -> Status<PathOp> {
        take_match!(self {
            Token![/] => success(PathOp::Slash),
            Token![.] => success(PathOp::Dot),
            Token![CloseColon] => success(PathOp::Colon),
        } else try_another())
    }

    // distinct from a tree_path, path must begin with a path separator and can
    // use any path separator rather than just slash, AND can be followed by vars
    fn prefab(&mut self) -> Status<Box<Prefab>> {
        self.prefab_ex(Default::default())
    }

    fn prefab_ex(&mut self, mut parts: RelativePath) -> Status<Box<Prefab>> {
        // path :: path_sep ident (path_sep ident?)*
        // path_sep :: '/' | '.' | ':'
        let start = self.updated_location();

        // expect at least one path element
        let sep = match self.path_separator()? {
            Some(sep) => sep,
            None if !parts.is_empty() => return Ok(Some(Box::new(Prefab::from(parts)))),
            None => return Ok(None),
        };
        let mut separator_loc = self.location;
        if let Some(ident) = self.ident_in_seq(parts.len())? {
            parts.push((sep, ident));
        } else {
            separator_loc.column += 1;
            self.annotate_precise(separator_loc..separator_loc, || {
                Annotation::IncompleteTypePath(parts.clone(), sep)
            });
        }

        // followed by more path elements, empty ones ignored
        while let Some(sep) = self.path_separator()? {
            let mut separator_loc = self.location;
            if let Some(ident) = self.ident_in_seq(parts.len())? {
                parts.push((sep, ident));
            } else {
                separator_loc.column += 1;
                self.annotate_precise(separator_loc..separator_loc, || {
                    Annotation::IncompleteTypePath(parts.clone(), sep)
                });
            }
        }

        // avoid problems with returning an empty Vec
        if parts.is_empty() {
            parts.push((PathOp::Slash, ident!("__PARSE_ERROR__")));
        }

        self.annotate(start, || Annotation::TypePath(parts.clone()));

        // parse vars if we find them
        let mut vars = Vec::new();
        if let Some(()) = self.exact(Token!['{'])? {
            self.separated(Token![;], Token!['}'], Some(()), |this| {
                let key = require!(this.ident());
                require!(this.exact(Token![=]));
                let value = require!(this.expression());
                vars.push((key, value));
                SUCCESS
            })?;
        }

        success(Box::new(Prefab {
            path: parts,
            vars: vars.into_boxed_slice(),
        }))
    }

    fn expression(&mut self) -> Status<Expression> {
        self.expression_ex(None, false)
    }

    fn expression_ex(
        &mut self,
        strength: Option<Strength>,
        in_ternary: bool,
    ) -> Status<Expression> {
        let mut expr = leading!(self.group(in_ternary));
        loop {
            // try to read the next operator
            self.expected("operator");
            let peek = self.peek();
            let Some(&info) = BINARY_OPS.iter().find(|op| op.matches(peek)) else {
                break;
            };

            // If we're a sub-expression within a ternary expression, don't try to read further than our parent's precedence would allow
            if let Some(strength) = strength
                && info.strength > strength
            {
                break;
            }

            self.take();

            // trampoline high-strength expression parts as the lhs of the newly found op
            expr = require!(self.expression_part(
                expr,
                info,
                strength,
                in_ternary || info.strength == Strength::Conditional
            ));
        }
        success(expr)
    }

    #[allow(clippy::only_used_in_recursion)]
    fn expression_part(
        &mut self,
        lhs: Expression,
        prev_op: OpInfo,
        strength: Option<Strength>,
        in_ternary: bool,
    ) -> Status<Expression> {
        use std::cmp::Ordering;

        let mut bits = vec![lhs];
        let mut ops = vec![prev_op.oper];
        let mut rhs = require!(self.group(in_ternary));
        loop {
            // try to read the next operator...
            self.expected("operator");
            let peek = self.peek();
            let Some(&info) = BINARY_OPS.iter().find(|op| op.matches(peek)) else {
                break;
            };

            // Strength is in reverse order: A < B means A binds tighter
            match info.strength.cmp(&prev_op.strength) {
                Ordering::Less => {
                    // the operator is stronger than us... recurse down
                    self.take();
                    rhs = require!(self.expression_part(
                        rhs,
                        info,
                        strength,
                        in_ternary || info.strength == Strength::Conditional
                    ));
                },
                Ordering::Greater => {
                    // the operator is weaker than us... return up
                    break;
                },
                Ordering::Equal => {
                    // the same strength... push it to the list
                    self.take();
                    ops.push(info.oper);
                    bits.push(rhs);
                    rhs = require!(self.group(in_ternary));
                },
            }
        }

        // Handle ternary ops... they should have their own precedence or else.
        if prev_op.strength == Strength::In {
            // "in" is optionally ternary: (x in 1 to 5)
            if let Some(()) = self.exact_ident(ident!("to"))? {
                rhs = Expression::BinaryOp {
                    op: BinaryOp::To,
                    lhs: Box::new(rhs),
                    rhs: Box::new(require!(self.expression_ex(Some(Strength::In), in_ternary))),
                };
                // "step" could appear here but doesn't actually do anything.
                // In for statements it is parsed by `for_range`.
            }
        } else if prev_op.strength == Strength::Conditional {
            // This is essentially a special associativity category.
            let mut result = rhs;
            while let Some(lhs) = bits.pop() {
                // Ensure that the next thing we see is a ':' by now.
                self.expected("`:`");
                take_match!(self {
                    Token![:] |
                    Token![CloseColon] => {},
                } else return Err(self.parse_error()));
                // Read the else branch.
                let else_ = match self.expression_ex(Some(Strength::Conditional), true)? {
                    Some(else_) => else_,
                    None => {
                        self.error("missing else arm of conditional operator should be replaced with `null`")
                            .with_severity(Severity::Warning)
                            .register(self.context);
                        Expression::from(Term::Null)
                    },
                };
                // Compose the result.
                result = Expression::TernaryOp {
                    cond: Box::new(lhs),
                    if_: Box::new(result),
                    else_: Box::new(else_),
                }
            }
            return success(result);
        }

        // everything in 'ops' should be the same strength
        success(if prev_op.strength.right_binding() {
            let mut result = rhs;
            for (op, bit) in ops.into_iter().zip(bits).rev() {
                result = op.build(Box::new(bit), Box::new(result));
            }
            result
        } else {
            let mut iter = bits.into_iter();
            let mut ops_iter = ops.into_iter();
            let mut result = iter.next().unwrap();
            for (item, op) in iter.zip(&mut ops_iter) {
                result = op.build(Box::new(result), Box::new(item));
            }
            ops_iter
                .next()
                .unwrap()
                .build(Box::new(result), Box::new(rhs))
        })
    }

    // parse an Expression::Base (unary ops, term, follows)
    fn group(&mut self, in_ternary: bool) -> Status<Expression> {
        // Read prefix unary ops
        let mut unary_ops = Vec::new();
        loop {
            self.expected("operator");
            take_match!(self {
                Token![-] => unary_ops.push(Spanned::new(self.location, Follow::Unary(UnaryOp::Neg))),
                Token![!] => unary_ops.push(Spanned::new(self.location, Follow::Unary(UnaryOp::Not))),
                Token![~] => unary_ops.push(Spanned::new(self.location, Follow::Unary(UnaryOp::BitNot))),
                Token![++] => unary_ops.push(Spanned::new(self.location, Follow::Unary(UnaryOp::PreIncr))),
                Token![--] => unary_ops.push(Spanned::new(self.location, Follow::Unary(UnaryOp::PreDecr))),
                Token![&] => unary_ops.push(Spanned::new(self.location, Follow::Unary(UnaryOp::Reference))),
                Token![*] => unary_ops.push(Spanned::new(self.location, Follow::Unary(UnaryOp::Dereference))),
            } else break);
        }

        let mut belongs_to = Vec::new();
        let term = if unary_ops.is_empty() {
            leading!(self.term(&mut belongs_to))
        } else {
            require!(self.term(&mut belongs_to))
        };
        // Preserve base for `/type::var`.
        let mut typepath_base = match &term.elem {
            Term::Prefab(prefab) => Some(prefab.path.clone()),
            _ => None,
        };

        // Read postfix unary ops and field-access follows
        let mut follow = Vec::new();
        loop {
            self.expected("operator");
            take_match!(self {
                Token![++] => follow.push(Spanned::new(self.location, Follow::Unary(UnaryOp::PostIncr))),
                Token![--] => follow.push(Spanned::new(self.location, Follow::Unary(UnaryOp::PostDecr))),
            } else {
                match self.follow(&mut belongs_to, &mut typepath_base, in_ternary)? {
                    Some(f) => follow.push(f),
                    None => break,
                }
            });
        }

        // Add prefix unary operators to the follows in reverse order
        follow.extend(unary_ops.into_iter().rev());

        // This has the effect of stripping unnecessary parentheses, which
        // simplifies later logic.
        /*if unary_ops.is_empty() && follow.is_empty() {
            if let Term::Expr(expr) = term.elem {
                return success(*expr);
            }
        }*/

        success(Expression::Base {
            term: Box::new(term),
            follow: follow.into_boxed_slice(),
        })
    }

    fn term(&mut self, belongs_to: &mut Vec<Ident>) -> Status<Spanned<Term>> {
        let start = self.updated_location();
        // We look for a lot of different words here, so just explain the categories.
        self.expected("literal");
        self.expected("variable");
        self.expected("proc call");
        let term = take_match!(self {
            // term :: 'new' (prefab | (ident field*))? arglist?
            Token::Ident(i, _) if *i == ident!("new") => {
                // It's not entirely clear what is supposed to be valid here.
                // Some things definitely are:
                //   * new()
                //   * new /obj()
                //   * new /obj{name = "foo"}()
                //   * new .relative/path()
                //   * new various.field.accesses()
                // But some things definitely aren't:
                //   * new some_proc()() - first parens belong to the 'new'
                //   * new /path[0]() - DM gives "expected expression"
                //   * new 2 + 2() - DM gives "expected end of statement"
                // The following is what seems a reasonable approximation.

                // Try to read an ident or path, then read the arguments.
                if let Some(()) = self.exact(Token![.])? {
                    if let Some(ident) = self.ident()? {
                        // prefab
                        // TODO: arrange for this ident to end up in the prefab's annotation
                        Term::NewPrefab {
                            prefab: require!(self.prefab_ex(RelativePath::single(PathOp::Dot, ident))),
                            args: self.arguments(&[], &ident!("New"))?,
                        }
                    } else {
                        // bare dot
                        Term::NewMiniExpr {
                            expr: Box::new(MiniExpr {
                                ident: ident!("."),
                                fields: Default::default(),
                            }),
                            args: self.arguments(&[], &ident!("New"))?,
                        }
                    }
                } else if let Some(ident) = self.ident()? {
                    let mut fields = Vec::new();
                    let mut belongs_to = vec![ident.clone()];
                    while let Some(item) = self.field(&mut belongs_to, false)? {
                        fields.push(item);
                    }
                    Term::NewMiniExpr {
                        expr: Box::new(MiniExpr {
                            ident,
                            fields: fields.into_boxed_slice(),
                        }),
                        args: self.arguments(&[], &ident!("New"))?,
                    }
                } else if let Some(prefab) = self.prefab()? {
                    Term::NewPrefab {
                        prefab,
                        args: self.arguments(&[], &ident!("New"))?,
                    }
                } else {
                    Term::NewImplicit {
                        args: self.arguments(&[], &ident!("New"))?,
                    }
                }
            },

            // term :: 'list' list_lit
            // TODO: list arguments are actually subtly different, but
            // we're going to pretend they're not to make code simpler, and
            // anyone relying on the difference needs to fix their garbage
            Token::Ident(i, _) if *i == ident!("list") => match self.arguments(&[], &ident!("list"))? {
                Some(args) => Term::List(args),
                None => {
                    belongs_to.push(i.clone());
                    self.annotate(start, || Annotation::UnscopedVar(i.clone()));
                    Term::Ident(i)
                },
            },

            Token::Ident(i, _) if *i == ident!("alist") => match self.arguments(&[], &ident!("alist"))? {
                Some(args) => Term::Alist(args),
                None => {
                    belongs_to.push(i.clone());
                    self.annotate(start, || Annotation::UnscopedVar(i.clone()));
                    Term::Ident(i)
                },
            },

            // term :: 'call' arglist arglist
            Token::Ident(i, _) if *i == ident!("call") => Term::DynamicCall(
                require!(self.arguments(&[], &ident!("call"))),
                require!(self.arguments(&[], &ident!("call*"))),
            ),

            // term :: 'call_ext' ([library,] function) arglist
            Token::Ident(i, _) if *i == ident!("call_ext") => {
                require!(self.exact(Token!['(']));
                let first = require!(self.expression());
                let second = if self.exact(Token![,])?.is_some() {
                    Some(require!(self.expression()))
                } else {
                    None
                };
                require!(self.exact(Token![')']));

                let args = require!(self.arguments(&[], &ident!("call_ext*")));
                match second {
                    // call_ext(library, function)(...)
                    Some(function) => Term::ExternalCall {
                        library: Some(Box::new(first)),
                        function: Box::new(function),
                        args,
                    },
                    // call_ext(loaded_func)(...)
                    None => Term::ExternalCall {
                        library: None,
                        function: Box::new(first),
                        args,
                    }
                }
            },

            // term :: 'input' arglist input_specifier
            Token::Ident(i, _) if *i == ident!("input") => match self.arguments(&[], &ident!("input"))? {
                Some(args) => {
                    let (input_type, in_list) = require!(self.input_specifier());
                    Term::Input {
                        args,
                        input_type,
                        in_list: in_list.map(Box::new),
                    }
                },
                None => {
                    belongs_to.push(i.clone());
                    self.annotate(start, || Annotation::UnscopedVar(i.clone()));
                    Term::Ident(i)
                },
            },

            // term :: 'locate' arglist ('in' expression)?
            Token::Ident(i, _) if *i == ident!("locate") => match self.arguments(&[], &ident!("locate"))? {
                Some(args) => {
                    // warn against this mistake
                    if let Some(&Expression::BinaryOp { op: BinaryOp::In, .. } ) = args.first() {
                        self.error("bad `locate(X in Y)`, should be `locate(X) in Y`")
                            .with_severity(Severity::Warning)
                            .register(self.context);
                    }

                    // read "in" clause
                    let in_list = if let Some(()) = self.exact(Token![in])? {
                        if args.len() > 1 {
                            DMError::new(start, "bad `locate(x, y, z) in`")
                                .with_severity(Severity::Warning)
                                .register(self.context);
                        }
                        Some(Box::new(require!(self.expression())))
                    } else {
                        None
                    };
                    Term::Locate { args, in_list }
                },
                None => {
                    belongs_to.push(i.clone());
                    self.annotate(start, || Annotation::UnscopedVar(i.clone()));
                    Term::Ident(i)
                },
            },

            // term :: 'pick' pick_arglist
            Token::Ident(i, _) if *i == ident!("pick") => match self.pick_arguments()? {
                Some(args) => Term::Pick(args),
                None => {
                    belongs_to.push(i.clone());
                    self.annotate(start, || Annotation::UnscopedVar(i.clone()));
                    Term::Ident(i)
                },
            },

            Token::Ident(i, _) if *i == ident!("null") => Term::Null,

            // term :: 'as' '(' input_type ')'
            Token::Ident(i, _) if *i == ident!("as") => {
                require!(self.exact(Token!['(']));
                let input_type = self.input_type()?.unwrap_or_else(InputType::empty);
                require!(self.exact(Token![')']));
                Term::As(input_type)
            },
            // term :: __PROC__
            Token::Ident(i, _) if *i == ident!("__PROC__") => {
                // We cannot replace with the proc path yet, you don't need one it's fine
                Term::__PROC__
            },

            // term :: __TYPE__
            Token::Ident(i, _) if *i == ident!("__TYPE__") => {
                // We cannot replace with the typepath yet, so we'll hand back a term we can parse later
                Term::__TYPE__
            },

            // term :: __IMPLIED_TYPE__
            Token::Ident(i, _) if *i == ident!("__IMPLIED_TYPE__") => {
                // We cannot replace with the typepath yet, so we'll hand back a term we can parse later
                Term::__IMPLIED_TYPE__
            },

            // term :: ident arglist | ident
            Token::Ident(i, _) => {
                let first_token = self.updated_location();
                match self.arguments(&[], &i)? {
                    Some(args) => {
                        self.annotate_precise(start..first_token, || Annotation::UnscopedCall(i.clone()));
                        Term::Call(i, args)
                    },
                    None => {
                        belongs_to.push(i.clone());
                        self.annotate(start, || Annotation::UnscopedVar(i.clone()));
                        Term::Ident(i)
                    },
                }
            },

            // term :: '..' arglist
            Token![..] => {
                self.annotate(start, || Annotation::ParentCall);
                Term::ParentCall(require!(self.arguments(&[], &ident!(".."))))
            },

            // term :: '.'
            Token![.] => {
                let mut dot_loc = self.location;
                if let Some(ident) = self.ident()? {
                    // prefab
                    // TODO: arrange for this ident to end up in the prefab's annotation
                    Term::Prefab(require!(self.prefab_ex(RelativePath::single(PathOp::Dot, ident))))
                } else if let Some(args) = self.arguments(&[], &ident!("."))? {
                    // .() call
                    Term::SelfCall(args)
                } else {
                    // bare dot
                    dot_loc.column += 1;
                    self.annotate_precise(dot_loc..dot_loc, || {
                        Annotation::IncompleteTypePath(Default::default(), PathOp::Dot)
                    });
                    self.annotate(start, || Annotation::ReturnVal);
                    Term::Ident(ident!("."))
                }
            },
            Token![::] => {
                if let Some(ident) = self.ident()? {
                    if let Some(args) = self.arguments(&[], &ident!("::"))? {
                        Term::GlobalCall(ident, args)
                    } else {
                        Term::GlobalIdent(ident)
                    }
                } else {
                    // Go away
                    return Err(self.parse_error());
                }
            },

            // term :: str_lit | num_lit
            // Store raw strings in the same escaped representation as normal
            // strings: `@"a\b"` becomes `"a\\b"`.
            Token::String(val, StringKind::Raw) => Term::String(escape_raw(&val).into()),
            Token::String(val, _) => Term::String(val),
            Token::Resource(val) => {
                self.annotate_precise(start..start.add_columns(2 + val.len() as u16), || Annotation::Resource((*val).into()));
                Term::Resource(val.into())
            },
            Token::Int(val) => Term::Int(val),
            Token::Float(val) => Term::Float(val),

            // term :: '(' expression ')'
            Token!['('] => {
                if let Some(()) = self.exact(Token![')'])? {
                    self.error("`()` should be replaced with `null`")
                        .with_severity(Severity::Warning)
                        .register(self.context);
                    Term::Null
                } else {
                    let expr = require!(self.expression());
                    require!(self.exact(Token![')']));
                    Term::Expr(Box::new(expr))
                }
            },

            Token::InterpStringBegin(begin) => {
                let mut parts = Vec::new();
                loop {
                    let expr = self.expression()?;
                    self.expected("`]`");
                    take_match!(self {
                        Token::InterpStringPart(part) => {
                            parts.push((expr, part));
                        },
                        Token::InterpStringEnd(end) => {
                            parts.push((expr, end));
                            break;
                        },
                    } else return Err(self.parse_error()));
                }
                Term::InterpString(begin, parts.into())
            },
        } else match self.peek() {
            // term :: prefab
            Token![/] |
            Token![CloseColon] => {
                Term::Prefab(require!(self.prefab()))
            },
            _ => return try_another(),
        });
        success(Spanned::new(start, term))
    }

    fn list_access(&mut self, belongs_to: &mut Vec<Ident>) -> Status<Spanned<Follow>> {
        let first_location = self.updated_location();

        // follow :: ('[' | '?[') expression ']'
        self.expected("field access");
        let kind = take_match!(self {
            Token!['['] => ListAccessKind::Normal,
            Token![?'['] => ListAccessKind::Safe,
        } else return try_another());

        belongs_to.clear();
        let expr = require!(self.expression());
        require!(self.exact(Token![']']));
        success(Spanned::new(
            first_location,
            Follow::Index(kind, Box::new(expr)),
        ))
    }

    fn follow(
        &mut self,
        belongs_to: &mut Vec<Ident>,
        typepath_base: &mut Option<RelativePath>,
        in_ternary: bool,
    ) -> Status<Spanned<Follow>> {
        let first_location = self.updated_location();

        if let Some(follow) = self.list_access(belongs_to)? {
            *typepath_base = None;
            return success(follow);
        }

        // follow :: '.' ident arglist?
        self.expected("field access");
        let kind = take_match!(self {
            // TODO: only apply these rules if there is no whitespace around the punctuation
            Token![.] => PropertyAccessKind::Dot,
            Token![CloseColon] if !belongs_to.is_empty() || !in_ternary => PropertyAccessKind::Colon,
            Token![?.] => PropertyAccessKind::SafeDot,
            Token![?:] => PropertyAccessKind::SafeColon,
            Token![::] => PropertyAccessKind::Scope,
        } else return try_another());

        let mut index_op_loc = self.location;
        let start = self.updated_location();
        let ident = match self.ident()? {
            Some(ident) => ident,
            None => {
                index_op_loc.column += kind.name().len() as u16;
                self.annotate_precise(index_op_loc..index_op_loc, || {
                    Annotation::ScopedMissingIdent(belongs_to.clone())
                });
                // register the parse error, but keep going
                self.context.register_error(self.parse_error());
                Ident::default()
            },
        };
        let end = self.updated_location();

        let follow = match self.arguments(belongs_to, &ident)? {
            Some(args) => {
                *typepath_base = None;
                if !belongs_to.is_empty() {
                    let past = std::mem::take(belongs_to);
                    self.annotate_precise(start..end, || {
                        Annotation::ScopedCall(past, ident.clone())
                    });
                }
                match kind {
                    PropertyAccessKind::Scope => Follow::ProcReference(ident),
                    _ => Follow::Call(kind, ident, args),
                }
            },
            None => {
                if !belongs_to.is_empty() {
                    self.annotate_precise(start..end, || {
                        Annotation::ScopedVar(belongs_to.clone(), ident.clone())
                    });
                    belongs_to.push(ident.clone());
                    *typepath_base = None;
                } else if let Some(typepath) = typepath_base.take()
                    && kind == PropertyAccessKind::Scope
                {
                    self.annotate_precise(start..end, || {
                        Annotation::TypePathVar(typepath, ident.clone())
                    });
                }
                match kind {
                    PropertyAccessKind::Scope => Follow::StaticField(ident),
                    _ => Follow::Field(kind, ident),
                }
            },
        };
        success(Spanned::new(first_location, follow))
    }

    // TODO: somehow fix the fact that this is basically copy-pasted from
    // follow() above.
    fn field(&mut self, belongs_to: &mut Vec<Ident>, in_ternary: bool) -> Status<Field> {
        self.expected("field access");
        let kind = take_match!(self {
            // follow :: '.' ident
            // TODO: only apply these rules if there is no whitespace around the punctuation
            Token![.] => PropertyAccessKind::Dot,
            Token![CloseColon] if !belongs_to.is_empty() || !in_ternary => PropertyAccessKind::Colon,
            Token![?.] => PropertyAccessKind::SafeDot,
            Token![?:] => PropertyAccessKind::SafeColon,
        } else return try_another());

        let mut index_op_loc = self.location;
        let start = self.updated_location();
        let ident = match self.ident()? {
            Some(ident) => ident,
            None => {
                index_op_loc.column += kind.name().len() as u16;
                self.annotate_precise(index_op_loc..index_op_loc, || {
                    Annotation::ScopedMissingIdent(belongs_to.clone())
                });
                // register the parse error, but keep going
                self.context.register_error(self.parse_error());
                Ident::default()
            },
        };
        let end = self.updated_location();

        if !belongs_to.is_empty() {
            self.annotate_precise(start..end, || {
                Annotation::ScopedVar(belongs_to.clone(), ident.clone())
            });
            belongs_to.push(ident.clone());
        }
        success(Field { kind, ident })
    }

    /// a parenthesized, comma-separated list of expressions
    fn arguments(&mut self, parents: &[Ident], proc: &Ident) -> Status<Box<[Expression]>> {
        leading!(self.exact(Token!['(']));
        let start = self.location;

        let mut arguments = Vec::new();
        // An empty argument, such as in `f(a, , b)`, is `null`.
        let mut comma_legal = false;
        // Break out of the loop on error rather than returning, so the
        // arguments annotation below is recorded even when an argument
        // fails to parse.
        let result: Status<()> = loop {
            match self.exact(Token![')']) {
                Ok(Some(())) => break SUCCESS,
                Ok(None) => {},
                Err(e) => break Err(e),
            }
            match self.exact(Token![,]) {
                Ok(Some(())) => {
                    if comma_legal {
                        comma_legal = false;
                    } else {
                        arguments.push(Expression::from(Term::Null));
                    }
                    continue;
                },
                Ok(None) => {},
                Err(e) => break Err(e),
            }
            if comma_legal {
                break Err(self.parse_error());
            }
            let arg_start = self.location;
            let result = self.expression();
            self.annotate(arg_start, || Annotation::ProcArgument(arguments.len()));
            match self.require(result) {
                Ok(expr) => {
                    arguments.push(expr);
                    comma_legal = true;
                },
                Err(e) => break Err(e),
            }
        };
        let end = self.location; // location of the closing parenthesis
        self.annotate_precise(start..end, || {
            Annotation::ProcArguments(parents.to_owned(), proc.clone(), arguments.len())
        });
        match result {
            Ok(Some(_)) => success(arguments.into()),
            Ok(None) => Ok(None),
            Err(e) => Err(e),
        }
    }

    fn pick_arguments(&mut self) -> Status<Box<PickArgs>> {
        leading!(self.exact(Token!['(']));
        success(
            require!(self.separated(Token![,], Token![')'], None, |this| {
                let expr = leading!(this.expression());
                if let Some(()) = this.exact(Token![;])? {
                    success((Some(expr), require!(this.expression())))
                } else {
                    success((None, expr))
                }
            }))
            .into(),
        )
    }

    fn separated<R: Clone, F: FnMut(&mut Self) -> Status<R>>(
        &mut self,
        sep: Token,
        terminator: Token,
        allow_empty: Option<R>,
        mut f: F,
    ) -> Status<Vec<R>> {
        let mut comma_legal = false;
        let mut elems = Vec::new();
        loop {
            if let Some(()) = self.exact(&terminator)? {
                return success(elems);
            } else if let Some(()) = self.exact(&sep)? {
                if comma_legal {
                    comma_legal = false;
                } else if let Some(empty) = allow_empty.clone() {
                    elems.push(empty);
                } else {
                    return Err(self.parse_error());
                }
            } else if !comma_legal {
                let v = f(self);
                elems.push(self.require(v)?);
                comma_legal = true;
            } else {
                return Err(self.parse_error());
            }
        }
    }

    // ------------------------------------------------------------------------
    // Procs

    fn read_any_tt(&mut self, target: &mut Vec<LocatedToken>) -> Status<()> {
        // read a single arbitrary "token tree", either a group or a single token
        if self.peek() == &Token::Eof {
            return try_another();
        }
        let start = self.take();
        let kind = TTKind::from_token(&start);
        target.push(LocatedToken::new(self.location(), start));
        let Some(kind) = kind else { return SUCCESS };
        let location = self.location;
        loop {
            self.expected(kind.end());
            if kind.is_end(self.peek()) {
                target.push(LocatedToken::new(self.location(), self.take()));
                return SUCCESS;
            } else {
                self.skipping_location = Some(location);
                require!(self.read_any_tt(target));
                self.skipping_location = None;
            }
        }
    }
}

fn reconstruct_path(
    node: &str,
    proc_deets: Option<ProcDeclBuilder>,
    var_type: Option<&VarTypeBuilder>,
    last: &str,
) -> Vec<Ident> {
    let mut result: Vec<Ident> = Vec::new();
    for entry in node.split('/').skip(1) {
        result.push(Ident::from_nonstatic(entry));
    }
    if let Some(deets) = proc_deets {
        result.push(deets.kind.into());
        result.extend(deets.flags.iter_idents());
    }
    if let Some(var) = var_type {
        result.extend(var.flags.iter_idents());
        result.extend(var.type_path.iter().cloned());
    }
    if !last.is_empty() {
        result.push(Ident::from_nonstatic(last));
    }
    result
}

/// Escapes raw contents for the AST's normal-string representation.
fn escape_raw(text: &str) -> String {
    let mut out = String::with_capacity(text.len());
    for ch in text.chars() {
        if matches!(ch, '\\' | '"' | '[') {
            out.push('\\');
        }
        out.push(ch);
    }
    out
}
