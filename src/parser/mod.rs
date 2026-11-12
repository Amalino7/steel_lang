//! Recursive-descent parser: tokens -> untyped AST (`ast.rs`).
//!
//! Runs after the scanner, per file, and feeds the resolver (imports) and the typechecker (body). This file owns the
//! token cursor; `lists.rs` and `recovery.rs` hold the shared list and recovery helpers, and the remaining files parse
//! one area of the grammar each.
//!
//! Conventions every sub-parser follows:
//! - A parser is called with `current` on its own first token and consumes it itself (`advance_kind` when the caller
//!   dispatched on it). Dispatchers `match` on `current` without consuming.
//! - On an error, return `Err` and let a recovery point handle it (see `recovery.rs`). Don't skip tokens locally.
//!   If parsing can simply continue, [`Parser::emit`] the error instead.
//! - Errors enter the error list only through [`Parser::emit`] (or [`Parser::report`]), always before skipping.
//! - Lexer error tokens never reach the grammar: `scan_next` reports and drops them.

pub mod ast;
mod control_flow;
mod declarations;
pub mod error;
mod expressions;
mod imports;
mod lists;
mod literals;
mod patterns;
pub mod printer;
mod recovery;
mod statements;
mod strings;
mod types;

use crate::parser::error::{Expected, Found, ParseError, ParseErrorKind};
use crate::parser::recovery::Boundary;
use crate::parser::statements::STATEMENTS;
use crate::parser::token_set::TokenSet;
use crate::scanner::TokenType as TokT;
use crate::scanner::{Scanner, Span, Token};
use ast::{Ident, ParsedFile};
use std::cell::Cell;
use std::mem;

pub(crate) type PResult<T> = Result<T, ParseError>;

/// `check`s allowed without an `advance` in between before the parser is assumed to loop forever.
const FUEL: u32 = 100_000;

pub struct Parser<'src> {
    scanner: Scanner<'src>,
    previous: Token<'src>,
    current: Token<'src>,
    next: Token<'src>,
    errors: Vec<ParseError>,
    /// Tokens consumed so far. Recovery points compare it before and after an item to guarantee progress.
    pos: u32,
    /// Start of the first unterminated string or comment. It runs to EOF, so every parse error after it is noise from open constructs.
    unterminated_at: Option<usize>,
    /// What the constructs being parsed are waiting for; see `recovery.rs`.
    boundary: Boundary,
    /// Debug-only loop detector: `check`s since the last `advance`.
    fuel_burned: Cell<u32>,
}

impl<'src> Parser<'src> {
    // --- Entry ---

    pub fn new(scanner: Scanner<'src>) -> Self {
        let placeholder = Token::new(TokT::Eof, Span::default(), "");
        let mut parser = Parser {
            scanner,
            previous: placeholder,
            current: placeholder,
            next: placeholder,
            errors: Vec::new(),
            pos: 0,
            unterminated_at: None,
            boundary: Boundary::INITIAL,
            fuel_burned: Cell::new(0),
        };
        parser.current = parser.scan_next();
        parser.previous = parser.current;
        parser.next = parser.scan_next();
        parser
    }

    pub fn parse(&mut self) -> Result<ParsedFile<'src>, Vec<ParseError>> {
        let imports = self.parse_imports();
        let stmts = self.sequence(STATEMENTS, |p| p.top_level_item());
        let errors = error::finalize(mem::take(&mut self.errors), self.unterminated_at);
        if !errors.is_empty() {
            Err(errors)
        } else {
            Ok(ParsedFile { imports, stmts })
        }
    }

    // --- Lookahead ---

    #[must_use]
    fn check(&self, k: TokT) -> bool {
        self.burn_fuel();
        self.current.kind == k
    }

    #[must_use]
    fn check_any(&self, ks: impl Into<TokenSet>) -> bool {
        self.burn_fuel();
        ks.into().contains(self.current.kind)
    }

    #[must_use]
    fn check_next(&self, k: TokT) -> bool {
        self.next.kind == k
    }

    #[must_use]
    fn check_next_any(&self, ks: impl Into<TokenSet>) -> bool {
        ks.into().contains(self.next.kind)
    }

    #[must_use]
    fn at_eof(&self) -> bool {
        self.check(TokT::Eof)
    }

    /// The current token is the first one on its line.
    #[must_use]
    fn at_line_start(&self) -> bool {
        self.current.start_line() > self.previous.span.line
    }

    // --- Consuming ---

    /// Consumes the current token and returns it.
    /// At EOF it avoids burning fuel.
    fn advance(&mut self) -> Token<'src> {
        if self.at_eof() {
            return self.current;
        }
        let next = self.scan_next();
        let current = mem::replace(&mut self.next, next);
        self.shift(self.current, current)
    }

    /// Advances over a token the caller has already checked. A different kind is a parser bug.
    fn advance_kind(&mut self, k: TokT) -> Token<'src> {
        debug_assert_eq!(
            self.current.kind, k,
            "parser dispatched on the wrong token: {:?}",
            self.current
        );
        self.advance()
    }

    /// Consumes the current token if it is `kind`.
    fn try_consume(&mut self, kind: TokT) -> bool {
        if self.check(kind) {
            self.advance();
            true
        } else {
            false
        }
    }

    /// Consumes the current token if it is in `kinds`.
    fn try_consume_any(&mut self, kinds: impl Into<TokenSet>) -> bool {
        if self.check_any(kinds) {
            self.advance();
            true
        } else {
            false
        }
    }

    /// Consumes an identifier if there is one.
    fn try_ident(&mut self) -> Option<Ident<'src>> {
        self.check(TokT::Identifier).then(|| self.advance_ident())
    }

    /// Advances over an identifier the caller has already checked.
    fn advance_ident(&mut self) -> Ident<'src> {
        let token = self.advance_kind(TokT::Identifier);
        Ident {
            name: token.lexeme,
            span: token.span,
        }
    }

    /// Consumes the first character of the current token as a `first` token and leaves the rest as the current
    /// token, of kind `rest`. For a closer the scanner glued to what follows it (see `lists::glued_rest`).
    fn split_current(&mut self, first: TokT, rest: TokT) -> Token<'src> {
        let token = self.current;
        let mid = token.span.start + 1;
        let head = Token::new(
            first,
            Span {
                end: mid,
                ..token.span
            },
            &token.lexeme[..1],
        );
        let tail = Token::new(
            rest,
            Span {
                start: mid,
                ..token.span
            },
            &token.lexeme[1..],
        );
        self.shift(head, tail)
    }

    // --- Expecting ---

    /// `after` names what precedes `kind`, for "expected `kind` after <after>".
    fn expect(&mut self, kind: TokT, after: &'static str) -> PResult<Token<'src>> {
        if self.check(kind) {
            Ok(self.advance())
        } else {
            Err(self.err_missing(kind, after))
        }
    }

    fn expect_ident(&mut self, after: &'static str) -> PResult<Ident<'src>> {
        if self.check(TokT::Identifier) {
            Ok(self.advance_ident())
        } else {
            Err(self.err_name(after))
        }
    }

    /// A missing `;` at EOF or before a new line is reported but returns `Ok`, so the statement is kept. Elsewhere it
    /// returns `Err`.
    fn expect_semi(&mut self, after: &'static str) -> PResult<()> {
        if self.try_consume(TokT::Semicolon) {
            return Ok(());
        }
        let err = self.err_missing(TokT::Semicolon, after);
        if self.at_eof() || self.at_line_start() {
            self.emit(err);
            Ok(())
        } else {
            Err(err)
        }
    }

    // --- Errors ---

    /// Records a reported error. The only way an error enters `errors`.
    fn emit(&mut self, error: ParseError) {
        self.errors.push(error);
    }

    /// Reports a specific parser error `kind` at `span`.
    fn report(&mut self, kind: ParseErrorKind, span: Span) {
        self.emit(ParseError::new(kind, span));
    }

    /// The token `expected` (a name for `Identifier`) is missing after `after`. Reported where it belongs: at the
    /// current token, or just after the previous token when the current one starts a new line.
    fn err_missing(&self, expected: TokT, after: &'static str) -> ParseError {
        let expected = match expected {
            TokT::Identifier => Expected::Name,
            kind => Expected::Token(kind),
        };
        let kind = ParseErrorKind::Expected {
            expected,
            after: Some(after),
            found: self.found(),
            note: None,
        };
        ParseError::new(kind, self.expected_span())
    }

    /// The current token can't start `expected`. Reported on the current token, which is the problem itself.
    fn err_unexpected(&self, expected: Expected, after: Option<&'static str>) -> ParseError {
        let kind = ParseErrorKind::Expected {
            expected,
            after,
            found: self.found(),
            note: None,
        };
        ParseError::new(kind, self.current_error_span())
    }

    /// A name is missing after `after`. A keyword where the name belongs gets its own error.
    fn err_name(&self, after: &'static str) -> ParseError {
        if self.current.kind.is_keyword() {
            ParseError::new(
                ParseErrorKind::KeywordAsName {
                    keyword: self.current.kind,
                },
                self.current.span,
            )
        } else {
            self.err_missing(TokT::Identifier, after)
        }
    }

    fn found(&self) -> Found {
        Found {
            kind: self.current.kind,
            span: self.current_error_span(),
        }
    }

    // --- Spans ---

    /// From `start` to the end of the last consumed token. Something must have been consumed since `start`.
    fn span_from(&self, start: Span) -> Span {
        debug_assert!(
            start.start <= self.previous.span.start,
            "span_from with nothing consumed since `start`"
        );
        start.merge(self.previous.span)
    }

    fn expected_span(&self) -> Span {
        if self.at_line_start() {
            self.previous.span.point_after()
        } else {
            self.current_error_span()
        }
    }

    /// The current token's span in an error about it. A string piece after an interpolation is narrowed to the `}`
    /// it starts with, which is what the parser stopped at; the rest is string text.
    fn current_error_span(&self) -> Span {
        let token = self.current;
        match token.kind {
            TokT::StringMid | TokT::StringTail => Span {
                end: token.span.start + 1,
                line: token.start_line(),
                ..token.span
            },
            _ => token.span,
        }
    }

    // --- Cursor plumbing ---

    /// The one place the cursor moves: `consumed` becomes `previous` and `current` the current token.
    fn shift(&mut self, consumed: Token<'src>, current: Token<'src>) -> Token<'src> {
        self.fuel_burned.set(0);
        self.pos += 1;
        self.previous = consumed;
        self.current = current;
        consumed
    }

    /// The only caller that works with the scanner directly.
    /// Reports lexer errors so they are ignored by the grammar rules.
    fn scan_next(&mut self) -> Token<'src> {
        loop {
            let token = self.scanner.next_token();
            if let Some(what) = token.kind.unterminated() {
                self.unterminated_at.get_or_insert(token.span.start);
                self.report(ParseErrorKind::Unterminated(what), token.span);
            } else if token.kind == TokT::UnexpectedSymbolError {
                self.report(ParseErrorKind::InvalidCharacter, token.span);
            } else {
                return token;
            }
        }
    }

    fn burn_fuel(&self) {
        if cfg!(debug_assertions) {
            let burned = self.fuel_burned.get() + 1;
            assert!(burned < FUEL, "parser is stuck at {:?}", self.current);
            self.fuel_burned.set(burned);
        }
    }
}

#[cfg(test)]
mod tests;
mod token_set;
