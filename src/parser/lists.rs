//! Every repeating or delimited construct goes through one of four entry points, so separator, closer and recovery
//! rules exist once:
//!
//! - `open body close`: [`Parser::enclosed`]. Blocks, bodies, `[index]`: anything that isn't a list.
//! - `open (item (, item)*)? close`: [`Parser::delimited`] (opener is the current token), [`Parser::delimited_opened`]
//!   (opener already consumed), [`Parser::expect_delimited`] (opener required). They differ only in how the opener is
//!   obtained.
//! - `item (, item)*`: [`Parser::separated`]. No delimiters; ends at the boundary or at a given follow token.
//! - `item*`: [`Parser::sequence`] and [`Parser::braced_sequence`]. No separator; see [`SequenceSpec`].
//!
//! Delimited lists and `separated` share one item loop ([`Parser::comma_items`]): a trailing `,` is allowed, and a
//! forgotten `,`, a bad item or (for delimited lists) a missing closer is recovered from. Lists don't check what they
//! mean (empty payload, grouping vs tuple): the caller does that on the returned value.
//!
//! The delimiter mechanics (the boundary guard, the closer and its recovery) are private to this file, and `enclosed`
//! and `delimited_opened` are the only users: the closer must be handled after the guard has dropped.

use crate::parser::ast::Delimited;
use crate::parser::error::{Expected, ParseErrorKind};
use crate::parser::recovery::{BoundaryGuard, CLOSERS, RESTART_ANYWHERE, RecoveryPolicy};
use crate::parser::token_set::TokenSet;
use crate::parser::{PResult, Parser, TokT};
use crate::scanner::Span;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Delim {
    Paren,
    Bracket,
    Brace,
    Angle,
    Pipe,
}

impl Delim {
    pub(super) fn open(self) -> TokT {
        match self {
            Delim::Paren => TokT::LeftParen,
            Delim::Bracket => TokT::LeftBracket,
            Delim::Brace => TokT::LeftBrace,
            Delim::Angle => TokT::Less,
            Delim::Pipe => TokT::Pipe,
        }
    }

    pub(super) fn close(self) -> TokT {
        match self {
            Delim::Paren => TokT::RightParen,
            Delim::Bracket => TokT::RightBracket,
            Delim::Brace => TokT::RightBrace,
            Delim::Angle => TokT::Greater,
            Delim::Pipe => TokT::Pipe,
        }
    }
}

#[derive(Debug, Clone)]
pub(super) struct ParsedList<T> {
    pub open: Span,
    pub inner: CommaItems<T>,
    /// A zero-width point if the closer was missing (already reported).
    pub close: Span,
}

impl<T> ParsedList<T> {
    pub(super) fn span(&self) -> Span {
        self.open.merge(self.close)
    }

    pub(super) fn items(&self) -> &[T] {
        &self.inner.items
    }

    /// Use for "must not be empty" checks, so a failed item isn't reported twice.
    pub(super) fn empty_without_error(&self) -> bool {
        self.inner.empty_without_error()
    }

    pub(super) fn into_ast(self) -> Delimited<T> {
        Delimited {
            open: self.open,
            items: self.inner.items,
            close: self.close,
        }
    }
}

/// The items of a comma-separated construct, as parsed by [`Parser::comma_items`].
#[derive(Debug, Clone)]
pub(super) struct CommaItems<T> {
    pub items: Vec<T>,
    /// Only set if no item follows it. Tells `(x,)` from `(x)`.
    pub trailing_comma: bool,
    /// `items` is then incomplete: skip checks on the shape.
    pub had_bad_item: bool,
}

impl<T> CommaItems<T> {
    /// Use for "must not be empty" checks, so a failed item isn't reported twice.
    pub(super) fn empty_without_error(&self) -> bool {
        self.items.is_empty() && !self.had_bad_item
    }
}

/// Describes one kind of delimited list. Build it at the call site, next to the item parser.
#[derive(Debug, Clone, Copy)]
pub(super) struct ListSpec {
    pub delim: Delim,
    /// Singular, for messages ("argument").
    pub noun: &'static str,
    /// Must match what the item parser accepts. Used to tell a forgotten `,` from the end of the list.
    pub item_first: TokenSet,
    /// If set, a `;` followed by an item or a closer is a mistyped `,`: reported with this note, and the list goes on.
    /// Only for lists where a `;` can't end anything outside them (declaration bodies, not `f(a;`).
    pub semicolon_note: Option<&'static str>,
}

impl ListSpec {
    pub(super) const fn new(delim: Delim, noun: &'static str, item_first: TokenSet) -> Self {
        ListSpec {
            delim,
            noun,
            item_first,
            semicolon_note: None,
        }
    }

    /// See [`Self::semicolon_note`].
    pub(super) const fn semicolon_typo(self, note: &'static str) -> Self {
        ListSpec {
            semicolon_note: Some(note),
            ..self
        }
    }
}

/// Describes one kind of sequence (`item*`): what starts an item, what ends the sequence, and how to recover from a
/// failed item. Build it as a `const`: the policy is checked against the sequence at compile time.
#[derive(Debug, Clone, Copy)]
pub(super) struct SequenceSpec {
    /// Must match what the item parser accepts.
    item_first: TokenSet,
    /// Tokens besides the boundary that end the sequence: ones the container can't hold, so its closer is missing.
    ends_at: TokenSet,
    policy: RecoveryPolicy,
}

impl SequenceSpec {
    /// Fails to compile if `policy` doesn't [fit](RecoveryPolicy::fits) the sequence.
    pub(super) const fn new(
        item_first: TokenSet,
        ends_at: TokenSet,
        policy: RecoveryPolicy,
    ) -> Self {
        assert!(
            policy.fits(item_first, ends_at),
            "recovery policy doesn't fit the sequence"
        );
        SequenceSpec {
            item_first,
            ends_at,
            policy,
        }
    }
}

impl<'src> Parser<'src> {
    // --- Delimited constructs ---

    /// `open body close` for a construct that isn't a list, after the caller consumed the opener: parses `body`, then the
    /// closer with the same recovery as lists. If `body` fails, the closer is left for the recovery point to deal with.
    pub(super) fn enclosed<T>(
        &mut self,
        open: Span,
        delim: Delim,
        body: impl FnOnce(&mut Self) -> PResult<T>,
    ) -> PResult<(T, Span)> {
        let value = body(&mut self.inside(open, delim))?;
        Ok((value, self.expect_closer(open, delim)))
    }

    /// A list starting at its opener, which must be the current token. Never fails.
    pub(super) fn delimited<T>(
        &mut self,
        spec: ListSpec,
        parse_item: impl FnMut(&mut Self) -> PResult<T>,
    ) -> ParsedList<T> {
        let open = self.advance_kind(spec.delim.open()).span;
        self.delimited_opened(open, spec, parse_item)
    }

    /// Use when the opener is required but not yet checked (`func f(`, `struct S {`). Fails only if it is missing, with
    /// `after` naming what precedes it.
    pub(super) fn expect_delimited<T>(
        &mut self,
        spec: ListSpec,
        after: &'static str,
        parse_item: impl FnMut(&mut Self) -> PResult<T>,
    ) -> PResult<ParsedList<T>> {
        let open = self.expect(spec.delim.open(), after)?.span;
        Ok(self.delimited_opened(open, spec, parse_item))
    }

    /// A list whose opener (at `open`) the caller already consumed to decide what follows it (`?(`, `[` before `[:]`).
    /// Never fails.
    pub(super) fn delimited_opened<T>(
        &mut self,
        open: Span,
        spec: ListSpec,
        parse_item: impl FnMut(&mut Self) -> PResult<T>,
    ) -> ParsedList<T> {
        let list = self.inside(open, spec.delim).comma_items(
            spec.noun,
            spec.item_first,
            spec.semicolon_note,
            parse_item,
        );
        let close = self.expect_closer(open, spec.delim);

        ParsedList {
            open,
            inner: list,
            close,
        }
    }

    // --- Comma-separated items ---

    /// `item (, item)*` with no delimiters, ending at the boundary or at a token in `until` (`impl T: A, B {`). Never
    /// fails. Unlike a delimited list, an empty one is valid here and the caller decides what that means.
    pub(super) fn separated<T>(
        &mut self,
        until: impl Into<TokenSet>,
        noun: &'static str,
        item_first: TokenSet,
        parse_item: impl FnMut(&mut Self) -> PResult<T>,
    ) -> CommaItems<T> {
        self.awaiting(until)
            .comma_items(noun, item_first, None, parse_item)
    }

    /// The loop behind [`Self::delimited_opened`] and [`Self::separated`]: parses the items, leaving the end of the list
    /// (a closer, or whatever follows) to the caller. The loop alternates between two states:
    ///
    /// - Expecting an item: ends at a token that can't start one and is a list boundary
    ///   ([`Self::at_end_before_item`]). Any other token goes to `parse_item`, so that it reports what is wrong.
    /// - After an item: `,` continues. Without it, [`Self::at_end_after_item`] decides between the end of the list and
    ///   a forgotten `,`.
    ///
    /// Every iteration consumes a token or ends the loop.
    fn comma_items<T>(
        &mut self,
        noun: &'static str,
        item_first: TokenSet,
        semicolon_note: Option<&'static str>,
        mut parse_item: impl FnMut(&mut Self) -> PResult<T>,
    ) -> CommaItems<T> {
        let mut list = CommaItems {
            items: vec![],
            trailing_comma: false,
            had_bad_item: false,
        };
        loop {
            // Expecting an item. The `,` comes first: an enclosing list's `,` may be on the boundary.
            if self.skip_stray_comma(noun) {
                continue;
            }
            if !self.check_any(item_first) && self.at_end_before_item() {
                break;
            }
            list.trailing_comma = false;
            match self.comma_item(&mut parse_item) {
                Some(item) => list.items.push(item),
                None => {
                    list.had_bad_item = true;
                    if !self.check(TokT::Comma) {
                        break;
                    }
                }
            }

            // After an item.
            if self.try_consume(TokT::Comma) {
                list.trailing_comma = true;
                continue;
            }
            if let Some(note) = semicolon_note
                && self.take_semicolon_for_comma(noun, item_first, note)
            {
                list.trailing_comma = true;
                continue;
            }
            if self.at_end_after_item(item_first) {
                break;
            }
            self.report_missing_comma(noun);
        }
        list
    }

    /// One item. The `,` ends a broken item, as the closer does: it is reported and skipped up to the next restart
    /// point, and `None` is returned.
    fn comma_item<T>(&mut self, parse_item: &mut impl FnMut(&mut Self) -> PResult<T>) -> Option<T> {
        let mut p = self.awaiting(TokT::Comma);
        match parse_item(&mut p) {
            Ok(item) => Some(item),
            Err(err) => {
                p.emit(err);
                p.sync(RecoveryPolicy::LIST);
                None
            }
        }
    }

    /// `f(,)` / `f(a,,b)`: a `,` where an item should start is reported and skipped.
    fn skip_stray_comma(&mut self, noun: &'static str) -> bool {
        if !self.check(TokT::Comma) {
            return false;
        }
        self.emit(self.err_unexpected(Expected::Item(noun), None));
        self.advance();
        true
    }

    /// `struct S { a: Int; b: Int }`: a `;` followed by an item or a closer is a mistyped `,`. Returns whether it was taken.
    fn take_semicolon_for_comma(
        &mut self,
        noun: &'static str,
        item_first: TokenSet,
        note: &'static str,
    ) -> bool {
        if !(self.check(TokT::Semicolon) && self.check_next_any(item_first.union(CLOSERS))) {
            return false;
        }
        let error = self.err_unexpected(Expected::Token(TokT::Comma), Some(noun));
        self.emit(error.with_note(note));
        self.advance();
        true
    }

    fn report_missing_comma(&mut self, noun: &'static str) {
        let kind = ParseErrorKind::MissingSeparator {
            item: noun,
            found: self.found(),
        };
        self.report(kind, self.previous.span.point_after());
    }

    /// Only meaningful for tokens outside `item_first`: struct fields start with `public`, which is also in
    /// [`RESTART_ANYWHERE`].
    fn at_end_before_item(&self) -> bool {
        self.check_any(RESTART_ANYWHERE) || self.at_awaited()
    }

    /// Otherwise the token is taken as the next item with its `,` forgotten. The line-start rule covers code following an
    /// unclosed list (`foo(a, b⏎match y {`).
    fn at_end_after_item(&self, item_first: TokenSet) -> bool {
        !self.check_any(item_first) || self.at_awaited() || self.at_line_restart()
    }

    /// The current token is most likely the code after an unclosed list: something an enclosing construct awaits, a
    /// restart token, or EOF. The same stops [`RecoveryPolicy::LIST`] has.
    fn at_code_after_list(&self) -> bool {
        self.at_end_before_item() || self.at_line_restart()
    }

    // --- Sequences ---

    /// `item*` with no separator between items (statements, members, `match` arms) inside a container whose closer the
    /// caller handles. A failed item is reported and skipped according to the spec's policy.
    ///
    /// The sequence ends at EOF, or at a token outside `item_first` that is on the boundary or in `ends_at`.
    pub(super) fn sequence<T>(
        &mut self,
        spec: SequenceSpec,
        mut parse_item: impl FnMut(&mut Self) -> PResult<T>,
    ) -> Vec<T> {
        let mut items = vec![];
        while !self.at_sequence_end(spec) {
            let before = self.pos;
            match parse_item(self) {
                Ok(t) => items.push(t),
                Err(e) => {
                    self.emit(e);
                    self.sync(spec.policy);
                    // Fallback: Recovery should always either skip tokens or work with the current rule
                    if self.pos == before {
                        self.advance();
                        self.sync(spec.policy);
                    }
                }
            }
        }
        items
    }

    /// `{ item* }`, for a `{` that must be there (`after` names what precedes it). Fails only if the `{` is missing.
    /// Returns the items and the span of the whole braces.
    pub(super) fn braced_sequence<T>(
        &mut self,
        after: &'static str,
        spec: SequenceSpec,
        parse_item: impl FnMut(&mut Self) -> PResult<T>,
    ) -> PResult<(Vec<T>, Span)> {
        let open = self.expect(Delim::Brace.open(), after)?.span;
        let (items, close) =
            self.enclosed(open, Delim::Brace, |p| Ok(p.sequence(spec, parse_item)))?;
        Ok((items, open.merge(close)))
    }

    /// A token that can start an item never ends the sequence. Otherwise it ends at the boundary or at `ends_at`.
    fn at_sequence_end(&self, spec: SequenceSpec) -> bool {
        if self.check_any(spec.item_first) {
            return false;
        }
        self.at_awaited() || self.check_any(spec.ends_at)
    }

    // --- Delimiters ---

    /// Use after consuming an opener (at `open`), for parsing up to its closer.
    ///
    /// A `{ }` hides the outer follow tokens and keeps only the outer closers: an `if` condition's `{` or a list's `,`
    /// says nothing about the statements of a block nested in it (`f({ a, b })`).
    fn inside(&mut self, open: Span, delim: Delim) -> BoundaryGuard<'_, 'src> {
        let mut guard = self.awaiting(delim.close());
        if delim == Delim::Brace {
            let closers = CLOSERS.with(TokT::Eof);
            guard.boundary.awaited = guard.boundary.awaited.intersection(closers);
            guard.boundary.brace_line = Some(open.line);
        }
        guard
    }

    /// Whether the `}` found while closing a non-brace list is a typo for its closer (`[1, 3, };`) and not the end of the
    /// enclosing block: it is mid-line on the opener's line, while the block's `{` is on an earlier one.
    fn at_mistyped_brace(&self, open: Span, delim: Delim) -> bool {
        delim != Delim::Brace
            && self.check(TokT::RightBrace)
            && !self.at_line_start()
            && self.current.start_line() == open.line
            && self
                .boundary
                .brace_line
                .is_some_and(|line| line < open.line)
    }

    /// Call after the [`Self::inside`] guard has dropped, so the boundary holds only what outer
    /// constructs await. Never fails; a missing closer is reported with a label on `open`, and then:
    ///
    /// - a mistyped `}` ([`Parser::at_mistyped_brace`]) is taken as the closer;
    /// - before the code after the list ([`Self::at_code_after_list`]) nothing is consumed;
    /// - anything else, junk or a closer nobody awaits, is skipped like a bad item, up to this list's closer if it
    ///   comes first. The parent never sees it.
    ///
    /// The error is "expected the closer" in every case, even if the closer turns up after the junk: the item check
    /// already ruled out a missing `,`, and what follows may as well be part of some other construct.
    fn expect_closer(&mut self, open: Span, delim: Delim) -> Span {
        let close = delim.close();
        if self.check(close) {
            return self.advance().span;
        }
        if let Some(rest) = glued_rest(close, self.current.kind) {
            return self.split_current(close, rest).span;
        }
        let kind = ParseErrorKind::UnclosedDelimiter {
            open,
            close,
            found: self.found(),
        };
        if self.at_mistyped_brace(open, delim) {
            self.report(kind, self.current_error_span());
            return self.advance().span;
        }
        if self.at_code_after_list() {
            self.report(kind, self.expected_span());
            return self.previous.span.point_after();
        }
        // Junk after an item (`<A ** >`) or this list's closer mistyped (`f(1]`): one mistake, one error.
        self.report(kind, self.current_error_span());
        self.awaiting(close).sync(RecoveryPolicy::LIST);

        if self.check(close) {
            self.advance().span
        } else {
            self.previous.span.point_after()
        }
    }
}

/// For a closer the scanner glued to the next token (`List<number>= []` lexes `>=`): returns what remains after
/// splitting `close` off `found`. Only `>` needs it; `>>` would too if it became an operator.
fn glued_rest(close: TokT, found: TokT) -> Option<TokT> {
    match (close, found) {
        (TokT::Greater, TokT::GreaterEqual) => Some(TokT::Equal),
        _ => None,
    }
}
