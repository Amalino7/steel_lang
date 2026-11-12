//! Error recovery: where to restart after a bad construct, and which enclosing construct owns a closer.
//!
//! Most parsers just return `Err`. The recovery points ([`Parser::sequence`], `comma_items`, the import header) report
//! it and [`Parser::sync`] to a place where parsing can resume. An error is always pushed before skipping.
//!
//! Ownership is tracked in the [`Boundary`]: a construct puts the tokens it will consume on it while parsing its
//! inside ([`Parser::awaiting`], or the delimiter guard in `lists.rs`). Recovery never skips past a token on the
//! boundary, and a closer that is not on it belongs to nobody and is junk.

use crate::parser::expressions::STMT_LIKE_EXPR_FIRST;
use crate::parser::token_set::{TokenSet, tokens};
use crate::parser::{Parser, TokT};
use std::mem;
use std::ops::{Deref, DerefMut};

/// Tokens that start a declaration.
const DECL_KEYWORDS: TokenSet = tokens![
    Struct, Enum, Impl, Interface, Extern, Public, Import, Let, Func,
];

pub(super) const STMT_KEYWORDS: TokenSet = DECL_KEYWORDS.with(TokT::While);

/// Restart points only as the first token of a line, since mid-line they are often part of the code being skipped
/// (`let x = if …`). `func` is one of them because it also starts a function type (`let f: func(…)`).
pub(super) const RESTART_AT_LINE_START: TokenSet = STMT_LIKE_EXPR_FIRST.with(TokT::Func);

/// Tokens that never occur directly inside `( )`, `[ ]` or `${ }`, so meeting one there means the bracket is unclosed.
/// Lists and recovery stop at them, so that `f(a, b⏎let x = 1;` doesn't swallow the rest of the file.
pub(super) const RESTART_ANYWHERE: TokenSet =
    STMT_KEYWORDS.with(TokT::Semicolon).without(TokT::Func);

/// [`RESTART_ANYWHERE`] without `;`, for places where a `;` is likely a typo (`match` arms).
pub(super) const RESTART_ANYWHERE_NO_SEMI: TokenSet = RESTART_ANYWHERE.without(TokT::Semicolon);

/// Declarations that only occur at the top level. In an `impl` or `interface` body one means its `}` is missing.
pub(super) const TOP_LEVEL_ONLY: TokenSet = tokens![Struct, Enum, Impl, Interface, Import];

/// What the enclosing constructs wait for. Saved and restored as a whole by [`BoundaryGuard`].
#[derive(Debug, Clone, Copy)]
pub(super) struct Boundary {
    /// Tokens an enclosing construct will consume: closers, and tokens that follow it (an `if` condition's `{`).
    pub(super) awaited: TokenSet,
    /// Line of the innermost `{` whose `}` is awaited, for `at_mistyped_brace` (in `lists.rs`).
    pub(super) brace_line: Option<u32>,
}

impl Boundary {
    /// Only EOF, which ends every construct.
    pub(super) const INITIAL: Boundary = Boundary {
        awaited: TokenSet::single(TokT::Eof),
        brace_line: None,
    };
}

/// A temporary change to the boundary, undone on drop (so also on `?`). Derefs to the parser, so parse through it:
/// `self.awaiting(TokT::LeftBrace).expression()?`.
pub(super) struct BoundaryGuard<'p, 'src> {
    parser: &'p mut Parser<'src>,
    saved: Boundary,
}

impl<'src> Deref for BoundaryGuard<'_, 'src> {
    type Target = Parser<'src>;

    fn deref(&self) -> &Parser<'src> {
        self.parser
    }
}

impl DerefMut for BoundaryGuard<'_, '_> {
    fn deref_mut(&mut self) -> &mut Self::Target {
        self.parser
    }
}

impl Drop for BoundaryGuard<'_, '_> {
    fn drop(&mut self) {
        self.parser.boundary = self.saved;
    }
}

impl<'src> Parser<'src> {
    /// Adds `tokens` to the boundary: what an enclosing construct will consume after this one (an `if` condition's `{`).
    /// A delimiter's own closer is added by `lists.rs`.
    pub(super) fn awaiting(&mut self, tokens: impl Into<TokenSet>) -> BoundaryGuard<'_, 'src> {
        let saved = self.boundary;
        self.boundary.awaited = saved.awaited.union(tokens.into());
        BoundaryGuard {
            parser: self,
            saved,
        }
    }

    /// Replaces the boundary instead of extending it, for a construct nothing outside can end. Used for `${…}`: the
    /// scanner guarantees it closes with its own `}`, so a `)` inside it is junk even if a call is open around the string.
    pub(super) fn isolated(&mut self, tokens: impl Into<TokenSet>) -> BoundaryGuard<'_, 'src> {
        let fresh = Boundary {
            awaited: Boundary::INITIAL.awaited.union(tokens.into()),
            brace_line: None,
        };
        let saved = mem::replace(&mut self.boundary, fresh);
        BoundaryGuard {
            parser: self,
            saved,
        }
    }

    pub(super) fn at_awaited(&self) -> bool {
        self.check_any(self.boundary.awaited)
    }

    /// A [`RESTART_AT_LINE_START`] token at the start of a line.
    pub(super) fn at_line_restart(&self) -> bool {
        self.at_line_start() && self.check_any(RESTART_AT_LINE_START)
    }

    /// Skips to a restart point of `policy`, a token on the boundary, or EOF, then consumes the policy's separator if
    /// there. Nothing stops the skip inside a `{ }` or `${ }` that it entered itself (see [`SkipNesting`]).
    pub(super) fn sync(&mut self, policy: RecoveryPolicy) {
        let mut nesting = SkipNesting::default();
        while !self.at_eof() {
            let stop = || {
                policy.separator.is_some_and(|t| self.check(t))
                    || self.check_any(policy.anywhere)
                    || (self.at_line_start() && self.check_any(policy.at_line_start))
                    || self.at_awaited()
            };
            if nesting.is_outside() && stop() {
                break;
            }
            nesting.step(self.current.kind);
            self.advance();
        }
        if let Some(separator) = policy.separator {
            self.try_consume(separator);
        }
    }
}

/// The restart points of [`Parser::sync`], besides the boundary.
#[derive(Debug, Clone, Copy)]
pub(super) struct RecoveryPolicy {
    /// Ends the failed item; consumed.
    separator: Option<TokT>,
    anywhere: TokenSet,
    at_line_start: TokenSet,
}

impl RecoveryPolicy {
    pub const fn new(separator: Option<TokT>, anywhere: TokenSet, at_line_start: TokenSet) -> Self {
        Self {
            separator,
            anywhere,
            at_line_start,
        }
    }

    /// Whether every token this policy stops at (besides its consumed separator) starts an item of the sequence or ends
    /// it. Otherwise `sync` can stop where the sequence makes no progress: the next item fails on the same token and
    /// `sync` stays put again. [`SequenceSpec::new`](crate::parser::lists::SequenceSpec::new) asserts it at compile time.
    pub const fn fits(self, item_first: TokenSet, ends_at: TokenSet) -> bool {
        let stops = self.anywhere.union(self.at_line_start);
        let stops = match self.separator {
            Some(separator) => stops.without(separator),
            None => stops,
        };
        stops.is_subset(item_first.union(ends_at))
    }

    /// No restart points of its own: only the boundary stops it. For `${…}`, whose end is always found, so stopping
    /// earlier would leave the cursor inside the string.
    pub const BOUNDARY: RecoveryPolicy =
        RecoveryPolicy::new(None, TokenSet::EMPTY, TokenSet::EMPTY);

    /// Top level, blocks and the import header.
    pub const STMT: RecoveryPolicy = RecoveryPolicy {
        separator: Some(TokT::Semicolon),
        anywhere: RESTART_ANYWHERE,
        at_line_start: RESTART_AT_LINE_START,
    };
    /// Lists, after a failed item or junk before the closer. The `,` and the closer are on the boundary: `comma_items`
    /// adds the `,` around each item, `expect_closer` the closer.
    pub const LIST: RecoveryPolicy = RecoveryPolicy {
        separator: None,
        anywhere: RESTART_ANYWHERE,
        at_line_start: RESTART_AT_LINE_START,
    };
    /// `impl` and `interface` bodies: the next member, or a [`TOP_LEVEL_ONLY`] declaration, which ends the body.
    /// `func` only counts at a line start, as it may be part of a type.
    pub const MEMBER: RecoveryPolicy = RecoveryPolicy {
        separator: Some(TokT::Semicolon),
        anywhere: TOP_LEVEL_ONLY.union(tokens![Extern, Public]),
        at_line_start: tokens![Func],
    };
}

pub(super) const CLOSERS: TokenSet =
    tokens![RightParen, RightBracket, RightBrace, StringMid, StringTail];

/// The `{ }` and `${ }` a skip has entered. `(` and `[` aren't tracked because a skip starts in broken code where they
/// are unreliable, and `<` and `|` are also operators. Braces are tracked so a skip doesn't leave or split a block.
#[derive(Default)]
struct SkipNesting {
    braces: u32,
}

impl SkipNesting {
    fn is_outside(&self) -> bool {
        self.braces == 0
    }

    /// An unmatched closer is junk and changes nothing. `StringMid` closes one `${` and opens the next, so it's neutral.
    fn step(&mut self, kind: TokT) {
        match kind {
            TokT::LeftBrace => self.braces += 1,
            TokT::RightBrace => self.braces = self.braces.saturating_sub(1),
            TokT::StringHead => self.braces += 1,
            TokT::StringTail => self.braces = self.braces.saturating_sub(1),
            _ => {}
        }
    }
}
