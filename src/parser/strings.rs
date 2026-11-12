//! String text and interpolation: escape processing and `"a${x}b"`. The scanner splits an interpolated string into
//! pieces around the tokens of each `${ }`.

use crate::parser::ast::{Expr, ExprKind, StringPart};
use crate::parser::error::ParseErrorKind;
use crate::parser::literals::process_escapes;
use crate::parser::recovery::RecoveryPolicy;
use crate::parser::token_set::{TokenSet, tokens};
use crate::parser::{Parser, TokT};
use crate::scanner::Span;
use crate::scanner::token::Token;
use std::ops::Range;

impl<'src> Parser<'src> {
    /// From a `StringHead` through the `StringTail` that closes it, collecting literal parts and `${expr}`
    /// segments: `"a${x}b${y}c"` arrives as `"a${`, the tokens of `x`, `}b${`, the tokens of `y`, `}c"`. Empty
    /// literal parts are left out. Infallible: an error inside an interpolation is skipped up to its `}` and the
    /// rest of the string still parses.
    pub(super) fn string_interpolation(&mut self) -> Expr<'src> {
        let start = self.current.span;
        let mut piece = self.advance_kind(TokT::StringHead);
        let mut parts = Vec::new();
        loop {
            self.string_part(&mut parts, piece);
            if piece.kind == TokT::StringTail {
                break;
            }
            let expr = self.interpolation(interpolation_open(piece));
            parts.push(StringPart::Expr(expr));
            // Only EOF otherwise: the string is unterminated, which the scanner has reported.
            if !self.check_any(INTERPOLATION_CLOSE) {
                break;
            }
            piece = self.advance();
        }
        Expr::new(ExprKind::StringInterpolation(parts), self.span_from(start))
    }

    /// The expression inside the `${ }` opened at `open`, stopping before the string piece that closes it. An
    /// [`ExprKind::Error`] if there is none or it fails to parse (reported). Like any expression, its span covers the
    /// contents only: it is empty for `${}`.
    fn interpolation(&mut self, open: Span) -> Expr<'src> {
        let mut p = self.isolated(INTERPOLATION_CLOSE);
        if p.check_any(INTERPOLATION_CLOSE) {
            let end = p.current_error_span().end;
            p.report(ParseErrorKind::EmptyInterpolation, Span { end, ..open });
            return Expr::new(ExprKind::Error, open.point_after());
        }
        let first = p.current.span;
        match p.expression() {
            Ok(expr) => {
                if !p.check_any(INTERPOLATION_CLOSE) && !p.at_eof() {
                    let found = p.found();
                    let at = p.expected_span();
                    p.report(ParseErrorKind::UnclosedInterpolation { open, found }, at);
                    p.sync(RecoveryPolicy::BOUNDARY);
                }
                expr
            }
            Err(err) => {
                p.emit(err);
                p.sync(RecoveryPolicy::BOUNDARY);
                // Nothing is consumed only if the file ends right after the `${`.
                let span = if p.previous.span.end > first.start {
                    first.until(p.previous.span)
                } else {
                    open.point_after()
                };
                Expr::new(ExprKind::Error, span)
            }
        }
    }

    /// The literal text of a string piece, between its opening `"` or `}` and its closing `"` or `${`.
    fn string_part(&mut self, parts: &mut Vec<StringPart<'src>>, piece: Token<'src>) {
        let suffix = if piece.kind == TokT::StringTail { 1 } else { 2 };
        let range = 1..piece.lexeme.len() - suffix;
        let value = self.escaped(piece, range.clone());
        if !value.is_empty() {
            parts.push(StringPart::Literal {
                value,
                span: piece.span.sub_span(range),
            });
        }
    }

    /// The text of `token` in `range` (byte offsets into its lexeme) with escapes processed. A bad escape is
    /// reported on the escape sequence and leaves the raw text.
    pub(super) fn escaped(&mut self, token: Token<'src>, range: Range<usize>) -> String {
        let raw = &token.lexeme[range.clone()];
        process_escapes(raw).unwrap_or_else(|(error, at)| {
            let span = token
                .span
                .sub_span(range.start + at.start..range.start + at.end);

            self.report(ParseErrorKind::InvalidEscape(error), span);
            raw.to_string()
        })
    }
}

/// The `${` that ends a `StringHead` or `StringMid`.
fn interpolation_open(piece: Token) -> Span {
    Span {
        start: piece.span.end - 2,
        ..piece.span
    }
}

/// The string pieces that close an interpolation.
const INTERPOLATION_CLOSE: TokenSet = tokens![StringMid, StringTail];
