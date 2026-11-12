//! Control-flow: `if`/`else`, `match`, while and `return`.

use crate::parser::ast::{Expr, ExprKind, MatchArm, Member, Stmt, While};
use crate::parser::error::{Expected, ParseErrorKind};
use crate::parser::expressions::EXPR_FIRST;
use crate::parser::lists::SequenceSpec;
use crate::parser::patterns::PATTERN_FIRST;
use crate::parser::recovery::{RESTART_ANYWHERE_NO_SEMI, RESTART_AT_LINE_START, RecoveryPolicy};
use crate::parser::statements::StmtCtx;
use crate::parser::token_set::TokenSet;
use crate::parser::{PResult, Parser, TokT};
use crate::scanner::Span;

impl<'src> Parser<'src> {
    pub(super) fn if_expr(&mut self) -> PResult<Expr<'src>> {
        let start = self.advance_kind(TokT::If).span;
        let condition = self.awaiting(TokT::LeftBrace).expression()?;
        let then_branch = self.block(StmtCtx::ValueBlock, "if condition")?.into_expr();

        let else_branch = if self.try_consume(TokT::Else) {
            if self.check(TokT::If) {
                Some(self.if_expr()?.boxed())
            } else {
                Some(
                    self.block(StmtCtx::ValueBlock, "`else`")?
                        .into_expr()
                        .boxed(),
                )
            }
        } else {
            None
        };

        Ok(Expr::new(
            ExprKind::If {
                condition: condition.boxed(),
                then_branch: then_branch.boxed(),
                else_branch,
            },
            self.span_from(start),
        ))
    }

    pub(super) fn while_statement(&mut self) -> PResult<Stmt<'src>> {
        let start = self.advance_kind(TokT::While).span;
        let condition = self.awaiting(TokT::LeftBrace).expression()?;
        let body = self.block(StmtCtx::Body, "while condition")?.into_body();
        Ok(Stmt::While(Box::new(While {
            condition,
            body,
            span: self.span_from(start),
        })))
    }

    /// The value is present exactly when the next token can start an expression.
    pub(super) fn return_expr(&mut self) -> PResult<Expr<'src>> {
        let start = self.advance_kind(TokT::Return).span;
        let value = if self.check_any(EXPR_FIRST) {
            Some(self.expression()?.boxed())
        } else {
            None
        };
        Ok(Expr::new(ExprKind::Return(value), self.span_from(start)))
    }

    pub(super) fn match_expr(&mut self) -> PResult<Expr<'src>> {
        let start = self.advance_kind(TokT::Match).span;
        let scrutinee = self.awaiting(TokT::LeftBrace).expression()?;
        let (arms, _) = self.braced_sequence("match value", MATCH_ARMS, Self::match_arm)?;
        Ok(Expr::new(
            ExprKind::Match {
                scrutinee: scrutinee.boxed(),
                arms,
            },
            self.span_from(start),
        ))
    }

    fn match_arm(&mut self) -> PResult<MatchArm<'src>> {
        let pattern = self.pattern()?;
        self.expect(TokT::Arrow, "match pattern")?;
        let (body, mut block_like) = self.standalone_expr()?;
        let span = pattern.span.merge(body.span);

        // `=>` can't follow a value, so either the body took the next arm's `.Variant` as a member access
        // (`1⏎.B => 2`) or that arm has no pattern.
        // It is reported, and what follows the `=>` is parsed as a body so
        // its own errors are still found. The arm after `=>` is discarded.
        let mut swallowed: Option<Expr<'src>> = None;
        while self.check(TokT::Arrow) {
            self.report_stray_arrow(swallowed.as_ref().unwrap_or(&body), block_like);
            self.advance();
            let (value, value_block_like) = self.standalone_expr()?;
            (swallowed, block_like) = (Some(value), value_block_like);
        }
        self.expect_arm_end(block_like)?;
        Ok(MatchArm {
            pattern,
            body,
            span,
        })
    }

    /// The `,` is optional after a block-like body and before `}`. A missing one returns `Ok` if the next arm evidently
    /// starts: on a new line, or at a name, which can't continue an expression (`a => 1 b => 2`).
    fn expect_arm_end(&mut self, block_like: bool) -> PResult<()> {
        if self.try_consume(TokT::Comma) || block_like || self.check(TokT::RightBrace) {
            return Ok(());
        }
        let err = self.err_missing(TokT::Comma, "match arm");
        if self.at_line_start() || self.check(TokT::Identifier) {
            self.emit(err);
            Ok(())
        } else {
            Err(err)
        }
    }

    /// An `=>` after an arm's `value`. Either the value swallowed the next pattern, or there is no pattern at all.
    fn report_stray_arrow(&mut self, value: &Expr<'src>, block_like: bool) {
        if let Some((object, variant)) = trailing_variant(value) {
            let kind = ParseErrorKind::ArmPatternSwallowed { swallowed: variant };
            self.report(kind, object.point_after());
        } else if self.at_line_start() || block_like {
            self.emit(self.err_unexpected(Expected::Item("pattern"), None));
        } else {
            self.emit(self.err_unexpected(Expected::Token(TokT::Comma), Some("match arm")));
        }
    }
}

/// The `.Variant` or `.Variant(…)` that `value` ends with, if it was written apart from what precedes it: the object's
/// span and the name's. Only a pattern starting with `.` can be swallowed; `E.V` starts with a name.
fn trailing_variant(value: &Expr) -> Option<(Span, Span)> {
    match &value.kind {
        ExprKind::Field {
            object,
            safe: None,
            member: Member::Named(name),
        } => {
            // `a.b` is adjacent; a swallowed `⏎.B` is not.
            (name.span.start > object.span.end + 1).then_some((object.span, name.span))
        }
        ExprKind::Call {
            callee: last,
            safe: None,
            ..
        }
        | ExprKind::Binary { right: last, .. }
        | ExprKind::Logical { right: last, .. }
        | ExprKind::Coalesce { right: last, .. }
        | ExprKind::Unary { operand: last, .. }
        | ExprKind::Try { operand: last, .. }
        | ExprKind::Assign { value: last, .. }
        | ExprKind::SetField { value: last, .. }
        | ExprKind::SetIndex { value: last, .. }
        | ExprKind::Lambda { body: last, .. }
        | ExprKind::Return(Some(last)) => trailing_variant(last),
        _ => None,
    }
}

/// FIRST set of a match arm: its pattern.
const ARM_FIRST: TokenSet = PATTERN_FIRST;
/// Arms are expression-level, like list items: a statement (or a line-start statement-like expression) where an arm
/// should start means the `match` is unclosed. Not `;`, which is likely typed for a `,`.
const ARM_ENDS_AT: TokenSet = RESTART_ANYWHERE_NO_SEMI.union(RESTART_AT_LINE_START);
/// A pattern at a line start is also a restart point, since the `,` may be what's missing.
const ARM_RECOVERY: RecoveryPolicy = RecoveryPolicy::new(
    Some(TokT::Comma),
    RESTART_ANYWHERE_NO_SEMI,
    RESTART_AT_LINE_START.union(ARM_FIRST),
);
const MATCH_ARMS: SequenceSpec = SequenceSpec::new(ARM_FIRST, ARM_ENDS_AT, ARM_RECOVERY);
