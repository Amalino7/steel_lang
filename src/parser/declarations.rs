//! Declarations (`let`, `func`, `extern func`, `struct`, `enum`, `impl`, `interface`).

use crate::parser::ast::{
    EnumDecl, FieldDecl, FnDecl, FnSig, ImplDecl, InterfaceDecl, InterfaceMethod, LetDecl, Param,
    StructDecl, Variant, VariantPayload, Visibility,
};
use crate::parser::error::{Expected, ParenContext, ParseErrorKind};
use crate::parser::lists::{Delim, ListSpec, SequenceSpec};
use crate::parser::recovery::{RecoveryPolicy, TOP_LEVEL_ONLY};
use crate::parser::statements::StmtCtx;
use crate::parser::token_set::{TokenSet, tokens};
use crate::parser::types::{IDENT_FIRST, TYPE_FIRST};
use crate::parser::{PResult, Parser, TokT};
use crate::scanner::Span;

/// Where a function declaration appears, which decides whether `self` parameters are allowed.
#[derive(Debug, Clone, Copy, PartialEq)]
pub(super) enum FnContext {
    Free,
    Method,
}

impl<'src> Parser<'src> {
    /// `let binding: T = value;`, with `vis` already parsed.
    pub(super) fn let_declaration(
        &mut self,
        vis: Visibility,
        start: Span,
    ) -> PResult<LetDecl<'src>> {
        self.advance_kind(TokT::Let);
        let (binding, ty) = {
            let mut p = self.awaiting(TokT::Equal);
            let binding = p.binding("`let`")?;
            (binding, p.type_annotation()?)
        };
        self.expect(TokT::Equal, "variable binding")?;
        let value = self.expression()?;
        self.expect_semi("variable declaration")?;
        Ok(LetDecl {
            vis,
            binding,
            ty,
            value,
            span: self.span_from(start),
        })
    }

    pub(super) fn visibility(&mut self) -> Visibility {
        if self.try_consume(TokT::Public) {
            Visibility::Public(self.previous.span)
        } else {
            Visibility::Private
        }
    }

    /// Reports `public` on a construct that doesn't allow it. Parsing continues as if it weren't there.
    pub(super) fn forbid_visibility(&mut self, vis: Visibility, reason: &'static str) {
        if let Visibility::Public(span) = vis {
            self.report(ParseErrorKind::VisibilityNotAllowed { reason }, span);
        }
    }

    /// `func sig { body }`, with `vis` already parsed.
    pub(super) fn func_declaration(
        &mut self,
        vis: Visibility,
        start: Span,
        context: FnContext,
    ) -> PResult<FnDecl<'src>> {
        self.advance_kind(TokT::Func);
        let sig = self.awaiting(TokT::LeftBrace).func_signature(context)?;
        let body = self.block(StmtCtx::Body, "function signature")?.into_body();
        Ok(FnDecl {
            vis,
            sig,
            body: Some(body),
            span: self.span_from(start),
        })
    }

    /// `extern func sig;`, with `vis` already parsed.
    pub(super) fn extern_func_declaration(
        &mut self,
        vis: Visibility,
        start: Span,
        context: FnContext,
    ) -> PResult<FnDecl<'src>> {
        self.advance_kind(TokT::Extern);
        self.expect(TokT::Func, "`extern`")?;
        let sig = self.func_signature(context)?;
        self.expect_semi("extern function signature")?;
        Ok(FnDecl {
            vis,
            sig,
            body: None,
            span: self.span_from(start),
        })
    }

    /// `name<G>(params): T`, after `func`. Accepts `self` anywhere and reports it where `context` doesn't allow it.
    fn func_signature(&mut self, context: FnContext) -> PResult<FnSig<'src>> {
        let name = self.expect_ident("`func`")?;
        let generics = self.generic_params(TokT::LeftParen);
        let params = self.expect_delimited(
            ListSpec::new(Delim::Paren, "parameter", PARAM_FIRST),
            "function name",
            Self::param,
        )?;
        self.validate_params(params.items(), context);
        let ret = self.type_annotation()?;
        Ok(FnSig {
            name,
            generics,
            params: params.into_ast(),
            ret,
        })
    }

    fn param(&mut self) -> PResult<Param<'src>> {
        if self.check(TokT::Self_) {
            return Ok(Param::SelfParam(self.advance().span));
        }
        let name = self.expect_ident("`(`")?;
        self.expect(TokT::Colon, "parameter name")?;
        let ty = self.type_ast()?;
        Ok(Param::Named { name, ty })
    }

    /// `self` is only allowed in methods, as the first parameter. A later `self` (including a duplicate) is
    /// reported on its own token.
    fn validate_params(&mut self, params: &[Param<'src>], context: FnContext) {
        for (i, param) in params.iter().enumerate() {
            let Param::SelfParam(span) = param else {
                continue;
            };
            let kind = if context != FnContext::Method {
                ParseErrorKind::SelfOutsideMethod
            } else if i != 0 {
                ParseErrorKind::SelfNotFirst {
                    first: params[0].span(),
                    duplicate: matches!(params[0], Param::SelfParam(_)),
                }
            } else {
                continue;
            };
            self.report(kind, *span);
        }
    }

    pub(super) fn struct_declaration(
        &mut self,
        vis: Visibility,
        start: Span,
    ) -> PResult<StructDecl<'src>> {
        self.advance_kind(TokT::Struct);
        let name = self.expect_ident("`struct`")?;
        let generics = self.generic_params(TokT::LeftBrace);
        let fields = self.expect_delimited(STRUCT_FIELDS, "struct name", |p| {
            let start = p.current.span;
            let vis = p.visibility();
            p.field_decl(vis, start)
        })?;
        Ok(StructDecl {
            vis,
            name,
            generics,
            fields: fields.inner.items,
            span: self.span_from(start),
        })
    }

    fn field_decl(&mut self, vis: Visibility, start: Span) -> PResult<FieldDecl<'src>> {
        self.misplaced_let("field", "fields are written `name: Type`, without `let`")?;
        let name = self.expect_ident("`{`")?;
        self.expect(TokT::Colon, "field name")?;
        let ty = self.type_ast()?;
        Ok(FieldDecl {
            vis,
            name,
            ty,
            span: self.span_from(start),
        })
    }

    pub(super) fn enum_declaration(
        &mut self,
        vis: Visibility,
        start: Span,
    ) -> PResult<EnumDecl<'src>> {
        self.advance_kind(TokT::Enum);
        let name = self.expect_ident("`enum`")?;
        let generics = self.generic_params(TokT::LeftBrace);
        let variants = self.expect_delimited(ENUM_VARIANTS, "enum name", Self::enum_variant)?;
        Ok(EnumDecl {
            vis,
            name,
            generics,
            variants: variants.inner.items,
            span: self.span_from(start),
        })
    }

    fn enum_variant(&mut self) -> PResult<Variant<'src>> {
        let start = self.current.span;
        let vis = self.visibility();
        self.forbid_visibility(vis, "enum variants are always as visible as the enum.");
        self.misplaced_let(
            "variant",
            "variants are written `Name`, `Name(Type)` or `Name { field: Type }`",
        )?;
        let name = self.expect_ident("`{`")?;
        let payload = match self.current.kind {
            TokT::LeftParen => {
                let types = self.delimited(
                    ListSpec::new(Delim::Paren, "payload type", TYPE_FIRST),
                    Self::type_ast,
                );
                if types.empty_without_error() {
                    self.report(
                        ParseErrorKind::EmptyParens(ParenContext::VariantPayload),
                        types.span(),
                    );
                }
                VariantPayload::Tuple(types.inner.items)
            }
            TokT::LeftBrace => {
                let fields = self.delimited(STRUCT_FIELDS, |p| {
                    let start = p.current.span;
                    let vis = p.visibility();
                    p.forbid_visibility(
                        vis,
                        "enum variant fields are always as visible as the enum.",
                    );
                    p.field_decl(Visibility::Private, start)
                });
                VariantPayload::Struct(fields.inner.items)
            }
            _ => VariantPayload::Unit,
        };
        Ok(Variant {
            name,
            payload,
            span: self.span_from(start),
        })
    }

    pub(super) fn impl_block(&mut self, start: Span) -> PResult<ImplDecl<'src>> {
        self.advance_kind(TokT::Impl);
        let generics = self.generic_params(TokT::LeftBrace);
        let target = self.awaiting(TokT::LeftBrace).expect_named_type("`impl`")?;

        let mut interfaces = vec![];
        if self.try_consume(TokT::Colon) {
            let list = self.separated(TokT::LeftBrace, "interface name", IDENT_FIRST, |p| {
                p.expect_named_type("`:`")
            });
            // Reported, not returned: the body still parses.
            if list.empty_without_error() {
                self.emit(self.err_missing(TokT::Identifier, "`:`"));
            }
            interfaces = list.items;
        }

        let (methods, _) = self.braced_sequence("impl header", MEMBERS, Self::impl_item)?;

        Ok(ImplDecl {
            generics,
            target,
            interfaces,
            methods,
            span: self.span_from(start),
        })
    }

    fn impl_item(&mut self) -> PResult<FnDecl<'src>> {
        let start = self.current.span;
        let vis = self.visibility();
        match self.current.kind {
            TokT::Func => self.func_declaration(vis, start, FnContext::Method),
            TokT::Extern => self.extern_func_declaration(vis, start, FnContext::Method),
            _ => {
                let error = self.err_unexpected(Expected::Item("method"), None);
                Err(match self.current.kind {
                    TokT::Let => error.with_note(
                        "`let` isn't allowed in an `impl` block; declare the value at the top level",
                    ),
                    _ => error,
                })
            }
        }
    }

    pub(super) fn interface_declaration(
        &mut self,
        vis: Visibility,
        start: Span,
    ) -> PResult<InterfaceDecl<'src>> {
        self.advance_kind(TokT::Interface);
        let name = self.expect_ident("`interface`")?;
        let generics = self.generic_params(TokT::LeftBrace);
        let (methods, _) = self.braced_sequence("interface name", MEMBERS, |p| {
            let start = p.current.span;
            let vis = p.visibility();
            p.forbid_visibility(
                vis,
                "interface methods are always as visible as the interface.",
            );
            p.interface_method_sig(start)
        })?;
        Ok(InterfaceDecl {
            vis,
            name,
            generics,
            methods,
            span: self.span_from(start),
        })
    }

    fn interface_method_sig(&mut self, start: Span) -> PResult<InterfaceMethod<'src>> {
        if !self.try_consume(TokT::Func) {
            let error = self.err_unexpected(Expected::Item("method signature"), None);
            return Err(match self.current.kind {
                TokT::Let => error.with_note("variables aren't allowed in interfaces"),
                _ => error,
            });
        }
        let sig = self.func_signature(FnContext::Method)?;
        if self.check(TokT::LeftBrace) {
            let error = self.err_missing(TokT::Semicolon, "interface method signature");
            return Err(error
                .with_note("interface methods have no body; implement them in an `impl` block"));
        }
        self.expect_semi("interface method signature")?;
        Ok(InterfaceMethod {
            sig,
            span: self.span_from(start),
        })
    }

    /// `let` where a field or variant belongs (`struct A { let a: Int }`): reported with `note` and skipped, so the item
    /// parses as if it weren't there. If the `}` before a real `let` is missing instead, the item fails later (at its
    /// `=`) and the list reports the unclosed `{`: the two readings can't be told apart without looking past the type.
    fn misplaced_let(&mut self, noun: &'static str, note: &'static str) -> PResult<()> {
        if self.check(TokT::Let) {
            let error = self.err_unexpected(Expected::Item(noun), None);
            self.advance();
            Err(error.with_note(note))
        } else {
            Ok(())
        }
    }
}

const PARAM_FIRST: TokenSet = tokens![Identifier, Self_];
/// The body of an `impl` or `interface`.
const MEMBERS: SequenceSpec = SequenceSpec::new(
    tokens![Func, Extern, Public],
    TOP_LEVEL_ONLY,
    RecoveryPolicy::MEMBER,
);
/// FIRST set of a struct field or enum variant. `let` is accepted only to be reported and skipped
/// ([`Parser::skip_misplaced_let`]): ending the list at it would turn `struct A { let a: Int }` into a cascade.
const FIELD_FIRST: TokenSet = tokens![Identifier, Public, Let];
const STRUCT_FIELDS: ListSpec = ListSpec::new(Delim::Brace, "field", FIELD_FIRST)
    .semicolon_typo("fields are separated by `,`, not `;`");
const ENUM_VARIANTS: ListSpec = ListSpec::new(Delim::Brace, "variant", FIELD_FIRST)
    .semicolon_typo("variants are separated by `,`, not `;`");
