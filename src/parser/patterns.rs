//! Match patterns and the bindings they share with `let` destructuring.

use crate::parser::token_set::{TokenSet, tokens};
use crate::parser::{
    PResult, Parser, TokT,
    ast::{Binding, BindingKind, FieldBinding, Ident, Pattern, PatternKind},
    error::{Expected, ParenContext, ParseError, ParseErrorKind},
    lists::{Delim, ListSpec, ParsedList},
};

impl<'src> Parser<'src> {
    pub(super) fn pattern(&mut self) -> PResult<Pattern<'src>> {
        let start = self.current.span;
        if self.check(TokT::Identifier) && !self.check_next(TokT::Dot) {
            let name = self.advance_ident();
            let kind = if name.name == WILDCARD {
                PatternKind::Wildcard
            } else {
                PatternKind::Name(name)
            };
            return Ok(Pattern {
                kind,
                span: name.span,
            });
        }

        if !self.check_any(PATTERN_FIRST) {
            return Err(self.err_unexpected(Expected::Item("pattern"), None));
        }
        let enum_name = self.try_ident();
        self.expect(TokT::Dot, "enum name")?;
        let variant = self.expect_ident("`.`")?;

        let payload = self.variant_payload(variant);
        Ok(Pattern {
            kind: PatternKind::Variant {
                enum_name,
                variant,
                payload,
            },
            span: self.span_from(start),
        })
    }

    /// `after` names what precedes the binding, for the "expected a name" error.
    pub(super) fn binding(&mut self, after: &'static str) -> PResult<Binding<'src>> {
        let start = self.current.span;
        let kind = match self.current.kind {
            TokT::LeftParen => self.tuple_binding(),
            TokT::Identifier => {
                let name = self.advance_ident();
                if self.check(TokT::LeftParen) {
                    let fields = self.delimited(STRUCT_DESTRUCTURE, Self::field_binding);
                    BindingKind::Struct {
                        name,
                        fields: fields.inner.items,
                    }
                } else {
                    name_binding(name)
                }
            }
            // Always an error here; reports keywords used as names specifically.
            _ => return Err(self.err_name(after)),
        };
        Ok(Binding {
            kind,
            span: self.span_from(start),
        })
    }

    fn variant_payload(&mut self, variant: Ident<'src>) -> Option<Binding<'src>> {
        if !self.check(TokT::LeftParen) {
            return None;
        }
        // `(` is consumed first: telling `.V(x: a)` from `.V(a)` needs the two tokens after it.
        let open = self.advance().span;

        if self.at_field_binding() {
            let fields = self.delimited_opened(open, STRUCT_DESTRUCTURE, Self::field_binding);
            return Some(Binding {
                span: variant.span.merge(fields.close),
                kind: BindingKind::Struct {
                    name: variant,
                    fields: fields.inner.items,
                },
            });
        }

        let mut bindings = self.delimited_opened(open, TUPLE_DESTRUCTURE, Self::tuple_element);

        match bindings.items().len() {
            0 => {
                if !bindings.inner.had_bad_item {
                    self.report(
                        ParseErrorKind::EmptyParens(ParenContext::PatternPayload),
                        bindings.span(),
                    );
                }
                None
            }
            1 => bindings.inner.items.pop(),
            _ => Some(Binding {
                span: bindings.span(),
                kind: BindingKind::Tuple(bindings.inner.items),
            }),
        }
    }

    /// `field: binding`, or `: name` as shorthand for `name: name`.
    pub(super) fn field_binding(&mut self) -> PResult<FieldBinding<'src>> {
        let start = self.current.span;
        let field = self.try_ident();
        self.expect(TokT::Colon, "field name")?;
        let binding = self.binding("`:`")?;
        let field = match (field, &binding.kind) {
            (Some(field), _) => field,
            (None, BindingKind::Name(name)) => *name,
            (None, _) => {
                return Err(ParseError::new(
                    ParseErrorKind::FieldPatternWithoutName,
                    binding.span,
                ));
            }
        };
        Ok(FieldBinding {
            field,
            binding,
            span: self.span_from(start),
        })
    }

    fn tuple_binding(&mut self) -> BindingKind<'src> {
        let elems = self.delimited(TUPLE_DESTRUCTURE, Self::tuple_element);
        self.validate_tuple(&elems, ParenContext::TuplePattern);
        BindingKind::Tuple(elems.inner.items)
    }

    fn tuple_element(&mut self) -> PResult<Binding<'src>> {
        self.binding("`(` or `,`")
    }

    /// Parenthesised lists that are tuples: `()` is an error, and one item needs a trailing comma (`(x,)`), since
    /// `(x)` would be a grouping.
    pub(super) fn validate_tuple<T>(&mut self, list: &ParsedList<T>, context: ParenContext) {
        if list.inner.had_bad_item {
            return;
        }
        let kind = match (list.items().len(), list.inner.trailing_comma) {
            (0, _) => ParseErrorKind::EmptyParens(context),
            (1, false) => ParseErrorKind::OneElementTuple(context),
            _ => return,
        };
        self.report(kind, list.span());
    }

    /// Whether the next tokens start a field binding: `:a` or `a:`.
    fn at_field_binding(&self) -> bool {
        self.check(TokT::Colon) || (self.check(TokT::Identifier) && self.check_next(TokT::Colon))
    }
}

/// FIRST set of a pattern: a name or `_`, or a variant pattern (`E.V`, `.V`).
pub(super) const PATTERN_FIRST: TokenSet = tokens![Identifier, Dot];

/// FIRST set of a binding: the tokens `binding` accepts.
const BINDING_FIRST: TokenSet = tokens![Identifier, LeftParen];

/// FIRST set of a field binding: `key: binding` or `:name`.
const FIELD_BINDING_FIRST: TokenSet = tokens![Identifier, Colon];

/// `(key: binding, :name)` after a struct or variant name. Shared by `let` destructuring and match patterns.
const STRUCT_DESTRUCTURE: ListSpec =
    ListSpec::new(Delim::Paren, "field binding", FIELD_BINDING_FIRST);

/// `(a, b)`: a parenthesised list of bindings. Shared by tuple `let` destructuring and variant payloads.
const TUPLE_DESTRUCTURE: ListSpec = ListSpec::new(Delim::Paren, "binding", BINDING_FIRST);

/// The name that matches anything and binds nothing.
const WILDCARD: &str = "_";

/// `x`, or the wildcard for `_`.
fn name_binding(name: Ident<'_>) -> BindingKind<'_> {
    if name.name == WILDCARD {
        BindingKind::Wildcard
    } else {
        BindingKind::Name(name)
    }
}
