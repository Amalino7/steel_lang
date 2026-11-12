use crate::parser::TokT;
use crate::parser::ast::{Import, ImportKind, ImportTree};
use crate::parser::error::ParseErrorKind;
use crate::parser::lists::{Delim, ListSpec};
use crate::parser::recovery::RecoveryPolicy;
use crate::parser::types::IDENT_FIRST;
use crate::parser::{PResult, Parser};

impl<'src> Parser<'src> {
    /// Parses every leading `import`, skipping malformed ones.
    ///
    /// The resolver also calls this on a throwaway parser to find dependencies. Dropping its errors is fine, since the full
    /// [`Parser::parse`] reports them again.
    pub fn parse_imports(&mut self) -> Vec<Import<'src>> {
        let mut imports = vec![];
        while self.at_import() {
            match self.header_import() {
                Ok(import) => imports.push(import),
                Err(e) => {
                    self.emit(e);
                    self.sync(RecoveryPolicy::STMT);
                }
            }
        }
        imports
    }

    fn at_import(&self) -> bool {
        self.check(TokT::Import) || (self.check(TokT::Public) && self.check_next(TokT::Import))
    }

    fn header_import(&mut self) -> PResult<Import<'src>> {
        let vis = self.visibility();
        self.forbid_visibility(vis, "re-exports are not supported.");
        self.import_statement()
    }

    pub(super) fn import_statement(&mut self) -> PResult<Import<'src>> {
        let start = self.advance_kind(TokT::Import).span;
        let tree = self.import_tree(true)?;
        self.expect(TokT::Semicolon, "import")?;
        Ok(Import {
            tree,
            span: self.span_from(start),
        })
    }

    /// `top_level` trees (the ones directly after `import`) must name an item: `module/item`.
    /// Trees inside a `{ }` group may be a bare item.
    fn import_tree(&mut self, top_level: bool) -> PResult<ImportTree<'src>> {
        let start = self.current.span;
        let mut path = vec![self.expect_ident("import")?];

        let mut after_slash = false;
        while self.try_consume(TokT::Slash) {
            after_slash = true;
            if self.check(TokT::LeftBrace) {
                break;
            }
            path.push(self.expect_ident("`/`")?);
            after_slash = false;
        }

        let kind = if self.check(TokT::LeftBrace) {
            if !after_slash {
                return Err(self.err_missing(TokT::Slash, "module path"));
            }
            let open = self.advance().span;
            if self.check(TokT::Star) {
                let (star, _) = self.enclosed(open, Delim::Brace, |p| Ok(p.advance().span))?;
                ImportKind::Wildcard(star)
            } else {
                let group = self.delimited_opened(
                    open,
                    ListSpec::new(Delim::Brace, "import", IDENT_FIRST),
                    |p| p.import_tree(false),
                );
                if group.empty_without_error() {
                    self.report(ParseErrorKind::EmptyImportGroup, group.span());
                }
                ImportKind::Group(group.into_ast())
            }
        } else {
            if top_level && path.len() < 2 {
                return Err(self.err_missing(TokT::Slash, "module name (`module/item`)"));
            }
            let name = path.pop().expect("path starts with an identifier");
            if self.try_consume(TokT::As) {
                let alias = self.expect_ident("`as`")?;
                ImportKind::Alias { name, alias }
            } else {
                ImportKind::Item { name }
            }
        };

        for segment in &path {
            if !segment.name.is_ascii() {
                self.report(ParseErrorKind::NonAsciiImportPath, segment.span)
            }
        }

        Ok(ImportTree {
            path,
            kind,
            span: self.span_from(start),
        })
    }
}
