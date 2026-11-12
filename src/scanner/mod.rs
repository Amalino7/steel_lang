pub(crate) use crate::scanner::span::Span;
pub use crate::scanner::span::{FileId, PRELUDE_FILE};
use crate::scanner::token::KEYWORDS;
pub use crate::scanner::token::{Token, TokenType, Unterminated};
use std::collections::HashMap;

mod span;
pub mod token;

pub struct Scanner<'src> {
    src: &'src str,
    key_words: HashMap<&'static str, TokenType>,
    start: usize,
    current: usize,
    file_id: FileId,
    line: u32,
    context_stack: Vec<InterpolationFrame>,
    /// The type of the last token returned, `None` before the first one.
    prev_type: Option<TokenType>,
}

struct InterpolationFrame {
    /// Tracks `{` depth inside a `${...}` expression so that `}` inside
    /// nested blocks does not close the interpolation.
    brace_depth: usize,
    /// Offset of the opening `"` of the string the interpolation belongs to.
    owner: usize,
}

impl<'src> Scanner<'src> {
    pub fn new(src: &'src str, file_id: FileId) -> Self {
        Scanner {
            src,
            key_words: keywords(),
            start: 0,
            current: 0,
            file_id,
            line: 1,
            context_stack: Vec::new(),
            prev_type: None,
        }
    }

    pub fn next_token(&mut self) -> Token<'src> {
        let token = self.scan_token();
        self.prev_type = Some(token.kind);
        token
    }

    fn scan_token(&mut self) -> Token<'src> {
        let error = self.skip_whitespace();
        if let Some(token) = error {
            return token;
        }

        self.start = self.current;
        if self.is_at_end() {
            // Still inside `${…}`: the string that opened it never ends, unless something inside it (a raw string
            // or comment) already reported running into the end.
            if let Some(frame) = self.context_stack.last() {
                if self.prev_type.and_then(TokenType::unterminated).is_none() {
                    return self.unterminated_string(frame.owner);
                }
                self.context_stack.clear();
            }
            let span = Span::new(self.current, self.current, self.line, self.file_id);
            return Token::new(TokenType::Eof, span, "end");
        }
        let char = self.advance();

        match char {
            '(' => self.make_token(TokenType::LeftParen),
            ')' => self.make_token(TokenType::RightParen),
            '{' => {
                if let Some(frame) = self.context_stack.last_mut() {
                    frame.brace_depth += 1;
                }
                self.make_token(TokenType::LeftBrace)
            }
            '}' => {
                if let Some(frame) = self.context_stack.last_mut() {
                    if frame.brace_depth == 0 {
                        // The `}` starts the rest of the string, so whitespace after it stays string text.
                        let owner = frame.owner;
                        self.context_stack.pop();
                        self.string(owner, true)
                    } else {
                        frame.brace_depth -= 1;
                        self.make_token(TokenType::RightBrace)
                    }
                } else {
                    self.make_token(TokenType::RightBrace)
                }
            }
            '[' => self.make_token(TokenType::LeftBracket),
            ']' => self.make_token(TokenType::RightBracket),
            ',' => self.make_token(TokenType::Comma),
            ':' => self.make_token(TokenType::Colon),
            ';' => self.make_token(TokenType::Semicolon),
            '.' => self.make_token(TokenType::Dot),

            '+' if self.matches('=') => self.make_token(TokenType::PlusEqual),
            '+' => self.make_token(TokenType::Plus),

            '*' if self.matches('*') => self.make_token(TokenType::StarStar),
            '*' if self.matches('=') => self.make_token(TokenType::StarEqual),
            '*' => self.make_token(TokenType::Star),

            '%' if self.matches('=') => self.make_token(TokenType::PercentEqual),
            '%' => self.make_token(TokenType::Percent),

            '/' if self.matches('=') => self.make_token(TokenType::SlashEqual),
            '/' => self.make_token(TokenType::Slash),

            '-' if self.matches('=') => self.make_token(TokenType::MinusEqual),
            '-' => self.make_token(TokenType::Minus),

            '!' if self.matches('=') => self.make_token(TokenType::BangEqual),
            '!' => self.make_token(TokenType::Bang),

            '=' if self.matches('>') => self.make_token(TokenType::Arrow),
            '=' if self.matches('=') => self.make_token(TokenType::EqualEqual),
            '=' => self.make_token(TokenType::Equal),

            '<' if self.matches('=') => self.make_token(TokenType::LessEqual),
            '<' => self.make_token(TokenType::Less),

            '>' if self.matches('=') => self.make_token(TokenType::GreaterEqual),
            '>' => self.make_token(TokenType::Greater),

            '|' => self.make_token(TokenType::Pipe),

            '?' => {
                if self.matches('?') {
                    self.make_token(TokenType::QuestionQuestion)
                } else if self.matches('.') {
                    self.make_token(TokenType::QuestionDot)
                } else if self.matches('(') {
                    self.make_token(TokenType::QuestionParen)
                } else {
                    self.make_token(TokenType::Question)
                }
            }

            '"' => {
                // Three consecutive `"` for a raw string.
                if self.peek_char() == '"' && self.peek_next_char() == '"' {
                    self.advance(); // second "
                    self.advance(); // third "
                    self.raw_string()
                } else {
                    self.string(self.start, false)
                }
            }
            //A digit right after `.`/`?.` starts a tuple index instead of a number literal.
            '0'..='9' if self.after_dot() => self.tuple_index(),
            c @ '0'..='9' => self.number(c),
            c if is_valid_identifier(c) => self.identifier(),
            _ => self.make_token(TokenType::UnexpectedSymbolError),
        }
    }
    fn make_token(&self, token_type: TokenType) -> Token<'src> {
        let span = Span::new(self.start, self.current, self.line, self.file_id);
        Token::new(token_type, span, &self.src[self.start..self.current])
    }
    fn matches(&mut self, expected: char) -> bool {
        if self.peek_char() == expected {
            self.advance();
            true
        } else {
            false
        }
    }
    pub fn is_at_end(&self) -> bool {
        self.current >= self.src.len()
    }
    fn advance(&mut self) -> char {
        let char = self.peek_char();
        self.current += char.len_utf8();
        char
    }
    fn peek_char(&self) -> char {
        if self.is_at_end() {
            return '\0';
        }
        self.src[self.current..].chars().next().unwrap_or('\0')
    }

    fn peek_next_char(&self) -> char {
        if self.is_at_end() {
            return '\0';
        }

        self.src[self.current..].chars().nth(1).unwrap_or('\0')
    }

    fn skip_whitespace(&mut self) -> Option<Token<'src>> {
        loop {
            match self.peek_char() {
                '\n' => {
                    self.advance();
                    self.line += 1;
                }
                c if c.is_whitespace() => {
                    self.advance();
                }
                '/' if self.peek_next_char() == '*' => {
                    // The error span below must start at this `/*`, not at the previous token.
                    self.start = self.current;
                    self.advance();
                    self.advance();
                    let mut depth = 1;
                    while depth > 0 && !self.is_at_end() {
                        if self.peek_char() == '\n' {
                            self.line += 1;
                        } else if self.peek_char() == '*' && self.peek_next_char() == '/' {
                            depth -= 1;
                            self.advance();
                        } else if self.peek_char() == '/' && self.peek_next_char() == '*' {
                            depth += 1;
                            self.advance();
                        }

                        self.advance();
                    }
                    if depth > 0 {
                        return Some(self.make_token(TokenType::UnterminatedComment));
                    }
                }
                '/' if self.peek_next_char() == '/' => {
                    while self.peek_char() != '\n' && !self.is_at_end() {
                        self.advance();
                    }
                }
                _ => return None,
            };
        }
    }

    /// Scans one piece of a regular (non-raw) string, from just after its opening `"` (or, with `rest`, from the
    /// `}` that ends an interpolation of `owner`) to the closing `"` or through the next `${`, which opens an
    /// interpolation. An unterminated piece is reported from `owner`, the string's opening `"`.
    fn string(&mut self, owner: usize, rest: bool) -> Token<'src> {
        loop {
            if self.is_at_end() {
                return self.unterminated_string(owner);
            }
            match self.peek_char() {
                '"' => {
                    self.advance();
                    let kind = if rest {
                        TokenType::StringTail
                    } else {
                        TokenType::String
                    };
                    return self.make_token(kind);
                }
                '\\' => {
                    self.advance();
                    // The escaped character is skipped uninterpreted, but a newline still counts as a line.
                    if !matches!(self.peek_char(), '\n' | '\0') {
                        self.advance();
                    }
                }
                '$' if self.peek_next_char() == '{' => {
                    self.advance(); // $
                    self.advance(); // {
                    self.context_stack.push(InterpolationFrame {
                        brace_depth: 0,
                        owner,
                    });
                    let kind = if rest {
                        TokenType::StringMid
                    } else {
                        TokenType::StringHead
                    };
                    return self.make_token(kind);
                }
                '\n' => {
                    self.advance();
                    self.line += 1;
                }
                _ => {
                    self.advance();
                }
            }
        }
    }

    /// The end of the file inside a string whose opening `"` is at `owner`. Every string and interpolation still
    /// open is inside the outermost string, so that one is reported, once.
    fn unterminated_string(&mut self, owner: usize) -> Token<'src> {
        self.start = self
            .context_stack
            .first()
            .map_or(owner, |frame| frame.owner);
        self.context_stack.clear();
        self.make_token(TokenType::UnterminatedString)
    }

    /// Scans a raw string `"""..."""`.  No escape processing, no interpolation.
    fn raw_string(&mut self) -> Token<'src> {
        loop {
            if self.is_at_end() {
                return self.make_token(TokenType::UnterminatedRawString);
            }
            let c = self.advance();
            if c == '\n' {
                self.line += 1;
            } else if c == '"' {
                let c2 = self.peek_char();
                let c3 = self.peek_next_char();
                if c2 == '"' && c3 == '"' {
                    self.advance();
                    self.advance();
                    return self.make_token(TokenType::RawString);
                }
            }
        }
    }

    fn after_dot(&self) -> bool {
        matches!(
            self.prev_type,
            Some(TokenType::Dot | TokenType::QuestionDot)
        )
    }

    /// A tuple index (`t.0`) is decimal digits only, so `t.0.1` lexes as `t . 0 . 1` rather than `t . 0.1`.
    /// Letters glued on (`t.0x1`, `t.1e2`) stay part of the token; the parser rejects them, along with leading
    /// zeros and underscores.
    fn tuple_index(&mut self) -> Token<'src> {
        self.consume_digits(10);
        self.finish_number()
    }

    fn number(&mut self, first: char) -> Token<'src> {
        // Base prefixes
        if first == '0' {
            let radix = match self.peek_char() {
                'b' | 'B' => Some(2),
                'o' | 'O' => Some(8),
                'x' | 'X' => Some(16),
                _ => None,
            };
            if let Some(radix) = radix {
                self.advance();
                self.consume_digits(radix);
                return self.finish_number();
            }
        }

        self.consume_digits(10);

        if self.peek_char() == '.' && self.peek_next_char().is_ascii_digit() {
            self.advance();
            self.consume_digits(10);
        }

        if matches!(self.peek_char(), 'e' | 'E') {
            self.advance();
            if matches!(self.peek_char(), '+' | '-') {
                self.advance();
            }
            self.consume_digits(10);
        }

        self.finish_number()
    }

    fn consume_digits(&mut self, radix: u32) {
        while is_valid_digit(self.peek_char(), radix) {
            self.advance();
        }
    }

    /// Ends a number. Letters or digits glued onto it (`123abc`, `0b12`, `0o79`) stay part of the token, so the
    /// parser reports one invalid number rather than a number followed by a stray token.
    fn finish_number(&mut self) -> Token<'src> {
        while is_identifier_char(self.peek_char()) {
            self.advance();
        }
        self.make_token(TokenType::Number)
    }

    fn identifier(&mut self) -> Token<'src> {
        while is_identifier_char(self.peek_char()) {
            self.advance();
        }
        let token_type = self
            .key_words
            .get(&self.src[self.start..self.current])
            .unwrap_or(&TokenType::Identifier);

        self.make_token(*token_type)
    }
}

fn is_valid_identifier(identifier_char: char) -> bool {
    identifier_char.is_alphabetic() || identifier_char == '_'
}

/// A character that can continue an identifier.
fn is_identifier_char(c: char) -> bool {
    c.is_alphanumeric() || c == '_'
}

fn is_valid_digit(digit_char: char, radix: u32) -> bool {
    digit_char.is_digit(radix) || digit_char == '_'
}

fn keywords() -> HashMap<&'static str, TokenType> {
    KEYWORDS.iter().copied().collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn token_types(src: &str) -> Vec<TokenType> {
        let mut scanner = Scanner::new(src, FileId(0));
        let mut types = vec![];
        loop {
            let token = scanner.next_token();
            if token.kind == TokenType::Eof {
                return types;
            }
            types.push(token.kind);
        }
    }

    fn lexemes(src: &str) -> Vec<&str> {
        let mut scanner = Scanner::new(src, FileId(0));
        let mut lexemes = vec![];
        loop {
            let token = scanner.next_token();
            if token.kind == TokenType::Eof {
                return lexemes;
            }
            lexemes.push(token.lexeme);
        }
    }

    #[test]
    fn test_digits_after_dot_are_a_tuple_index() {
        assert_eq!(lexemes("t.0.1"), ["t", ".", "0", ".", "1"]);
        assert_eq!(lexemes("t?.0.1"), ["t", "?.", "0", ".", "1"]);
        assert_eq!(lexemes("t.1.5"), ["t", ".", "1", ".", "5"]);
        assert_eq!(lexemes("t. /* c */ 0.1"), ["t", ".", "0", ".", "1"]);
    }

    #[test]
    fn test_tuple_index_has_no_prefix_or_exponent() {
        assert_eq!(lexemes("t.0x1"), ["t", ".", "0x1"]);
        assert_eq!(lexemes("t.1_0"), ["t", ".", "1_0"]);
        assert_eq!(lexemes("t.1e2"), ["t", ".", "1e2"]);
        assert_eq!(
            token_types("t.0abc"),
            [TokenType::Identifier, TokenType::Dot, TokenType::Number]
        );
    }

    #[test]
    fn test_number_with_trailing_letters_or_digits_is_one_token() {
        for src in ["123abc", "0b12", "0o79", "0x1g", "1e5x", "1.5_f"] {
            assert_eq!(token_types(src), [TokenType::Number], "source: {src}");
            assert_eq!(lexemes(src), [src]);
        }
        assert_eq!(token_types("0b1_0"), [TokenType::Number]);
        assert_eq!(token_types("0xFF"), [TokenType::Number]);
    }

    #[test]
    fn test_number_literals_outside_field_access_are_unchanged() {
        assert_eq!(lexemes("1.5"), ["1.5"]);
        assert_eq!(lexemes("x = 0.25e1"), ["x", "=", "0.25e1"]);
        assert_eq!(lexemes("1.0.1"), ["1.0", ".", "1"]);
        assert_eq!(
            token_types("1.abs"),
            [TokenType::Number, TokenType::Dot, TokenType::Identifier]
        );
    }

    #[test]
    fn test_interpolated_string_pieces() {
        use TokenType as T;
        let src = r#""a${x}b${ y }c""#;
        assert_eq!(
            token_types(src),
            [
                T::StringHead,
                T::Identifier,
                T::StringMid,
                T::Identifier,
                T::StringTail
            ]
        );
        assert_eq!(lexemes(src), [r#""a${"#, "x", "}b${", "y", r#"}c""#]);
        // Whitespace right after `}` is string text, not skipped.
        assert_eq!(lexemes(r#""${x}  ""#).last(), Some(&r#"}  ""#));
    }

    #[test]
    fn test_braces_inside_interpolation_are_tracked() {
        use TokenType as T;
        assert_eq!(
            token_types(r#""${ {1} }""#),
            [
                T::StringHead,
                T::LeftBrace,
                T::Number,
                T::RightBrace,
                T::StringTail
            ]
        );
    }

    #[test]
    fn test_nested_strings_may_span_lines() {
        use TokenType as T;
        assert_eq!(
            token_types("\"${\"a\nb\"}\""),
            [T::StringHead, T::String, T::StringTail]
        );
    }

    #[test]
    fn test_eof_inside_interpolation_is_an_unterminated_string() {
        let mut scanner = Scanner::new("\"a${ 1 +", FileId(0));
        let kinds: Vec<_> = std::iter::from_fn(|| Some(scanner.next_token()))
            .take_while(|t| t.kind != TokenType::Eof)
            .collect();
        let last = kinds.last().unwrap();
        assert_eq!(last.kind, TokenType::UnterminatedString);
        assert_eq!(last.span.start, 0);
    }

    #[test]
    fn test_tuple_index_inside_interpolation() {
        let src = r#""${t.0.1}""#;
        assert!(
            lexemes(src)
                .windows(5)
                .any(|w| w == ["t", ".", "0", ".", "1"])
        );
    }
}
