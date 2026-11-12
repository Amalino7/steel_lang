use crate::scanner::span::Span;
use std::fmt::{Display, Formatter};

#[derive(Debug, Clone, PartialEq, Copy)]
pub struct Token<'src> {
    pub kind: TokenType,
    pub span: Span,
    pub(crate) lexeme: &'src str,
}

impl<'src> Token<'src> {
    pub fn new(token_type: TokenType, span: Span, lexeme: &'src str) -> Self {
        Self {
            kind: token_type,
            span,
            lexeme,
        }
    }

    /// The line the token starts on. `span.line` is the line it ends on, which differs for a multi-line string.
    pub fn start_line(&self) -> u32 {
        self.span.line - self.lexeme.matches('\n').count() as u32
    }
}

#[derive(Debug, Clone, Eq, PartialEq, Hash, Copy)]
pub enum TokenType {
    LeftParen,    // (
    RightParen,   // )
    LeftBrace,    // {
    RightBrace,   // }
    LeftBracket,  // [
    RightBracket, // ]
    Comma,
    Dot,
    Semicolon,
    Colon,
    Minus,
    Plus,
    Slash,
    Star,
    Question,         // ?
    QuestionDot,      // ?.
    QuestionParen,    // ?(
    QuestionQuestion, // ??

    // One or two character tokens.
    Bang,
    BangEqual,
    Equal,
    EqualEqual,
    Greater,
    GreaterEqual,
    Less,
    LessEqual,
    Arrow, // =>

    Percent,
    StarStar, // **

    // Assignment arithmetic operators.
    PlusEqual,
    MinusEqual,
    StarEqual,
    SlashEqual,
    PercentEqual,

    // Literals.
    Identifier,
    /// A full string without interpolation: `"abc"`.
    String,
    /// `"a${`: the start of an interpolated string, up to and including its first `${`.
    StringHead,
    /// `}b${`: from the `}` that ends an interpolation through the `${` that opens the next one.
    StringMid,
    /// `}c"`: from the `}` that ends the last interpolation through the closing `"`.
    StringTail,
    /// `"""..."""`
    RawString,
    Number,

    // Keywords.
    Try,
    And,
    Or,
    Is,
    If,
    Else,
    Func,
    Return,
    True,
    Nil,
    False,
    Let,
    While,
    Struct,
    Impl,
    Self_,
    Interface,
    Extern,
    Public,
    Import,
    As,

    Enum,
    Match,
    Pipe, // |

    // Reports errors.
    UnterminatedString,
    UnterminatedComment,
    UnterminatedRawString,
    UnexpectedSymbolError,

    // Must stay last and every variant fieldless: `TokenSet` is a bitset indexed by `kind as u32` (< 128).
    Eof,
}

/// Every reserved word and its token kind: the scanner's keyword table and the source of [`TokenType::is_keyword`].
pub(crate) const KEYWORDS: &[(&str, TokenType)] = &[
    ("try", TokenType::Try),
    ("and", TokenType::And),
    ("or", TokenType::Or),
    ("is", TokenType::Is),
    ("if", TokenType::If),
    ("else", TokenType::Else),
    ("true", TokenType::True),
    ("false", TokenType::False),
    ("func", TokenType::Func),
    ("return", TokenType::Return),
    ("let", TokenType::Let),
    ("while", TokenType::While),
    ("struct", TokenType::Struct),
    ("impl", TokenType::Impl),
    ("self", TokenType::Self_),
    ("interface", TokenType::Interface),
    ("extern", TokenType::Extern),
    ("nil", TokenType::Nil),
    ("enum", TokenType::Enum),
    ("match", TokenType::Match),
    ("import", TokenType::Import),
    ("public", TokenType::Public),
    ("as", TokenType::As),
];

/// What a lexer error token ran into the end of the file inside.
#[derive(Debug, Clone, PartialEq, Copy)]
pub enum Unterminated {
    String,
    RawString,
    BlockComment,
}

impl TokenType {
    pub fn is_keyword(self) -> bool {
        KEYWORDS.iter().any(|&(_, kind)| kind == self)
    }

    /// The construct an unterminated-construct error token ran to EOF in, `None` for every other token.
    pub fn unterminated(self) -> Option<Unterminated> {
        match self {
            TokenType::UnterminatedString => Some(Unterminated::String),
            TokenType::UnterminatedRawString => Some(Unterminated::RawString),
            TokenType::UnterminatedComment => Some(Unterminated::BlockComment),
            _ => None,
        }
    }
}

impl Display for TokenType {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        match self {
            TokenType::LeftParen => f.write_str("("),
            TokenType::RightParen => f.write_str(")"),
            TokenType::LeftBrace => f.write_str("{"),
            TokenType::RightBrace => f.write_str("}"),
            TokenType::LeftBracket => f.write_str("["),
            TokenType::RightBracket => f.write_str("]"),
            TokenType::Comma => f.write_str(","),
            TokenType::Dot => f.write_str("."),
            TokenType::Semicolon => f.write_str(";"),
            TokenType::Colon => f.write_str(":"),
            TokenType::Minus => f.write_str("-"),
            TokenType::Plus => f.write_str("+"),
            TokenType::Slash => f.write_str("/"),
            TokenType::Star => f.write_str("*"),
            TokenType::Bang => f.write_str("!"),
            TokenType::BangEqual => f.write_str("!="),
            TokenType::Equal => f.write_str("="),
            TokenType::EqualEqual => f.write_str("=="),
            TokenType::Greater => f.write_str(">"),
            TokenType::GreaterEqual => f.write_str(">="),
            TokenType::Less => f.write_str("<"),
            TokenType::LessEqual => f.write_str("<="),
            TokenType::Identifier => f.write_str("identifier"),
            TokenType::String => f.write_str("string"),
            TokenType::StringHead => f.write_str("string"),
            // Shown where the parser stopped, which is the `}` that starts them.
            TokenType::StringMid | TokenType::StringTail => f.write_str("}"),
            TokenType::RawString => f.write_str("raw string"),
            TokenType::Number => f.write_str("number"),
            TokenType::And => f.write_str("and"),
            TokenType::Or => f.write_str("or"),
            TokenType::If => f.write_str("if"),
            TokenType::Else => f.write_str("else"),
            TokenType::Func => f.write_str("func"),
            TokenType::Return => f.write_str("return"),
            TokenType::True => f.write_str("true"),
            TokenType::False => f.write_str("false"),
            TokenType::Let => f.write_str("let"),
            TokenType::While => f.write_str("while"),
            TokenType::UnterminatedComment => f.write_str("unterminated comment"),
            TokenType::UnterminatedString => f.write_str("unterminated string"),
            TokenType::UnterminatedRawString => f.write_str("unterminated raw string"),
            TokenType::UnexpectedSymbolError => f.write_str("unexpected symbol"),
            TokenType::PlusEqual => f.write_str("+="),
            TokenType::MinusEqual => f.write_str("-="),
            TokenType::StarEqual => f.write_str("*="),
            TokenType::SlashEqual => f.write_str("/="),
            TokenType::Eof => f.write_str("end of file"),
            TokenType::Struct => f.write_str("struct"),
            TokenType::Impl => f.write_str("impl"),
            TokenType::Self_ => f.write_str("self"),
            TokenType::Interface => f.write_str("interface"),
            TokenType::Extern => f.write_str("extern"),
            TokenType::Question => f.write_str("?"),
            TokenType::QuestionDot => f.write_str("?."),
            TokenType::QuestionQuestion => f.write_str("??"),
            TokenType::QuestionParen => f.write_str("?("),
            TokenType::Nil => f.write_str("nil"),
            TokenType::Enum => f.write_str("enum"),
            TokenType::Match => f.write_str("match"),
            TokenType::Pipe => f.write_str("|"),
            TokenType::Arrow => f.write_str("=>"),
            TokenType::Is => f.write_str("is"),
            TokenType::Try => f.write_str("try"),
            TokenType::Percent => f.write_str("%"),
            TokenType::PercentEqual => f.write_str("%="),
            TokenType::StarStar => f.write_str("**"),
            TokenType::Public => f.write_str("public"),
            TokenType::Import => f.write_str("import"),
            TokenType::As => f.write_str("as"),
        }
    }
}
