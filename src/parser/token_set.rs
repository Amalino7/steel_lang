use crate::parser::TokT;

/// A set of token kinds, one bit per kind.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub struct TokenSet(u128);

const _: () = assert!(
    (TokT::Eof as u32) < 128,
    "TokenSet holds at most 128 token kinds"
);

impl TokenSet {
    pub const EMPTY: TokenSet = TokenSet(0);

    pub const fn single(token: TokT) -> TokenSet {
        TokenSet(1 << (token as u32))
    }

    pub const fn many(tokens: &[TokT]) -> TokenSet {
        let mut result = Self::EMPTY;
        let mut i = 0;
        while i < tokens.len() {
            result = result.with(tokens[i]);
            i += 1;
        }
        result
    }

    pub const fn union(self, other: TokenSet) -> TokenSet {
        TokenSet(self.0 | other.0)
    }

    pub const fn with(self, token: TokT) -> TokenSet {
        self.union(Self::single(token))
    }

    pub const fn without(self, token: TokT) -> TokenSet {
        TokenSet(self.0 & !Self::single(token).0)
    }

    pub const fn contains(self, token: TokT) -> bool {
        self.0 & Self::single(token).0 != 0
    }

    pub const fn intersection(self, other: TokenSet) -> TokenSet {
        TokenSet(self.0 & other.0)
    }

    /// Every token of `self` is also in `other`.
    pub const fn is_subset(self, other: TokenSet) -> bool {
        self.0 & !other.0 == 0
    }
}

impl From<TokT> for TokenSet {
    fn from(token: TokT) -> Self {
        Self::single(token)
    }
}

impl<const N: usize> From<[TokT; N]> for TokenSet {
    fn from(tokens: [TokT; N]) -> Self {
        Self::many(&tokens)
    }
}

/// `tokens![Identifier, Self_]`: a [`TokenSet`] literal, usable in `const`.
macro_rules! tokens {
    ($($t:ident),* $(,)?) => {
        $crate::parser::token_set::TokenSet::many(&[$($crate::scanner::TokenType::$t),*])
    };
}
pub(crate) use tokens;
