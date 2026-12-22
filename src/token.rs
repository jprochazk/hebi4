use logos::Logos as _;

use crate::span::Span;

pub fn tokenize(src: &str) -> Tokens<'_> {
    let lexer = Lexer::new(src);
    let mut tokens = Tokens::new(src);

    for token in lexer {
        tokens.append(token);
    }

    tokens
}

pub struct Tokens<'src> {
    src: &'src str,
    kind: Vec<TokenKind>,
    start: Vec<u32>,
}

impl<'src> Tokens<'src> {
    fn new(src: &'src str) -> Self {
        // shrug
        let capacity = src.len() / 7;
        Self {
            src,
            kind: Vec::with_capacity(capacity),
            start: Vec::with_capacity(capacity),
        }
    }

    fn append(&mut self, token: RawToken) {
        self.kind.push(token.kind);
        self.start.push(token.span.start);
    }

    #[inline]
    pub fn len(&self) -> usize {
        self.kind.len()
    }

    #[inline]
    pub fn cursor<'tokens>(&'tokens self) -> TokenCursor<'src, 'tokens> {
        TokenCursor {
            tokens: self,
            index: 0,
        }
    }

    #[inline]
    pub fn kind(&self, token: Token) -> TokenKind {
        if token.index() >= self.kind.len() {
            return TokenKind::Eof;
        }

        self.kind[token.index()]
    }

    #[inline]
    fn start(&self, token: Token) -> usize {
        if token.index() >= self.kind.len() {
            return self.src.len();
        }

        self.start[token.index()] as usize
    }

    #[inline]
    pub fn span(&self, token: Token) -> Span {
        let start = self.start(token);
        let kind = self.kind(token);
        let mut span = span(&self.src[start..], kind);
        span.start += start as u32;
        span.end += start as u32;
        span
    }

    #[inline]
    pub fn lexeme(&self, token: Token) -> &'src str {
        let start = self.start(token);
        let kind = self.kind(token);
        lexeme(&self.src[start..], kind)
    }

    #[inline]
    pub fn span_lexeme(&self, span: Span) -> &'src str {
        &self.src[span]
    }

    #[inline]
    pub fn debug<'tokens>(&'tokens self, token: Token) -> DebugToken<'src, 'tokens> {
        DebugToken {
            tokens: self,
            token,
        }
    }
}

impl<'src> std::fmt::Debug for Tokens<'src> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let mut list = f.debug_list();
        for token in self.cursor() {
            list.entry(&self.debug(token));
        }
        list.finish()
    }
}

pub struct DebugToken<'src, 'tokens> {
    tokens: &'tokens Tokens<'src>,
    token: Token,
}

impl<'src, 'tokens> std::fmt::Debug for DebugToken<'src, 'tokens> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let kind = self.tokens.kind(self.token);
        let span = self.tokens.span(self.token);
        let lexeme = self.tokens.lexeme(self.token);

        write!(f, "{kind:?}({lexeme:?}, {span})")
    }
}

struct Lexer<'src> {
    inner: logos::SpannedIter<'src, TokenKind>,
}

impl<'src> Lexer<'src> {
    pub fn new(src: &'src str) -> Self {
        Self {
            inner: TokenKind::lexer(src).spanned(),
        }
    }
}

#[derive(Clone, Copy)]
struct RawToken {
    kind: TokenKind,
    span: Span,
}

impl<'src> Iterator for Lexer<'src> {
    type Item = RawToken;

    fn next(&mut self) -> Option<Self::Item> {
        let (kind, span) = self.inner.next()?;
        let kind = kind.unwrap_or_else(|_| TokenKind::Error);
        Some(RawToken {
            kind,
            span: span.into(),
        })
    }
}

fn tokenize_one(src: &str, kind: TokenKind) -> RawToken {
    match TokenKind::lexer(src).spanned().next() {
        Some((Ok(lexed_kind), span)) => {
            debug_assert!(
                kind == lexed_kind,
                "expected {kind:?}, got {lexed_kind:?} at {}",
                Span::from(span)
            );
            RawToken {
                kind: lexed_kind,
                span: span.into(),
            }
        }
        Some((Err(_), span)) => {
            debug_assert!(
                kind == TokenKind::Error,
                "got {kind:?} at {}",
                Span::from(span)
            );
            RawToken {
                kind: TokenKind::Error,
                span: span.into(),
            }
        }
        None => {
            debug_assert!(kind == TokenKind::Eof);
            RawToken {
                kind: TokenKind::Eof,
                span: Span::empty(),
            }
        }
    }
}

fn span(src: &str, kind: TokenKind) -> Span {
    tokenize_one(src, kind).span
}

fn lexeme(src: &str, kind: TokenKind) -> &str {
    match kind {
        kind @ (TokenKind::Error
        | TokenKind::Ident
        | TokenKind::Integer
        | TokenKind::Float
        | TokenKind::String) => &src[tokenize_one(src, kind).span],

        kind => kind.bare_lexeme(),
    }
}

#[rustfmt::skip]
macro_rules! t {
    (let) => ($crate::token::TokenKind::Let);
    (fn) => ($crate::token::TokenKind::Fn);
    (do) => ($crate::token::TokenKind::Do);
    (loop) => ($crate::token::TokenKind::Loop);
    (while) => ($crate::token::TokenKind::While);
    (for) => ($crate::token::TokenKind::For);
    (in) => ($crate::token::TokenKind::In);
    (return) => ($crate::token::TokenKind::Return);
    (break) => ($crate::token::TokenKind::Break);
    (continue) => ($crate::token::TokenKind::Continue);
    (if) => ($crate::token::TokenKind::If);
    (else) => ($crate::token::TokenKind::Else);
    (import) => ($crate::token::TokenKind::Import);
    (from) => ($crate::token::TokenKind::From);
    (as) => ($crate::token::TokenKind::As);
    ("(") => ($crate::token::TokenKind::ParenL);
    (")") => ($crate::token::TokenKind::ParenR);
    ("{") => ($crate::token::TokenKind::BraceL);
    ("}") => ($crate::token::TokenKind::BraceR);
    ("[") => ($crate::token::TokenKind::BracketL);
    ("]") => ($crate::token::TokenKind::BracketR);
    (.) => ($crate::token::TokenKind::Dot);
    (,) => ($crate::token::TokenKind::Comma);
    (:) => ($crate::token::TokenKind::Colon);
    (=) => ($crate::token::TokenKind::Eq);
    (..) => ($crate::token::TokenKind::DotDot);
    (..=) => ($crate::token::TokenKind::DotDotEq);
    (+=) => ($crate::token::TokenKind::PlusEq);
    (-=) => ($crate::token::TokenKind::MinusEq);
    (*=) => ($crate::token::TokenKind::StarEq);
    (/=) => ($crate::token::TokenKind::SlashEq);
    (%=) => ($crate::token::TokenKind::PercentEq);
    (or) => ($crate::token::TokenKind::Or);
    (and) => ($crate::token::TokenKind::And);
    (==) => ($crate::token::TokenKind::EqEq);
    (!=) => ($crate::token::TokenKind::NotEq);
    (>) => ($crate::token::TokenKind::Gt);
    (>=) => ($crate::token::TokenKind::Ge);
    (<) => ($crate::token::TokenKind::Lt);
    (<=) => ($crate::token::TokenKind::Le);
    (+) => ($crate::token::TokenKind::Plus);
    (-) => ($crate::token::TokenKind::Minus);
    (*) => ($crate::token::TokenKind::Star);
    (/) => ($crate::token::TokenKind::Slash);
    (%) => ($crate::token::TokenKind::Percent);
    (not) => ($crate::token::TokenKind::Not);

    (ident) => ($crate::token::TokenKind::Ident);
    (int) => ($crate::token::TokenKind::Integer);
    (float) => ($crate::token::TokenKind::Float);
    (str) => ($crate::token::TokenKind::String);
    (true) => ($crate::token::TokenKind::True);
    (false) => ($crate::token::TokenKind::False);
    (nil) => ($crate::token::TokenKind::Nil);

    (EOF) => ($crate::token::TokenKind::Eof);
}

pub struct TokenCursor<'src, 'tokens> {
    tokens: &'tokens Tokens<'src>,
    index: usize,
}

impl<'src, 'tokens> TokenCursor<'src, 'tokens> {
    #[inline]
    pub fn tokens(&self) -> &'tokens Tokens<'src> {
        self.tokens
    }

    #[inline]
    pub fn kind(&self, token: Token) -> TokenKind {
        self.tokens.kind(token)
    }

    #[inline]
    pub fn lexeme(&self, token: Token) -> &'src str {
        self.tokens.lexeme(token)
    }

    #[inline]
    pub fn span(&self, token: Token) -> Span {
        self.tokens.span(token)
    }

    #[inline]
    pub fn advance(&mut self) {
        let _ = self.next();
    }

    #[inline]
    pub fn current(&self) -> Token {
        Token(self.index as u32)
    }

    #[inline]
    pub fn peek(&self) -> Token {
        Token((self.index + 1) as u32)
    }

    #[inline]
    pub fn prev(&self) -> Token {
        Token(self.index.wrapping_sub(1) as u32)
    }
}

impl<'src, 'tokens> Iterator for TokenCursor<'src, 'tokens> {
    type Item = Token;

    #[inline]
    fn next(&mut self) -> Option<Self::Item> {
        if self.index == self.tokens.len() {
            return None;
        }

        let token = self.current();
        self.index += 1;
        Some(token)
    }
}

#[derive(Clone, Copy)]
pub struct Token(u32);

impl Token {
    #[inline]
    fn index(&self) -> usize {
        self.0 as usize
    }
}

// When adding a new kind of token, consider if it should be
// added to `src/parser.rs@can_begin_expr`

#[derive(Debug, Clone, Copy, PartialEq, Eq, logos::Logos)]
pub enum TokenKind {
    #[token("let")]
    Let,
    #[token("fn")]
    Fn,
    #[token("do")]
    Do,
    #[token("loop")]
    Loop,
    #[token("while")]
    While,
    #[token("for")]
    For,
    #[token("in")]
    In,
    #[token("return")]
    Return,
    #[token("break")]
    Break,
    #[token("continue")]
    Continue,
    #[token("if")]
    If,
    #[token("else")]
    Else,
    #[token("import")]
    Import,
    #[token("from")]
    From,
    #[token("as")]
    As,

    #[token("(")]
    ParenL,
    #[token(")")]
    ParenR,
    #[token("{")]
    BraceL,
    #[token("}")]
    BraceR,
    #[token("[")]
    BracketL,
    #[token("]")]
    BracketR,
    #[token(".")]
    Dot,
    #[token("..")]
    DotDot,
    #[token("..=")]
    DotDotEq,
    #[token(",")]
    Comma,
    #[token(":")]
    Colon,

    #[token("=")]
    Eq,
    #[token("+=")]
    PlusEq,
    #[token("-=")]
    MinusEq,
    #[token("*=")]
    StarEq,
    #[token("/=")]
    SlashEq,
    #[token("%=")]
    PercentEq,
    #[token("or")]
    Or,
    #[token("and")]
    And,
    #[token("==")]
    EqEq,
    #[token("!=")]
    NotEq,
    #[token(">")]
    Gt,
    #[token(">=")]
    Ge,
    #[token("<")]
    Lt,
    #[token("<=")]
    Le,
    #[token("+")]
    Plus,
    #[token("-")]
    Minus,
    #[token("*")]
    Star,
    #[token("/")]
    Slash,
    #[token("%")]
    Percent,
    #[token("not")]
    Not,

    #[regex(r"[a-zA-Z_0-9]+", is_valid_ident, priority = 1)]
    Ident,
    #[regex(r"[0-9]+(_?[0-9])*", is_valid_int, priority = 100)]
    Integer,
    #[regex(r"[0-9]+(\.[0-9]+)?([Ee][+-]?[0-9]*)?", is_valid_float, priority = 10)]
    Float,
    #[regex(r#""([^"\\]|\\.)*""#)]
    String,
    #[token("true")]
    True,
    #[token("false")]
    False,
    #[token("nil")]
    Nil,

    #[regex(r"\t+")]
    Tabs,
    #[regex(r"[ \r\n\f]+", logos::skip)]
    Whitespace,

    #[regex(r"//[^\n]*", logos::skip)]
    Comment,
    #[regex(r"#![^\n]*", logos::skip)]
    Shebang,

    Error,
    Eof,
}

fn is_valid_ident(lexer: &logos::Lexer<TokenKind>) -> bool {
    !lexer.slice().as_bytes().first().is_some_and(u8::is_ascii_digit)
}

fn is_valid_int(lexer: &logos::Lexer<TokenKind>) -> bool {
    let slice = lexer.slice();
    !(slice.len() > 1 && slice.starts_with('0'))
}

fn is_valid_float(lexer: &logos::Lexer<TokenKind>) -> bool {
    let slice = lexer.slice().as_bytes();
    if slice.first() == Some(&b'0') && slice.get(1).is_some_and(u8::is_ascii_digit) {
        return false;
    }
    if slice.contains(&b'e') || slice.contains(&b'E') {
        return slice.last().is_some_and(u8::is_ascii_digit);
    }
    true
}

impl TokenKind {
    pub fn bare_lexeme(self) -> &'static str {
        match self {
            TokenKind::Let => "let",
            TokenKind::Fn => "fn",
            TokenKind::Do => "do",
            TokenKind::Loop => "loop",
            TokenKind::While => "while",
            TokenKind::For => "for",
            TokenKind::In => "in",
            TokenKind::Return => "return",
            TokenKind::Break => "break",
            TokenKind::Continue => "continue",
            TokenKind::If => "if",
            TokenKind::Else => "else",
            TokenKind::Import => "import",
            TokenKind::From => "from",
            TokenKind::As => "as",
            TokenKind::ParenL => "(",
            TokenKind::ParenR => ")",
            TokenKind::BraceL => "{",
            TokenKind::BraceR => "}",
            TokenKind::BracketL => "[",
            TokenKind::BracketR => "]",
            TokenKind::Dot => ".",
            TokenKind::DotDot => "..",
            TokenKind::DotDotEq => "..=",
            TokenKind::Comma => ",",
            TokenKind::Colon => ":",
            TokenKind::Eq => "=",
            TokenKind::PlusEq => "+=",
            TokenKind::MinusEq => "-=",
            TokenKind::StarEq => "*=",
            TokenKind::SlashEq => "/=",
            TokenKind::PercentEq => "%=",
            TokenKind::Or => "or",
            TokenKind::And => "and",
            TokenKind::EqEq => "==",
            TokenKind::NotEq => "!=",
            TokenKind::Gt => ">",
            TokenKind::Ge => ">=",
            TokenKind::Lt => "<",
            TokenKind::Le => "<=",
            TokenKind::Plus => "+",
            TokenKind::Minus => "-",
            TokenKind::Star => "*",
            TokenKind::Slash => "/",
            TokenKind::Percent => "%",
            TokenKind::Not => "not",
            TokenKind::True => "true",
            TokenKind::False => "false",
            TokenKind::Nil => "nil",
            TokenKind::Tabs => "\t",

            TokenKind::Whitespace => "<space>",
            TokenKind::Comment => "<comment>",
            TokenKind::Shebang => "<shebang>",
            TokenKind::Ident => "<ident>",
            TokenKind::Integer => "<int>",
            TokenKind::Float => "<float>",
            TokenKind::String => "<string>",
            TokenKind::Error => "<error>",
            TokenKind::Eof => "<eof>",
        }
    }
}

#[cfg(test)]
mod tests;
