use logos::Logos;

use pwcc_util::span::Span;

#[cfg(test)]
mod test;

#[derive(Debug, PartialEq, Clone, Logos)]
pub enum Token {
    #[token("break")]
    KeywordBreak,
    #[token("case")]
    KeywordCase,
    #[token("continue")]
    KeywordContinue,
    #[token("default")]
    KeywordDefault,
    #[token("do")]
    KeywordDo,
    #[token("else")]
    KeywordElse,
    #[token("extern")]
    KeywordExtern,
    #[token("for")]
    KeywordFor,
    #[token("goto")]
    KeywordGoto,
    #[token("if")]
    KeywordIf,
    #[token("int")]
    KeywordInt,
    #[token("long")]
    KeywordLong,
    #[token("return")]
    KeywordReturn,
    #[token("static")]
    KeywordStatic,
    #[token("switch")]
    KeywordSwitch,
    #[token("void")]
    KeywordVoid,
    #[token("while")]
    KeywordWhile,
    #[regex(r"[a-zA-Z_]\w*", |lex| Some(String::from(lex.slice())))]
    Ident(String),
    #[regex(r"[0-9]+[lL]", |lex| lex.slice().parse().ok())]
    ConstantLong(isize),
    #[regex(r"[0-9]+", |lex| lex.slice().parse().ok())]
    ConstantInt(isize),
    #[token("!=")]
    NotEqual,
    #[token("%=")]
    PercentEqual,
    #[token("&=")]
    AmpersandEqual,
    #[token("-=")]
    MinusEqual,
    #[token("/=")]
    ForwardSlashEqual,
    #[token("<<=")]
    LeftShiftEqual,
    #[token(">>=")]
    RightShiftEqual,
    #[token("*=")]
    StarEqual,
    #[token("+=")]
    PlusEqual,
    #[token("^=")]
    CaretEqual,
    #[token("|=")]
    PipeEqual,
    #[token("&&")]
    DoubleAmpersand,
    #[token("--")]
    Decrement,
    #[token("<<")]
    LeftShift,
    #[token("<=")]
    LessThanEqual,
    #[token("==")]
    DoubleEqual,
    #[token(">=")]
    GreaterThanEqual,
    #[token(">>")]
    RightShift,
    #[token("++")]
    Increment,
    #[token("||")]
    DoublePipe,
    #[token("!")]
    Exclamation,
    #[token("%")]
    Percent,
    #[token("&")]
    Ampersand,
    #[token(",")]
    Comma,
    #[token("-")]
    Minus,
    #[token("/")]
    ForwardSlash,
    #[token(":")]
    Colon,
    #[token(";")]
    Semicolon,
    #[token("<")]
    LessThan,
    #[token("=")]
    Equal,
    #[token(">")]
    GreaterThan,
    #[token("(")]
    OpenParen,
    #[token(")")]
    CloseParen,
    #[token("*")]
    Star,
    #[token("+")]
    Plus,
    #[token("?")]
    Question,
    #[token("^")]
    Caret,
    #[token("{")]
    OpenBrace,
    #[token("|")]
    Pipe,
    #[token("}")]
    CloseBrace,
    #[token("~")]
    Tilde,

    #[regex(r"\s+")]
    Whitespaces,
    #[end]
    EndOfFile,

    Error,
}

pub fn lex(source: &str) -> Vec<(Token, Span)> {
    Token::lexer(source)
        .spanned()
        .map(|(tok, span)| {
            let tok = match tok {
                Ok(tok) => tok,
                Err(()) => Token::Error,
            };
            (tok, span.into())
        })
        .collect()
}
