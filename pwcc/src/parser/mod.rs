use std::collections::BTreeMap;
use std::fmt::Debug;
use std::iter::once;

use functional::Semigroup;
use pwcc_util::Boxable;
use pwcc_util::parse_choices;
use pwcc_util::parse_multiple;
use pwcc_util::parse_plus;
use pwcc_util::parse_times;
use pwcc_util::parse_token;
use pwcc_util::parser::FromTokens;
use pwcc_util::parser::ToTokens;
use pwcc_util::parser::as_cloneable;
use pwcc_util::span::Span;
use pwcc_util::span::Spanned;
use pwcc_util::spanned_empty;

use crate::lexer::Token;
use crate::parser::helpers::CommaDelimited;

mod helpers;

pub type ParseError = pwcc_util::parser::error::ParseError<Token>;

#[cfg(test)]
mod test;
#[cfg(test)]
mod test_errors;

pub trait TypeState: Debug + Sized {
    #[cfg(test)]
    type Type<'a>: Debug + Sized + PartialEq;

    #[cfg(not(test))]
    type Type<'a>: Debug + Sized;
}

#[derive(Debug)]
#[cfg_attr(test, derive(PartialEq))]
pub struct Untyped;
impl TypeState for Untyped {
    type Type<'a> = ();
}

#[derive(Debug)]
#[cfg_attr(test, derive(PartialEq))]
pub struct Typed;
impl TypeState for Typed {
    type Type<'a> = TypeSpecifier;
}

// TODO: I probably should make it so the enums are not so huge sometimes...
// #[functional_macros::ast(typeclasses = [Functor, TryFunctor, VisitMut])]
mod ast {
    use super::*;

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub struct Program<'a, S: TypeState> {
        pub declarations: Vec<Declaration<'a, S>>,
        pub span: Span,
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub enum Declaration<'a, S: TypeState> {
        Var(VarDecl<'a, S>),
        Function(FunctionDecl<'a, S>),
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub struct VarDecl<'a, S: TypeState> {
        pub ty: TypeAndStorage,
        pub name: (String, Span),
        pub init: Initializer<'a, S>,
        pub span: Span,
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub enum Initializer<'a, S: TypeState> {
        Declared(Span),
        Defined(Exp<'a, S>, Span),
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    #[include()]
    pub struct FunctionDecl<'a, S: TypeState> {
        pub ty: TypeAndStorage,
        pub name: (String, Span),
        pub args: FunctionDeclArgs,
        pub body: FunctionBody<'a, S>,
        pub span: Span,
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub enum FunctionDeclArgs {
        Void(Span),
        DeclArgs(CommaDelimited<DeclArg>),
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub enum TypeSpecifier {
        Int(Span),
        Long(Span),
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub struct DeclArg {
        pub ty: TypeSpecifier,
        pub name: (String, Span),
        pub span: Span,
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub enum FunctionBody<'a, S: TypeState> {
        Declared(Span),
        Defined(Block<'a, S>),
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub enum StorageClass {
        Static(Span),
        Extern(Span),
    }

    /// Just Storage for now, because everything is still int-typed.
    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub struct TypeAndStorage {
        pub ty: TypeSpecifier,
        pub storage: Option<StorageClass>,
        pub span: Span,
    }

    #[include()]
    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub struct Block<'a, S: TypeState> {
        pub items: Vec<BlockItem<'a, S>>,
        pub span: Span,
    }

    #[include()]
    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub enum BlockItem<'a, S: TypeState> {
        Statement(Box<Statement<'a, S>>),
        Declaration(Box<Declaration<'a, S>>),
    }

    #[include()]
    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub enum Statement<'a, S: TypeState> {
        ReturnStmt(Box<ReturnStmt<'a, S>>),
        ExpressionStmt(Box<ExpressionStmt<'a, S>>),
        IfStmt(Box<IfStmt<'a, S>>),
        BreakStmt(Box<BreakStmt>),
        ContinueStmt(Box<ContinueStmt>),
        WhileStmt(Box<WhileStmt<'a, S>>),
        DoWhileStmt(Box<DoWhileStmt<'a, S>>),
        ForStmt(Box<ForStmt<'a, S>>),
        SwitchStmt(Box<SwitchStmt<'a, S>>),
        Block(Box<Block<'a, S>>),
        LabelStmt(Box<LabelStmt<'a, S>>),
        GotoStmt(Box<GotoStmt>),
        NullStmt(Box<NullStmt>),
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub struct ReturnStmt<'a, S: TypeState> {
        pub exp: Exp<'a, S>,
        pub span: Span,
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub struct ExpressionStmt<'a, S: TypeState> {
        pub exp: Exp<'a, S>,
        pub span: Span,
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub struct IfStmt<'a, S: TypeState> {
        pub guard: Exp<'a, S>,
        pub body_true: Statement<'a, S>,
        pub body_false: Option<Statement<'a, S>>,
        pub span: Span,
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub struct SwitchStmt<'a, S: TypeState> {
        pub ctx: Option<SwitchContext>,
        pub label: Option<LoopLabel>,
        pub case: Exp<'a, S>,
        pub body: Statement<'a, S>,
        pub span: Span,
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub struct BreakStmt {
        pub label: Option<LoopLabel>,
        pub span: Span,
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub struct ContinueStmt {
        pub label: Option<LoopLabel>,
        pub span: Span,
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub struct WhileStmt<'a, S: TypeState> {
        pub label: Option<LoopLabel>,
        pub guard: Exp<'a, S>,
        pub body: Statement<'a, S>,
        pub span: Span,
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub struct DoWhileStmt<'a, S: TypeState> {
        pub body: Statement<'a, S>,
        pub label: Option<LoopLabel>,
        pub guard: Exp<'a, S>,
        pub span: Span,
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub struct ForStmt<'a, S: TypeState> {
        pub label: Option<LoopLabel>,
        pub init: ForInit<'a, S>,
        pub exp1: Option<Exp<'a, S>>,
        pub exp2: Option<Exp<'a, S>>,
        pub body: Statement<'a, S>,
        pub span: Span,
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub enum ForInit<'a, S: TypeState> {
        Decl(VarDecl<'a, S>),
        Exp(Option<Exp<'a, S>>),
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub struct LabelStmt<'a, S: TypeState> {
        pub label: Label<'a, S>,
        pub stmt: Statement<'a, S>,
        pub span: Span,
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub enum Label<'a, S: TypeState> {
        Raw(RawLabel),
        Case(CaseLabel<'a, S>),
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub struct RawLabel {
        pub label: (String, Span),
        pub span: Span,
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub struct GotoStmt {
        pub label: (String, Span),
        pub span: Span,
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub struct NullStmt {
        pub span: Span,
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub enum PrefixOp {
        Minus(Span),
        BitNot(Span),
        LogicNot(Span),
        Increment(Span),
        Decrement(Span),
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub enum PostfixOp {
        Increment(Span),
        Decrement(Span),
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub enum UnaryOp {
        Prefix(PrefixOp),
        Postfix(PostfixOp),
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub enum BinaryOp {
        // Arithmetic operators
        Plus(Span),
        Minus(Span),
        Times(Span),
        Divide(Span),
        Mod(Span),
        // Bitwise operators
        LeftShift(Span),
        RightShift(Span),
        BitAnd(Span),
        BitOr(Span),
        BitXor(Span),
        // Logical operators
        LogicAnd(Span),
        LogicOr(Span),
        Equal(Span),
        NotEqual(Span),
        LessThan(Span),
        LessThanEqual(Span),
        GreaterThan(Span),
        GreaterThanEqual(Span),
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub enum AssignmentOp {
        // Standard assignment
        Equal(Span),
        // Arithmetic assignment
        PlusEqual(Span),
        MinusEqual(Span),
        TimesEqual(Span),
        DivideEqual(Span),
        ModEqual(Span),
        // Bitwise assignment
        LeftShiftEqual(Span),
        RightShiftEqual(Span),
        BitAndEqual(Span),
        BitOrEqual(Span),
        BitXorEqual(Span),
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub enum BinaryTok {
        BinaryOp(BinaryOp),
        AssignmentOp(AssignmentOp),
        TernaryQuestion(Span),
    }

    #[derive(Debug)]
    #[cfg_attr(test, derive(PartialEq))]
    pub struct ExpType<'a, S: TypeState>(pub S::Type<'a>);

    /// Exp is special, since its AST doesn't exactly correspond with the grammar, so we define it
    /// separately
    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    #[include()]
    pub enum Exp<'a, S: TypeState> {
        Constant {
            constant: Constant,
            span: Span,
            ty: ExpType<'a, S>,
        },
        Cast {
            target_ty: TypeSpecifier,
            exp: Box<Exp<'a, S>>,
            span: Span,
            ty: ExpType<'a, S>,
        },
        Var {
            // I don't really want to do this, but to get unused variables to work right, I have no
            // other choice unfortunately...
            ident: String,
            span: Span,
            ty: ExpType<'a, S>,
        },
        Unary {
            op: UnaryOp,
            exp: Box<Exp<'a, S>>,
            span: Span,
            ty: ExpType<'a, S>,
        },
        Binary {
            lhs: Box<Exp<'a, S>>,
            op: BinaryOp,
            rhs: Box<Exp<'a, S>>,
            span: Span,
            ty: ExpType<'a, S>,
        },
        Ternary {
            condition: Box<Exp<'a, S>>,
            true_case: Box<Exp<'a, S>>,
            false_case: Box<Exp<'a, S>>,
            span: Span,
            ty: ExpType<'a, S>,
        },
        Assignment {
            lhs: Box<Exp<'a, S>>, // Semantic analysis ensures this is a proper LValue
            op: AssignmentOp,
            rhs: Box<Exp<'a, S>>,
            span: Span,
            ty: ExpType<'a, S>,
        },
        FunctionCall {
            ident: (String, Span),
            args: CommaDelimited<Exp<'a, S>>,
            span: Span,
            ty: ExpType<'a, S>,
        },
    }

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub enum Constant {
        Int(isize, Span),
        Long(isize, Span),
    }

    // Similarly for LoopLabel; we don't want to be able to parse them, but we do want to be able
    // to represent them.
    #[derive(Debug)]
    #[cfg_attr(test, derive(PartialEq))]
    pub struct LoopLabel(pub String);

    #[derive(Debug, Spanned)]
    #[cfg_attr(test, derive(PartialEq))]
    pub enum CaseLabel<'a, S: TypeState> {
        Case(Exp<'a, S>),
        Default(Span),
        Labeled(String, Span),
    }
    // Maps the constant-evaluated case value (if applicable) to the case it should jump to if the
    // value matches.
    #[derive(Debug)]
    #[cfg_attr(test, derive(PartialEq))]
    pub struct SwitchContext(pub BTreeMap<Option<isize>, (String, Span)>);
}
pub use ast::*;

/// Helper to define nodes that should not be parsed normally.
macro_rules! unparseable {
    ($node: ident) => {
        impl FromTokens<Token, ParseError> for $node {
            fn from_tokens<'a>(
                _ts: &mut impl pwcc_util::parser::CloneableIterator<Item = (&'a Token, Span)>,
            ) -> Result<Self, ParseError>
            where
                Token: 'a,
            {
                Err(ParseError::NoMatches {
                    span: Span::empty(),
                })
            }
        }
    };
}
parse_times!(Program<'static, Untyped>: *<declarations: Vec<Declaration<'static, Untyped>>>);
parse_plus!(Declaration<'static, Untyped>:
    +<VarDecl>: Var,
    +<FunctionDecl>: Function,
);
parse_times!(VarDecl<'static, Untyped>: *<ty: TypeAndStorage> *{name: Ident(_ = String)} *<init: Initializer<'static, Untyped>>);

impl FromTokens<Token, ParseError> for Initializer<'static, Untyped> {
    fn from_tokens<'a>(
        ts: &mut impl pwcc_util::parser::CloneableIterator<Item = (&'a Token, Span)>,
    ) -> Result<Self, ParseError>
    where
        Token: 'a,
    {
        parse_choices!(
            ts,
            Err(ParseError::NoMatches {
                span: Span::empty()
            }),
            |iter| {
                let mut span = Span::empty();
                parse_token!(iter, span, Semicolon)?;
                Ok(Initializer::Declared(span))
            },
            |iter| {
                let mut span = Span::empty();
                parse_multiple!(&mut iter, span, {
                    *Equal *<exp: Exp> *Semicolon
                });
                Ok(Initializer::Defined(exp, span))
            },
        )
    }
}

impl<'a, S: TypeState> ToTokens<Token> for Initializer<'a, S> {
    fn to_tokens(self) -> impl Iterator<Item = Token> {
        use Token::*;
        let out: Box<dyn Iterator<Item = Token>> = match self {
            Initializer::Declared(_) => Box::new(once(Semicolon)),
            Initializer::Defined(exp, _) => {
                Box::new(once(Equal).chain(exp.to_tokens()).chain(once(Semicolon)))
            }
        };
        out
    }
}

parse_times!(FunctionDecl<'static, Untyped>:
    *<ty: TypeAndStorage> *{name: Ident(_ = String)} *OpenParen *<args: FunctionDeclArgs> *CloseParen
        *<body: FunctionBody<'static, Untyped>>
);
parse_plus!(FunctionDeclArgs:
    +KeywordVoid: Void,
    +<CommaDelimited<DeclArg>>: DeclArgs,
);

impl FunctionDeclArgs {
    pub fn num_args(&self) -> usize {
        match self {
            FunctionDeclArgs::Void(_) => 0,
            FunctionDeclArgs::DeclArgs(args) => args.0.len(),
        }
    }
}

impl IntoIterator for FunctionDeclArgs {
    type Item = DeclArg;
    type IntoIter = <Vec<Self::Item> as IntoIterator>::IntoIter;

    fn into_iter(self) -> Self::IntoIter {
        match self {
            FunctionDeclArgs::Void(_) => vec![].into_iter(),
            FunctionDeclArgs::DeclArgs(args) => args.0.into_iter(),
        }
    }
}

impl FunctionDeclArgs {
    pub fn iter(&self) -> std::slice::Iter<'_, DeclArg> {
        match self {
            FunctionDeclArgs::Void(_) => [].iter(),
            FunctionDeclArgs::DeclArgs(args) => args.0.iter(),
        }
    }
}

parse_times!(DeclArg: *<ty: TypeSpecifier> *{name: Ident(_ = String)});
parse_plus!(FunctionBody<'static, Untyped>:
    +Semicolon: Declared,
    +<Block<'static, Untyped>>: Defined,
);

#[derive(Spanned)]
enum Specifier {
    Type(RawTypeSpecifier),
    Storage(StorageClass),
}
parse_plus!(Specifier:
    +<RawTypeSpecifier>: Type,
    +<StorageClass>: Storage,
);

#[derive(Spanned)]
enum RawTypeSpecifier {
    Int(Span),
    Long(Span),
}
parse_plus!(RawTypeSpecifier:
    +KeywordInt: Int,
    +KeywordLong: Long,
);

impl TypeSpecifier {
    fn of_raw(raw_tys: Vec<RawTypeSpecifier>, span: Span) -> Result<Self, ParseError> {
        use RawTypeSpecifier::*;
        match &raw_tys[..] {
            [Int(_)] => Ok(TypeSpecifier::Int(span)),
            [Long(_)] | [Long(_), Int(_)] | [Int(_), Long(_)] => Ok(TypeSpecifier::Long(span)),
            [] => Err(ParseError::MissingToken {
                expected: Token::KeywordInt,
            }),
            _ => Err(ParseError::NoMatches { span }),
        }
    }

    fn to_raw(self) -> RawTypeSpecifier {
        match self {
            TypeSpecifier::Int(span) => RawTypeSpecifier::Int(span),
            TypeSpecifier::Long(span) => RawTypeSpecifier::Long(span),
        }
    }
}

impl FromTokens<Token, ParseError> for TypeSpecifier {
    fn from_tokens<'a>(
        ts: &mut impl pwcc_util::parser::CloneableIterator<Item = (&'a Token, Span)>,
    ) -> Result<Self, ParseError>
    where
        Token: 'a,
    {
        let mut iter = ts.clone();
        let mut span = Span::empty();
        parse_multiple!(&mut iter, span, { *<raw_tys: Vec<RawTypeSpecifier>> });
        let ty = TypeSpecifier::of_raw(raw_tys, span)?;

        *ts = iter;
        Ok(ty)
    }
}

impl ToTokens<Token> for TypeSpecifier {
    fn to_tokens(self) -> impl Iterator<Item = Token> {
        self.to_raw().to_tokens()
    }
}

parse_plus!(StorageClass:
    +KeywordStatic: Static,
    +KeywordExtern: Extern,
);

impl StorageClass {
    fn of_raw(raw_storage: Vec<StorageClass>, span: Span) -> Result<Option<Self>, ParseError> {
        if raw_storage.len() > 1 {
            Err(ParseError::NoMatches { span })
        } else {
            Ok(raw_storage.into_iter().next())
        }
    }
}

impl FromTokens<Token, ParseError> for TypeAndStorage {
    fn from_tokens<'a>(
        ts: &mut impl pwcc_util::parser::CloneableIterator<Item = (&'a Token, Span)>,
    ) -> Result<Self, ParseError>
    where
        Token: 'a,
    {
        let mut iter = ts.clone();
        let mut span = Span::empty();

        parse_multiple!(&mut iter, span, { *<specifiers: Vec<Specifier>> });

        let mut raw_tys = Vec::<RawTypeSpecifier>::new();
        let mut raw_storage = Vec::<StorageClass>::new();

        let mut ty_span = Span::empty();
        let mut storage_span = Span::empty();
        for specifier in specifiers.into_iter() {
            match specifier {
                Specifier::Type(type_specifier) => {
                    ty_span.sconcat(type_specifier.span());
                    raw_tys.push(type_specifier);
                }
                Specifier::Storage(storage) => {
                    storage_span.sconcat(storage.span());
                    raw_storage.push(storage);
                }
            }
        }

        let ty = TypeSpecifier::of_raw(raw_tys, ty_span)?;
        let storage = StorageClass::of_raw(raw_storage, storage_span)?;

        *ts = iter;
        Ok(TypeAndStorage { ty, storage, span })
    }
}

impl ToTokens<Token> for TypeAndStorage {
    fn to_tokens(self) -> impl Iterator<Item = Token> {
        self.storage.to_tokens().chain(once(Token::KeywordInt))
    }
}

parse_times!(Block<'static, Untyped>: *OpenBrace *<items: Vec<BlockItem<'static, Untyped>>> *CloseBrace);
parse_plus!(BlockItem<'static, Untyped>:
    +<Box<Statement<'static, Untyped>>>: Statement,
    +<Box<Declaration>>: Declaration,
);
parse_plus!(Statement<'static, Untyped>:
    +<Box<ReturnStmt>>: ReturnStmt,
    +<Box<ExpressionStmt>>: ExpressionStmt,
    +<Box<IfStmt>>: IfStmt,
    +<Box<BreakStmt>>: BreakStmt,
    +<Box<ContinueStmt>>: ContinueStmt,
    +<Box<WhileStmt>>: WhileStmt,
    +<Box<DoWhileStmt>>: DoWhileStmt,
    +<Box<ForStmt>>: ForStmt,
    +<Box<SwitchStmt>>: SwitchStmt,
    +<Box<Block>>: Block,
    +<Box<LabelStmt>>: LabelStmt,
    +<Box<GotoStmt>>: GotoStmt,
    +<Box<NullStmt>>: NullStmt,
);
parse_times!(ReturnStmt<'static, Untyped>: *KeywordReturn *<exp: Exp> *Semicolon);
parse_times!(ExpressionStmt<'static, Untyped>: *<exp: Exp> *Semicolon);

impl FromTokens<Token, ParseError> for IfStmt<'static, Untyped> {
    fn from_tokens<'a>(
        ts: &mut impl pwcc_util::parser::CloneableIterator<Item = (&'a Token, Span)>,
    ) -> Result<Self, ParseError>
    where
        Token: 'a,
    {
        let mut span = Span::empty();
        parse_multiple!(ts, span, {
            *KeywordIf *OpenParen *<guard: Exp> *CloseParen *<body_true: Statement>
        });

        let mut iter = ts.clone();
        let body_false = (|| -> Result<_, ParseError> {
            parse_multiple!(&mut iter, span, {
                *KeywordElse *<body_false: Statement>
            });
            *ts = iter;
            Ok(body_false)
        })()
        .ok();

        Ok(IfStmt {
            guard,
            body_true,
            body_false,
            span,
        })
    }
}

impl ToTokens<Token> for IfStmt<'static, Untyped> {
    fn to_tokens(self) -> impl Iterator<Item = Token> {
        use Token::*;
        let IfStmt {
            guard,
            body_true,
            body_false,
            span: _,
        } = self;
        once(KeywordIf)
            .chain(once(OpenParen))
            .chain(guard.to_tokens())
            .chain(once(CloseParen))
            .chain(body_true.to_tokens())
            .chain({
                let out: Box<dyn Iterator<Item = Token>> = match body_false {
                    Some(body) => Box::new(once(KeywordElse).chain(body.to_tokens())),
                    None => Box::new(std::iter::empty()),
                };
                out
            })
    }
}

parse_times!(SwitchStmt<'static, Untyped>: *KeywordSwitch *<ctx: Option<SwitchContext>> *<label: Option<LoopLabel>> *OpenParen *<case: Exp> *CloseParen *<body: Statement>);
parse_times!(BreakStmt: *KeywordBreak *<label: Option<LoopLabel>> *Semicolon);
parse_times!(ContinueStmt: *KeywordContinue *<label: Option<LoopLabel>> *Semicolon);
parse_times!(WhileStmt<'static, Untyped>: *KeywordWhile *<label: Option<LoopLabel>> *OpenParen *<guard: Exp> *CloseParen *<body: Statement>);
parse_times!(DoWhileStmt<'static, Untyped>: *KeywordDo *<body: Statement> *KeywordWhile *<label: Option<LoopLabel>> *OpenParen *<guard: Exp> *CloseParen *Semicolon);
parse_times!(ForStmt<'static, Untyped>: *KeywordFor *<label: Option<LoopLabel>> *OpenParen *<init: ForInit> *<exp1: Option<Exp>> *Semicolon *<exp2: Option<Exp>> *CloseParen *<body: Statement>);

impl FromTokens<Token, ParseError> for ForInit<'static, Untyped> {
    fn from_tokens<'a>(
        ts: &mut impl pwcc_util::parser::CloneableIterator<Item = (&'a Token, Span)>,
    ) -> Result<Self, ParseError>
    where
        Token: 'a,
    {
        parse_choices!(
            ts,
            Err(ParseError::NoMatches {
                span: Span::empty()
            }),
            |iter| {
                let decl = VarDecl::from_tokens(&mut iter)?;
                Ok(ForInit::Decl(decl))
            },
            |iter| {
                let mut _span = Span::empty();
                parse_multiple!(&mut iter, _span, {
                    *<exp: Option<Exp>> *Semicolon
                });
                Ok(ForInit::Exp(exp))
            },
        )
    }
}

impl ToTokens<Token> for ForInit<'static, Untyped> {
    fn to_tokens(self) -> impl Iterator<Item = Token> {
        let out: Box<dyn Iterator<Item = Token>> = match self {
            ForInit::Decl(decl) => Box::new(decl.to_tokens()),
            ForInit::Exp(exp) => Box::new(exp.to_tokens().chain(once(Token::Semicolon))),
        };
        out
    }
}

parse_times!(LabelStmt<'static, Untyped>: *<label: Label> *Colon *<stmt: Statement>);
parse_plus!(Label<'static, Untyped>:
    +<RawLabel>: Raw,
    +<CaseLabel<'static, Untyped>>: Case,
);
parse_times!(RawLabel: *{label: Ident(_ = String)});

parse_times!(GotoStmt: *KeywordGoto *{label: Ident(_ = String)} *Semicolon);

parse_times!(NullStmt: *Semicolon);

parse_plus!(Constant:
    +{ConstantInt(_ = isize)}: Int,
    +{ConstantLong(_ = isize)}: Long,
);
impl Constant {
    pub fn to_isize(&self) -> isize {
        match self {
            Constant::Int(i, _span) => *i,
            Constant::Long(l, _span) => *l,
        }
    }
}

parse_plus!(PrefixOp:
    +Minus: Minus,
    +Tilde: BitNot,
    +Exclamation: LogicNot,
    +Increment: Increment,
    +Decrement: Decrement,
);
parse_plus!(PostfixOp:
    +Increment: Increment,
    +Decrement: Decrement,
);
parse_plus!(UnaryOp:
    +<PrefixOp>: Prefix,
    +<PostfixOp>: Postfix,
);
parse_plus!(BinaryOp:
    // Arithmetic operators
    +Plus: Plus,
    +Minus: Minus,
    +Star: Times,
    +ForwardSlash: Divide,
    +Percent: Mod,
    // Bitwise operators
    +LeftShift: LeftShift,
    +RightShift: RightShift,
    +Ampersand: BitAnd,
    +Pipe: BitOr,
    +Caret: BitXor,
    // Logical operators
    +DoubleAmpersand: LogicAnd,
    +DoublePipe: LogicOr,
    +DoubleEqual: Equal,
    +NotEqual: NotEqual,
    +LessThan: LessThan,
    +LessThanEqual: LessThanEqual,
    +GreaterThan: GreaterThan,
    +GreaterThanEqual: GreaterThanEqual,
);
parse_plus!(AssignmentOp:
    // Standard assignment
    +Equal: Equal,
    // Arithmetic assignment
    +PlusEqual: PlusEqual,
    +MinusEqual: MinusEqual,
    +StarEqual: TimesEqual,
    +ForwardSlashEqual: DivideEqual,
    +PercentEqual: ModEqual,
    // Bitwise assignment
    +LeftShiftEqual: LeftShiftEqual,
    +RightShiftEqual: RightShiftEqual,
    +AmpersandEqual: BitAndEqual,
    +PipeEqual: BitOrEqual,
    +CaretEqual: BitXorEqual,
);
// Not used in grammar, only for parsing Exp
parse_plus!(BinaryTok:
    +<BinaryOp>: BinaryOp,
    +<AssignmentOp>: AssignmentOp,
    // Not a "true" binary operator, but we do parse it like one. This will result in trying to
// parse a ternary expression.
    +Question: TernaryQuestion,
);

impl AssignmentOp {
    pub fn to_binary_op(self) -> Option<BinaryOp> {
        use AssignmentOp::*;
        if let Equal(_) = self {
            return None;
        }
        Some(match self {
            Equal(_) => unreachable!(),
            PlusEqual(span) => BinaryOp::Plus(span),
            MinusEqual(span) => BinaryOp::Minus(span),
            TimesEqual(span) => BinaryOp::Times(span),
            DivideEqual(span) => BinaryOp::Divide(span),
            ModEqual(span) => BinaryOp::Mod(span),
            LeftShiftEqual(span) => BinaryOp::LeftShift(span),
            RightShiftEqual(span) => BinaryOp::RightShift(span),
            BitAndEqual(span) => BinaryOp::BitAnd(span),
            BitOrEqual(span) => BinaryOp::BitOr(span),
            BitXorEqual(span) => BinaryOp::BitXor(span),
        })
    }
}

#[repr(u8)]
#[derive(Copy, Clone, Eq, PartialEq, Ord, PartialOrd)]
enum Precedence {
    // Sequence, // Not implemented
    Assignment,
    Ternary,
    LogicalOr,
    LogicalAnd,
    BitwiseOr,
    BitwiseXor,
    BitwiseAnd,
    Equal,
    Compare,
    Shift,
    Addition,
    Multiplication,
    // Prefix,  // Taken care of by parse_unary
    // Postfix, // Taken care of by parse_postfix
    #[allow(dead_code)]
    Literal, // Taken care of by parse_primary
}

impl Precedence {
    fn lowest() -> Self {
        Precedence::Assignment
    }

    fn next(self) -> Self {
        if let Precedence::Literal = self {
            return self;
        }

        // SAFETY: if we are not at the last precedence value, there will always be another.
        unsafe { core::mem::transmute((self as u8) + 1) }
    }
}

impl BinaryTok {
    /// Based on https://en.cppreference.com/w/c/language/operator_precedence, going in reverse
    /// order.
    fn precedence(&self) -> Precedence {
        use BinaryOp::*;
        match self {
            BinaryTok::BinaryOp(op) => match op {
                Times(_) | Divide(_) | Mod(_) => Precedence::Multiplication,
                Plus(_) | Minus(_) => Precedence::Addition,
                LeftShift(_) | RightShift(_) => Precedence::Shift,
                LessThan(_) | LessThanEqual(_) | GreaterThan(_) | GreaterThanEqual(_) => {
                    Precedence::Compare
                }
                Equal(_) | NotEqual(_) => Precedence::Equal,
                BitAnd(_) => Precedence::BitwiseAnd,
                BitOr(_) => Precedence::BitwiseOr,
                BitXor(_) => Precedence::BitwiseXor,
                LogicAnd(_) => Precedence::LogicalAnd,
                LogicOr(_) => Precedence::LogicalOr,
            },
            BinaryTok::TernaryQuestion(_) => Precedence::Ternary,
            BinaryTok::AssignmentOp(_) => Precedence::Assignment,
        }
    }
}

impl Exp<'static, Untyped> {
    fn parse_primary<'a>(
        ts: &mut impl pwcc_util::parser::CloneableIterator<Item = (&'a Token, Span)>,
    ) -> Result<Self, ParseError> {
        parse_choices!(
            ts,
            Err(ParseError::NoMatches {
                span: Span::empty()
            }),
            |iter| {
                let mut span = Span::empty();
                parse_multiple!(&mut iter, span, { *<constant: Constant> });

                let constant = match constant {
                    Constant::Int(i, span) => {
                        if i < 2 << 32 {
                            Constant::Int(i, span)
                        } else {
                            Constant::Long(i, span)
                        }
                    }
                    Constant::Long(l, span) => Constant::Long(l, span),
                };

                Ok(Exp::Constant {
                    constant,
                    span,
                    ty: ExpType(()),
                })
            },
            |iter| {
                let mut span = Span::empty();
                parse_multiple!(&mut iter, span, {
                    *{ident: Ident(_ = String)}
                    *OpenParen
                    *<args: CommaDelimited<Exp>>
                    *CloseParen
                });

                Ok(Exp::FunctionCall {
                    ident,
                    args,
                    span,
                    ty: ExpType(()),
                })
            },
            |iter| {
                let mut span = Span::empty();
                let (ident, _) = parse_token!(iter, span, Ident(_): String)?;
                Ok(Exp::Var {
                    ident,
                    span,
                    ty: ExpType(()),
                })
            },
            |iter| {
                let mut _span = Span::empty();
                parse_token!(iter, _span, OpenParen)?;
                let exp = Self::parse_exp(&mut iter, Precedence::lowest())?;
                parse_token!(iter, _span, CloseParen)?;
                // Don't include parenthesis in expression span
                Ok(exp)
            },
        )
    }

    fn parse_postfix<'a>(
        ts: &mut impl pwcc_util::parser::CloneableIterator<Item = (&'a Token, Span)>,
    ) -> Result<Self, ParseError> {
        let mut iter = ts.clone();
        let mut exp = Self::parse_primary(&mut iter)?;

        let mut peek_iter = iter.clone();
        let mut next_token = PostfixOp::from_tokens(&mut peek_iter);
        while let Ok(op) = next_token {
            iter = peek_iter;

            // Left-associative
            let mut span = op.span();
            span.sconcat(exp.span());
            exp = Exp::Unary {
                op: UnaryOp::Postfix(op),
                exp: Box::new(exp),
                span,
                ty: ExpType(()),
            };

            peek_iter = iter.clone();
            next_token = PostfixOp::from_tokens(&mut peek_iter);
        }

        *ts = iter;
        Ok(exp)
    }

    fn parse_unary<'a>(
        ts: &mut impl pwcc_util::parser::CloneableIterator<Item = (&'a Token, Span)>,
    ) -> Result<Self, ParseError> {
        parse_choices!(
            ts,
            Err(ParseError::NoMatches {
                span: Span::empty()
            }),
            |iter| {
                let prefix = PrefixOp::from_tokens(&mut iter)?;
                let exp = Self::parse_unary(&mut iter)?;
                let mut span = prefix.span();
                span.sconcat(exp.span());
                Ok(Exp::Unary {
                    op: UnaryOp::Prefix(prefix),
                    exp: Box::new(exp),
                    span,
                    ty: ExpType(()),
                })
            },
            |iter| {
                let mut span = Span::empty();
                parse_multiple!(&mut iter, span, { *OpenParen *<raw_tys: Vec<RawTypeSpecifier>> *CloseParen });
                let target_ty = TypeSpecifier::of_raw(raw_tys, span)?;
                let exp = Self::parse_unary(&mut iter)?;
                span.sconcat(exp.span());
                Ok(Exp::Cast {
                    target_ty,
                    exp: Box::new(exp),
                    span,
                    ty: ExpType(()),
                })
            },
            |iter| { Self::parse_postfix(&mut iter) },
        )
    }

    fn parse_exp<'a>(
        ts: &mut impl pwcc_util::parser::CloneableIterator<Item = (&'a Token, Span)>,
        min_prec: Precedence,
    ) -> Result<Self, ParseError> {
        let mut iter = ts.clone();
        let mut left = Self::parse_unary(&mut iter)?;

        let mut peek_iter = iter.clone();
        let mut next_token = BinaryTok::from_tokens(&mut peek_iter);
        while let Ok(op) = next_token {
            let prec = op.precedence();
            if prec < min_prec {
                break;
            }
            iter = peek_iter;

            let mut span = op.span();
            match op {
                BinaryTok::BinaryOp(op) => {
                    // Left-associative
                    let right = Self::parse_exp(&mut iter, prec.next())?;
                    span.sconcat(left.span());
                    span.sconcat(right.span());
                    left = Exp::Binary {
                        lhs: Box::new(left),
                        op,
                        rhs: Box::new(right),
                        span,
                        ty: ExpType(()),
                    };
                }
                BinaryTok::AssignmentOp(op) => {
                    // Right-associative
                    let right = Self::parse_exp(&mut iter, prec)?;
                    span.sconcat(left.span());
                    span.sconcat(right.span());
                    left = Exp::Assignment {
                        lhs: Box::new(left),
                        op,
                        rhs: Box::new(right),
                        span,
                        ty: ExpType(()),
                    };
                }
                BinaryTok::TernaryQuestion(_) => {
                    let middle = Self::parse_exp(&mut iter, Precedence::lowest())?;
                    parse_token!(iter, span, Colon)?;
                    let right = Self::parse_exp(&mut iter, prec)?;
                    span.sconcat(left.span());
                    span.sconcat(middle.span());
                    span.sconcat(right.span());
                    left = Exp::Ternary {
                        condition: left.boxed(),
                        true_case: middle.boxed(),
                        false_case: right.boxed(),
                        span,
                        ty: ExpType(()),
                    };
                }
            }

            peek_iter = iter.clone();
            next_token = BinaryTok::from_tokens(&mut peek_iter);
        }

        *ts = iter;
        Ok(left)
    }
}

impl FromTokens<Token, ParseError> for Exp<'static, Untyped> {
    fn from_tokens<'a>(
        ts: &mut impl pwcc_util::parser::CloneableIterator<Item = (&'a Token, Span)>,
    ) -> Result<Self, ParseError>
    where
        Token: 'a,
    {
        Self::parse_exp(ts, Precedence::lowest()).map_err(|e| ParseError::Context {
            node_name: "Exp".to_string(),
            err: Box::new(e),
        })
    }
}

impl ToTokens<Token> for Exp<'static, Untyped> {
    fn to_tokens(self) -> impl Iterator<Item = Token> {
        use Exp::*;
        use Token::*;
        let out: Box<dyn Iterator<Item = Token>> = match self {
            Constant {
                constant,
                span: _span,
                ty: ExpType(()),
            } => Box::new(constant.to_tokens()),
            Cast {
                target_ty,
                exp,
                span: _span,
                ty: ExpType(()),
            } => Box::new(
                once(OpenParen)
                    .chain(target_ty.to_tokens())
                    .chain(once(CloseParen))
                    .chain(once(OpenParen))
                    .chain(exp.to_tokens())
                    .chain(once(CloseParen)),
            ),
            Var {
                ident,
                span: _span,

                ty: ExpType(()),
            } => Box::new(once(Ident(ident))),
            Unary {
                op,
                exp,
                span: _span,
                ty: ExpType(()),
            } => match op {
                UnaryOp::Prefix(op) => Box::new(
                    op.to_tokens()
                        .chain(once(OpenParen))
                        .chain(exp.to_tokens())
                        .chain(once(CloseParen)),
                ),
                UnaryOp::Postfix(op) => Box::new(
                    once(OpenParen)
                        .chain(exp.to_tokens())
                        .chain(once(CloseParen))
                        .chain(op.to_tokens()),
                ),
            },
            Binary {
                lhs,
                op,
                rhs,
                span: _span,
                ty: ExpType(()),
            } => Box::new(
                once(OpenParen)
                    .chain(lhs.to_tokens())
                    .chain(once(CloseParen))
                    .chain(op.to_tokens())
                    .chain(once(OpenParen))
                    .chain(rhs.to_tokens())
                    .chain(once(CloseParen)),
            ),
            Assignment {
                lhs,
                op,
                rhs,
                span: _span,
                ty: ExpType(()),
            } => Box::new(lhs.to_tokens().chain(op.to_tokens()).chain(rhs.to_tokens())),
            Ternary {
                condition,
                true_case,
                false_case,
                span: _span,
                ty: ExpType(()),
            } => Box::new(
                once(OpenParen)
                    .chain(condition.to_tokens())
                    .chain([CloseParen, Question, OpenParen])
                    .chain(true_case.to_tokens())
                    .chain([CloseParen, Colon, OpenParen])
                    .chain(false_case.to_tokens())
                    .chain(once(CloseParen)),
            ),
            FunctionCall {
                ident,
                args,
                span: _span,
                ty: ExpType(()),
            } => Box::new(
                once(Ident(ident.0))
                    .chain(once(OpenParen))
                    .chain(args.to_tokens())
                    .chain(once(CloseParen)),
            ),
        };
        out
    }
}

spanned_empty!(LoopLabel);
unparseable!(LoopLabel);
impl ToTokens<Token> for LoopLabel {
    fn to_tokens(self) -> impl Iterator<Item = Token> {
        once(Token::Ident(self.0))
    }
}

impl FromTokens<Token, ParseError> for CaseLabel<'static, Untyped> {
    fn from_tokens<'a>(
        ts: &mut impl pwcc_util::parser::CloneableIterator<Item = (&'a Token, Span)>,
    ) -> Result<Self, ParseError>
    where
        Token: 'a,
    {
        parse_choices!(
            ts,
            Err(ParseError::NoMatches {
                span: Span::empty()
            }),
            |iter| {
                let mut _span = Span::empty();
                parse_token!(iter, _span, KeywordCase)?;
                let exp = Exp::from_tokens(&mut iter)?;
                Ok(CaseLabel::Case(exp))
            },
            |iter| {
                let mut span = Span::empty();
                parse_token!(iter, span, KeywordDefault)?;
                Ok(CaseLabel::Default(span))
            },
        )
    }
}

impl<'a, S: TypeState> ToTokens<Token> for CaseLabel<'a, S> {
    fn to_tokens(self) -> impl Iterator<Item = Token> {
        let out: Box<dyn Iterator<Item = Token>> = match self {
            CaseLabel::Case(exp) => Box::new(once(Token::KeywordCase).chain(exp.to_tokens())),
            CaseLabel::Default(_) => Box::new(once(Token::KeywordDefault)),
            CaseLabel::Labeled(label, _) => Box::new(once(Token::Ident(label))),
        };
        out
    }
}

spanned_empty!(SwitchContext);
unparseable!(SwitchContext);
impl ToTokens<Token> for SwitchContext {
    fn to_tokens(self) -> impl Iterator<Item = Token> {
        core::iter::empty()
    }
}

pub fn parse(tokens: &Vec<(Token, Span)>) -> Result<Program<'static, Untyped>, ParseError> {
    let mut ts = as_cloneable(tokens);
    Program::from_tokens(&mut ts).and_then(|p| match ts.next() {
        Some((token, span)) => Err(ParseError::ExtraToken {
            actual: token.clone(),
            span,
        }),
        None => Ok(p),
    })
}
