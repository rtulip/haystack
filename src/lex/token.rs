use std::collections::HashMap;
use std::fmt::{write, Display};
use std::ops::Range;
use std::write;

#[derive(Debug, Clone, Default, PartialEq, Eq, Hash)]
pub struct Loc<S>
where
    S: PartialEq + Eq,
{
    pub file: S,
    pub line: usize,
    pub span: Range<usize>,
}

impl<S> Loc<S>
where
    S: PartialEq + Eq,
{
    pub fn new(file: S, line: usize, start: usize, end: usize) -> Self {
        Loc {
            file,
            line,
            span: Range { start, end },
        }
    }
}

impl<S> std::fmt::Display for Loc<S>
where
    S: Display + PartialEq + Eq,
{
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}:{}:{}", self.file, self.line, self.span.start)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Marker {
    LeftBrace,
    RightBrace,
    LeftParen,
    RightParen,
    LeftBracket,
    RightBracket,
    Colon,
    DoubleColon,
    Arrow,
    Hash,
    Dot,
}

impl std::fmt::Display for Marker {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "`")?;
        match self {
            Marker::LeftBrace => write!(f, "{{")?,
            Marker::RightBrace => write!(f, "}}")?,
            Marker::LeftParen => write!(f, "(")?,
            Marker::RightParen => write!(f, ")")?,
            Marker::LeftBracket => write!(f, "[")?,
            Marker::RightBracket => write!(f, "]")?,
            Marker::Colon => write!(f, ":")?,
            Marker::DoubleColon => write!(f, "::")?,
            Marker::Arrow => write!(f, "->")?,
            Marker::Hash => write!(f, "#")?,
            Marker::Dot => write!(f, ".")?,
        }
        write!(f, "`")
    }
}

#[derive(Debug, Clone, Eq, Hash)]
pub enum Operator {
    Plus,
    Minus,
    Star,
    Slash,
    LessThan,
    LessEqual,
    GreaterThan,
    GreaterEqual,
    Equal,
    BangEqual,
    Bang,
    Modulo,
    Read,
    Write,
    Ampersand,
    Pipe,
    Caret,
}

impl PartialEq for Operator {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Operator::Plus, Operator::Plus)
            | (Operator::Minus, Operator::Minus)
            | (Operator::Star, Operator::Star)
            | (Operator::Slash, Operator::Slash)
            | (Operator::LessThan, Operator::LessThan)
            | (Operator::LessEqual, Operator::LessEqual)
            | (Operator::GreaterThan, Operator::GreaterThan)
            | (Operator::GreaterEqual, Operator::GreaterEqual)
            | (Operator::Equal, Operator::Equal)
            | (Operator::BangEqual, Operator::BangEqual)
            | (Operator::Modulo, Operator::Modulo)
            | (Operator::Read, Operator::Read)
            | (Operator::Write, Operator::Write)
            | (Operator::Ampersand, Operator::Ampersand)
            | (Operator::Pipe, Operator::Pipe)
            | (Operator::Caret, Operator::Caret)
            | (Operator::Bang, Operator::Bang) => true,
            (Operator::Plus, _)
            | (Operator::Minus, _)
            | (Operator::Star, _)
            | (Operator::Slash, _)
            | (Operator::LessThan, _)
            | (Operator::LessEqual, _)
            | (Operator::GreaterThan, _)
            | (Operator::GreaterEqual, _)
            | (Operator::Equal, _)
            | (Operator::BangEqual, _)
            | (Operator::Modulo, _)
            | (Operator::Read, _)
            | (Operator::Write, _)
            | (Operator::Ampersand, _)
            | (Operator::Pipe, _)
            | (Operator::Caret, _)
            | (Operator::Bang, _) => false,
        }
    }
}

impl std::fmt::Display for Operator {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "`")?;
        match self {
            Operator::Plus => write!(f, "+")?,
            Operator::Minus => write!(f, "-")?,
            Operator::Star => write!(f, "*")?,
            Operator::Slash => write!(f, "/")?,
            Operator::LessThan => write!(f, "<")?,
            Operator::LessEqual => write!(f, "<=")?,
            Operator::GreaterThan => write!(f, ">")?,
            Operator::GreaterEqual => write!(f, ">=")?,
            Operator::Equal => write!(f, "==")?,
            Operator::BangEqual => write!(f, "!=")?,
            Operator::Bang => write!(f, "!")?,
            Operator::Modulo => write!(f, "%")?,
            Operator::Read => write!(f, "|>")?,
            Operator::Write => write!(f, "|<")?,
            Operator::Ampersand => write!(f, "&")?,
            Operator::Pipe => write!(f, "|")?,
            Operator::Caret => write!(f, "^")?,
        }
        write!(f, "`")
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Intrinsic {
    UncheckedCast,
    UntypedLt,
    UntypedLe,
    UntypedGt,
    UntypedGe,
    UntypedEq,
    UntypedNe,
    U64Add,
    U64Sub,
    U64Mul,
    PtrAdd,
    PtrMutAdd,
}

impl std::fmt::Display for Intrinsic {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "`")?;
        match self {
            Intrinsic::UncheckedCast => write!(f, "__unchecked_cast")?,
            Intrinsic::U64Add => write!(f, "__u64_add")?,
            Intrinsic::U64Sub => write!(f, "__u64_sub")?,
            Intrinsic::U64Mul => write!(f, "__u64_mul")?,
            Intrinsic::UntypedEq => write!(f, "__untyped_eq")?,
            Intrinsic::UntypedNe => write!(f, "__untyped_ne")?,
            Intrinsic::UntypedLt => write!(f, "__untyped_lt")?,
            Intrinsic::UntypedLe => write!(f, "__untyped_le")?,
            Intrinsic::UntypedGt => write!(f, "__untyped_gt")?,
            Intrinsic::UntypedGe => write!(f, "__untyped_ge")?,
            Intrinsic::PtrAdd => write!(f, "__ptr_add")?,
            Intrinsic::PtrMutAdd => write!(f, "__ptr_mut_add")?,
        }
        write!(f, "`")
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Keyword {
    Function,
    As,
    If,
    Else,
    While,
    Do,
    Struct,
    Enum,
    Include,
    SizeOf,
    Impl,
    Mut,
    Interface,
    Requires,
    Match,
    Pack,
    Unpack,
    Extern,
    Call,
    Type,
    Const,
}

impl std::fmt::Display for Keyword {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "`")?;
        match self {
            Keyword::Function => write!(f, "fn")?,
            Keyword::As => write!(f, "as")?,
            Keyword::If => write!(f, "if")?,
            Keyword::Else => write!(f, "else")?,
            Keyword::While => write!(f, "while")?,
            Keyword::Do => write!(f, "do")?,
            Keyword::Struct => write!(f, "struct")?,
            Keyword::Enum => write!(f, "enum")?,
            Keyword::Include => write!(f, "include")?,
            Keyword::SizeOf => write!(f, "sizeof")?,
            Keyword::Impl => write!(f, "impl")?,
            Keyword::Mut => write!(f, "mut")?,
            Keyword::Interface => write!(f, "interface")?,
            Keyword::Requires => write!(f, "requires")?,
            Keyword::Match => write!(f, "match")?,
            Keyword::Pack => write!(f, "pack")?,
            Keyword::Unpack => write!(f, "unpack")?,
            Keyword::Extern => write!(f, "extern")?,
            Keyword::Call => write!(f, "call")?,
            Keyword::Type => write!(f, "type")?,
            Keyword::Const => write!(f, "const")?,
        }
        write!(f, "`")
    }
}

impl Keyword {
    pub fn keywords() -> HashMap<&'static str, TokenKind<'static>> {
        let mut map = HashMap::new();
        map.insert("fn", TokenKind::Keyword(Keyword::Function));
        map.insert("as", TokenKind::Keyword(Keyword::As));
        map.insert("if", TokenKind::Keyword(Keyword::If));
        map.insert("else", TokenKind::Keyword(Keyword::Else));
        map.insert("while", TokenKind::Keyword(Keyword::While));
        map.insert("do", TokenKind::Keyword(Keyword::Do));
        map.insert("struct", TokenKind::Keyword(Keyword::Struct));
        map.insert("enum", TokenKind::Keyword(Keyword::Enum));
        map.insert("include", TokenKind::Keyword(Keyword::Include));
        map.insert("sizeof", TokenKind::Keyword(Keyword::SizeOf));
        map.insert("impl", TokenKind::Keyword(Keyword::Impl));
        map.insert("mut", TokenKind::Keyword(Keyword::Mut));
        map.insert("const", TokenKind::Keyword(Keyword::Const));
        map.insert("interface", TokenKind::Keyword(Keyword::Interface));
        map.insert("requires", TokenKind::Keyword(Keyword::Requires));
        map.insert("match", TokenKind::Keyword(Keyword::Match));
        map.insert("pack", TokenKind::Keyword(Keyword::Pack));
        map.insert("unpack", TokenKind::Keyword(Keyword::Unpack));
        map.insert("call", TokenKind::Keyword(Keyword::Call));
        map.insert("interface", TokenKind::Keyword(Keyword::Interface));
        map.insert("extern", TokenKind::Keyword(Keyword::Extern));
        map.insert("type", TokenKind::Keyword(Keyword::Type));

        map.insert(
            "__unchecked_cast",
            TokenKind::Intrinsic(Intrinsic::UncheckedCast),
        );
        map.insert("__u64_add", TokenKind::Intrinsic(Intrinsic::U64Add));
        map.insert("__u64_sub", TokenKind::Intrinsic(Intrinsic::U64Sub));
        map.insert("__u64_mul", TokenKind::Intrinsic(Intrinsic::U64Mul));
        map.insert("__untyped_eq", TokenKind::Intrinsic(Intrinsic::UntypedEq));
        map.insert("__untyped_ne", TokenKind::Intrinsic(Intrinsic::UntypedNe));
        map.insert("__untyped_gt", TokenKind::Intrinsic(Intrinsic::UntypedGt));
        map.insert("__untyped_ge", TokenKind::Intrinsic(Intrinsic::UntypedGe));
        map.insert("__untyped_lt", TokenKind::Intrinsic(Intrinsic::UntypedLt));
        map.insert("__untyped_le", TokenKind::Intrinsic(Intrinsic::UntypedLe));

        map.insert("__ptr_add", TokenKind::Intrinsic(Intrinsic::PtrAdd));
        map.insert("__ptr_mut_add", TokenKind::Intrinsic(Intrinsic::PtrMutAdd));

        map.insert("true", TokenKind::Literal(Literal::Bool(true)));
        map.insert("false", TokenKind::Literal(Literal::Bool(false)));

        map
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum Literal<'src> {
    Bool(bool),
    Char(&'src str),
    String(&'src str),
    CString(&'src str),
    U8(u8),
    U64(u64),
}

#[derive(Debug, Clone, Default, Eq, Hash)]
pub enum TokenKind<'src> {
    Ident(&'src str),
    Marker(Marker),
    Operator(Operator),
    Keyword(Keyword),
    Intrinsic(Intrinsic),
    Literal(Literal<'src>),
    Whitespace,
    #[default]
    EoF,
}

impl<'src> TokenKind<'src> {
    pub fn string() -> Self {
        TokenKind::Literal(Literal::String(""))
    }

    pub fn ident() -> Self {
        TokenKind::Ident("")
    }

    pub fn u64() -> Self {
        TokenKind::Literal(Literal::U64(0))
    }
}

impl<'src> std::fmt::Display for TokenKind<'src> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            TokenKind::Marker(m) => write!(f, "{m}"),
            TokenKind::Operator(o) => write!(f, "{o}"),
            TokenKind::Keyword(kw) => write!(f, "{kw}"),
            TokenKind::Literal(lit) => match lit {
                Literal::Bool(_) => write!(f, "`bool`"),
                Literal::Char(_) => write!(f, "`char`"),
                Literal::String(_) => write!(f, "`Str`"),
                Literal::CString(_) => write!(f, "`CStr`"),
                Literal::U64(_) => write!(f, "`u64`"),
                Literal::U8(_) => write!(f, "`u8`"),
            },
            TokenKind::Ident(id) => write!(f, "an identifier ({id})"),
            TokenKind::Intrinsic(i) => write!(f, "{i}"),
            TokenKind::EoF => write!(f, "end of file"),
            TokenKind::Whitespace => write!(f, "` `"),
        }
    }
}

impl<'src> std::cmp::PartialEq for TokenKind<'src> {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (TokenKind::Ident(_), TokenKind::Ident(_)) => true,
            (TokenKind::Marker(m), TokenKind::Marker(o)) => m == o,
            (TokenKind::Operator(op), TokenKind::Operator(o)) => op == o,
            (TokenKind::Keyword(kw), TokenKind::Keyword(o)) => kw == o,
            (TokenKind::Literal(l), TokenKind::Literal(o)) => matches!(
                (l, o),
                (Literal::Bool(_), Literal::Bool(_))
                    | (Literal::Char(_), Literal::Char(_))
                    | (Literal::String(_), Literal::String(_))
                    | (Literal::U64(_), Literal::U64(_))
                    | (Literal::U8(_), Literal::U8(_))
            ),
            (TokenKind::EoF, TokenKind::EoF) => true,
            (TokenKind::Whitespace, TokenKind::Whitespace) => true,
            _ => false,
        }
    }
}

#[derive(Clone, Default, PartialEq, Eq, Hash)]
pub struct Token<'src> {
    pub kind: TokenKind<'src>,
    pub lexeme: &'src str,
    pub loc: Loc<&'src str>,
}

impl<'src> Token<'src> {
    pub fn new(
        kind: TokenKind<'src>,
        lexeme: &'src str,
        file: &'src str,
        line: usize,
        start: usize,
        end: usize,
    ) -> Token<'src> {
        Token {
            kind,
            lexeme,
            loc: Loc {
                file,
                line,
                span: Range { start, end },
            },
        }
    }
}

impl<'src> std::fmt::Display for Token<'src> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "[{}]: ", self.loc)?;
        match &self.kind {
            TokenKind::EoF => write!(f, "EOF"),
            TokenKind::Ident(ident) => write!(f, "{ident}"),
            TokenKind::Keyword(_) => write!(f, "{}", self.lexeme),
            TokenKind::Literal(literal) => match literal {
                Literal::Bool(b) => write!(f, "{b}"),
                Literal::String(_) => write!(f, "{}", self.lexeme),
                Literal::CString(_) => write!(f, "{} (c)", self.lexeme),
                Literal::Char(_) => write!(f, "{}", self.lexeme),
                Literal::U64(u) => write!(f, "{u}"),
                Literal::U8(u) => write!(f, "{u}u8"),
            },
            TokenKind::Marker(m) => write!(f, "{m}"),
            TokenKind::Operator(op) => write!(f, "{op}"),
            TokenKind::Intrinsic(i) => write!(f, "{i}"),
            TokenKind::Whitespace => Ok(()),
        }
    }
}

impl<'src> std::fmt::Debug for Token<'src> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{self}")
    }
}

mod tests {

    #[allow(unused_imports)]
    use super::*;

    #[test]
    fn test_operator_display() {
        assert_eq!(format!("{}", Operator::Plus), format!("`+`"));
        assert_eq!(format!("{}", Operator::Minus), format!("`-`"));
        assert_eq!(format!("{}", Operator::Star), format!("`*`"));
        assert_eq!(format!("{}", Operator::Slash), format!("`/`"));
        assert_eq!(format!("{}", Operator::LessThan), format!("`<`"));
        assert_eq!(format!("{}", Operator::LessEqual), format!("`<=`"));
        assert_eq!(format!("{}", Operator::GreaterThan), format!("`>`"));
        assert_eq!(format!("{}", Operator::GreaterEqual), format!("`>=`"));
        assert_eq!(format!("{}", Operator::Equal), format!("`==`"));
        assert_eq!(format!("{}", Operator::BangEqual), format!("`!=`"));
        assert_eq!(format!("{}", Operator::Modulo), format!("`%`"));
        assert_eq!(format!("{}", Operator::Read), format!("`|>`"));
        assert_eq!(format!("{}", Operator::Write), format!("`|<`"));
    }

    #[test]
    fn test_keyword_display() {
        assert_eq!(format!("{}", Keyword::Else), format!("`else`"));
        assert_eq!(format!("{}", Keyword::While), format!("`while`"));
        assert_eq!(format!("{}", Keyword::Include), format!("`include`"));
    }

    #[test]
    fn test_tokenkind_display() {
        assert_eq!(
            format!("{}", TokenKind::Operator(Operator::Plus)),
            format!("`+`")
        );

        assert_eq!(
            format!("{}", TokenKind::Literal(Literal::Bool(true))),
            format!("`bool`")
        );

        assert_eq!(
            format!("{}", TokenKind::Literal(Literal::U8(0))),
            format!("`u8`")
        );
    }

    #[test]
    fn test_token_display() {
        let mut tok = Token::new(TokenKind::EoF, "lexeme", "file", 1, 1, 2);

        assert_eq!(format!("{}", tok), String::from("[file:1:1]: EOF"));
        tok.kind = TokenKind::Ident("ident");
        assert_eq!(format!("{}", tok), String::from("[file:1:1]: ident"));
        tok.kind = TokenKind::Keyword(Keyword::While);
        assert_eq!(format!("{}", tok), String::from("[file:1:1]: lexeme"));
        tok.kind = TokenKind::Literal(Literal::Bool(true));
        assert_eq!(format!("{}", tok), String::from("[file:1:1]: true"));
        tok.kind = TokenKind::Literal(Literal::String(""));
        assert_eq!(format!("{}", tok), String::from("[file:1:1]: lexeme"));
        tok.kind = TokenKind::Literal(Literal::Char(" "));
        assert_eq!(format!("{}", tok), String::from("[file:1:1]: lexeme"));
        tok.kind = TokenKind::Literal(Literal::U64(0));
        assert_eq!(format!("{}", tok), String::from("[file:1:1]: 0"));
        tok.kind = TokenKind::Literal(Literal::U8(0));
        assert_eq!(format!("{}", tok), String::from("[file:1:1]: 0u8"));
        tok.kind = TokenKind::Marker(Marker::Arrow);
        assert_eq!(format!("{}", tok), String::from("[file:1:1]: `->`"));
        tok.kind = TokenKind::Operator(Operator::Plus);
        assert_eq!(format!("{}", tok), String::from("[file:1:1]: `+`"));
    }
}
