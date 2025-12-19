use std::fmt;

#[derive(Clone, Debug)]
pub struct Program {
    pub lines: Vec<Line>,
}

#[derive(Clone, Debug)]
pub struct Line {
    pub number: i32,
    pub statements: Vec<Stmt>,
}

#[derive(Clone, Debug)]
pub enum Stmt {
    Rem, // (String),
    Print(Vec<PrintItem>),
    Input(Vec<LValue>),
    Let(LValue, Expr),
    IfThen(Expr, ThenPart),
    Goto(i32),
    Gosub(i32),
    Return,
    For {
        var: String,
        start: Expr,
        end: Expr,
        step: Option<Expr>,
    },
    Next(Option<String>),
    Dim(Vec<DimDecl>),
    Poke(Expr, Expr),
    End,
    Stop,
}

#[derive(Clone, Debug)]
pub enum ThenPart {
    Line(i32),
    Inline(Vec<Stmt>),
}

#[derive(Clone, Debug)]
pub enum PrintItem {
    Expr(Expr),
    Comma,
    Semicolon,
}

#[derive(Clone, Debug)]
pub struct DimDecl {
    pub name: String,    // includes $ if string array
    pub dims: Vec<Expr>, // each evaluates to integer size
}

#[derive(Clone, Debug)]
pub enum Expr {
    Number(f64),
    Str(String),
    Var(String),
    ArrayElem {
        name: String,
        idx: Vec<Expr>,
    },

    Unary {
        op: UnOp,
        rhs: Box<Expr>,
    },
    Binary {
        op: BinOp,
        lhs: Box<Expr>,
        rhs: Box<Expr>,
    },

    Call {
        name: String,
        args: Vec<Expr>,
    },
}

#[derive(Clone, Copy, Debug)]
pub enum UnOp {
    Neg,
    Not,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum BinOp {
    Add,
    Sub,
    Mul,
    Div,
    Pow,

    Eq,
    Ne,
    Lt,
    Le,
    Gt,
    Ge,

    And,
    Or,
}

#[derive(Clone, Debug)]
pub enum LValue {
    Var(String),
    ArrayElem { name: String, idx: Vec<Expr> },
}

#[derive(Debug)]
pub struct BasicError(pub String);

impl fmt::Display for BasicError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.0)
    }
}

impl std::error::Error for BasicError {}

pub type Result<T> = std::result::Result<T, BasicError>;
