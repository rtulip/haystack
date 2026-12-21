use std::{collections::HashMap, vec};

use crate::typecheck::{
    typ::{
        typ::{BuiltinType, Mutability},
        type_id::TypeId,
    },
    typestore::MemberAccess,
};

#[derive(Debug, Clone, Copy, Hash, PartialEq, Eq, PartialOrd, Ord)]
pub struct Var(pub usize);

impl Into<Vec<Var>> for Var {
    fn into(self) -> Vec<Var> {
        vec![self]
    }
}

#[derive(Debug, PartialEq, Eq, Clone, Copy)]
pub enum MatchPattern {
    Variant(TypeId),
}

#[derive(Debug, PartialEq, Eq, Clone)]
pub struct MatchCase<'src, Meta> {
    pub pattern: MatchPattern,
    pub expr: Box<Expr<'src, Meta>>,
}

impl<'src, Meta> MatchCase<'src, Meta> {
    pub fn new(pattern: MatchPattern, expr: Expr<'src, Meta>) -> Self {
        Self {
            pattern,
            expr: Box::new(expr),
        }
    }
}

#[derive(Debug, PartialEq, Eq, Clone)]
pub struct MatchExpr<'src, Meta> {
    pub cases: Vec<MatchCase<'src, Meta>>,
    pub finally: Option<Box<Expr<'src, Meta>>>,
}

impl<'src, Meta> MatchExpr<'src, Meta> {
    pub fn new<Cases>(cases: Cases, finally: Option<Expr<'src, Meta>>) -> Self
    where
        Cases: Into<Vec<MatchCase<'src, Meta>>>,
    {
        Self {
            cases: cases.into(),
            finally: finally.map(|e| Box::new(e)),
        }
    }
}

#[derive(Debug, PartialEq, Eq, Clone)]
pub struct IfExpr<'src, Meta> {
    pub then: Box<Expr<'src, Meta>>,
    pub otherwise: Box<Expr<'src, Meta>>,
}

#[derive(Debug, PartialEq, Eq, Clone)]
pub enum PlaceProjection<'src> {
    Named(&'src str),
    Indexed(usize, MemberAccess),
}

#[derive(Debug, PartialEq, Eq, Clone)]
pub struct Place<'src> {
    pub base: Var,
    pub projections: Vec<PlaceProjection<'src>>,
}

impl<'src> Place<'src> {
    pub fn ident(var: Var) -> Self {
        Self {
            base: var,
            projections: vec![],
        }
    }
}

#[derive(Debug, PartialEq, Eq, Clone)]
pub enum ExprKind<'src, Meta> {
    U8(u8),
    U64(u64),
    Bool(bool),
    Char(&'src str),
    String(&'src str),
    CString(&'src str),
    Place(Place<'src>),
    Projection(Vec<PlaceProjection<'src>>),
    Ref {
        place: Place<'src>,
        mutability: Mutability,
    },
    Block(Vec<Expr<'src, Meta>>),
    Tuple(Vec<Expr<'src, Meta>>),
    Bind(Vec<Var>),
    Call,
    Type(TypeId),
    UncheckedCast,
    UntypedLt,
    UntypedLe,
    UntypedGt,
    UntypedGe,
    UntypedEq,
    UntypedNe,
    Add(TypeId),
    Sub(TypeId),
    Mul(TypeId),
    Pack,
    Unpack,
    SizeOf,
    Match(MatchExpr<'src, Meta>),
    If(IfExpr<'src, Meta>),
    Read,
    Write,
    While {
        condition: Vec<Expr<'src, Meta>>,
        body: Box<Expr<'src, Meta>>,
    },
}

#[derive(Debug, PartialEq, Eq, Clone)]
pub struct Expr<'src, Meta> {
    pub expr: ExprKind<'src, Meta>,
    pub meta: Meta,
}

impl<'src, Meta> Expr<'src, Meta> {
    pub fn u8(val: u8, meta: Meta) -> Expr<'src, Meta> {
        Expr {
            expr: ExprKind::U8(val),
            meta,
        }
    }

    pub fn u64(val: u64, meta: Meta) -> Expr<'src, Meta> {
        Expr {
            expr: ExprKind::U64(val),
            meta,
        }
    }

    pub fn bool(b: bool, meta: Meta) -> Expr<'src, Meta> {
        Expr {
            expr: ExprKind::Bool(b),
            meta,
        }
    }

    pub fn char(c: &'src str, meta: Meta) -> Expr<'src, Meta> {
        Expr {
            expr: ExprKind::Char(c),
            meta,
        }
    }

    pub fn string(s: &'src str, meta: Meta) -> Expr<'src, Meta> {
        Expr {
            expr: ExprKind::String(s),
            meta,
        }
    }

    pub fn cstring(s: &'src str, meta: Meta) -> Expr<'src, Meta> {
        Expr {
            expr: ExprKind::CString(s),
            meta,
        }
    }

    pub fn place(var: Var, projections: Vec<&'src str>, meta: Meta) -> Expr<'src, Meta> {
        Expr {
            expr: ExprKind::Place(Place {
                base: var,
                projections: projections
                    .into_iter()
                    .map(|name| PlaceProjection::Named(name))
                    .collect(),
            }),
            meta,
        }
    }

    pub fn projection(projections: &Vec<&'src str>, meta: Meta) -> Expr<'src, Meta> {
        Expr {
            expr: ExprKind::Projection(
                projections
                    .iter()
                    .map(|name| PlaceProjection::Named(*name))
                    .collect(),
            ),
            meta,
        }
    }

    pub fn ident(var: Var, meta: Meta) -> Expr<'src, Meta> {
        Expr {
            expr: ExprKind::Place(Place {
                base: var,
                projections: vec![],
            }),
            meta,
        }
    }

    pub fn block<Exprs>(exprs: Exprs, meta: Meta) -> Expr<'src, Meta>
    where
        Exprs: Into<Vec<Expr<'src, Meta>>>,
    {
        Expr {
            expr: ExprKind::Block(exprs.into()),
            meta,
        }
    }

    pub fn tuple<Exprs>(exprs: Exprs, meta: Meta) -> Expr<'src, Meta>
    where
        Exprs: Into<Vec<Expr<'src, Meta>>>,
    {
        Expr {
            expr: ExprKind::Tuple(exprs.into()),
            meta,
        }
    }

    pub fn bind<Vars>(vars: Vars, meta: Meta) -> Expr<'src, Meta>
    where
        Vars: Into<Vec<Var>>,
    {
        Expr {
            expr: ExprKind::Bind(vars.into()),
            meta,
        }
    }

    pub fn take_ref(place: Place<'src>, mutability: Mutability, meta: Meta) -> Expr<'src, Meta> {
        Expr {
            expr: ExprKind::Ref { place, mutability },
            meta,
        }
    }

    pub fn call(meta: Meta) -> Expr<'src, Meta> {
        Expr {
            expr: ExprKind::Call,
            meta,
        }
    }

    pub fn sizeof(meta: Meta) -> Expr<'src, Meta> {
        Expr {
            expr: ExprKind::SizeOf,
            meta,
        }
    }

    pub fn typ(tid: TypeId, meta: Meta) -> Expr<'src, Meta> {
        Expr {
            expr: ExprKind::Type(tid),
            meta,
        }
    }

    pub fn unchecked_cast(meta: Meta) -> Self {
        Expr {
            expr: ExprKind::UncheckedCast,
            meta,
        }
    }

    pub fn untyped_lt(meta: Meta) -> Self {
        Expr {
            expr: ExprKind::UntypedLt,
            meta,
        }
    }

    pub fn untyped_le(meta: Meta) -> Self {
        Expr {
            expr: ExprKind::UntypedLe,
            meta,
        }
    }

    pub fn untyped_gt(meta: Meta) -> Self {
        Expr {
            expr: ExprKind::UntypedGt,
            meta,
        }
    }

    pub fn untyped_ge(meta: Meta) -> Self {
        Expr {
            expr: ExprKind::UntypedGe,
            meta,
        }
    }

    pub fn untyped_eq(meta: Meta) -> Self {
        Expr {
            expr: ExprKind::UntypedEq,
            meta,
        }
    }

    pub fn untyped_ne(meta: Meta) -> Self {
        Expr {
            expr: ExprKind::UntypedNe,
            meta,
        }
    }

    pub fn add(tid: TypeId, meta: Meta) -> Self {
        Expr {
            expr: ExprKind::Add(tid),
            meta,
        }
    }

    pub fn sub(tid: TypeId, meta: Meta) -> Self {
        Expr {
            expr: ExprKind::Sub(tid),
            meta,
        }
    }

    pub fn mul(tid: TypeId, meta: Meta) -> Self {
        Expr {
            expr: ExprKind::Mul(tid),
            meta,
        }
    }

    pub fn pack(meta: Meta) -> Self {
        Expr {
            expr: ExprKind::Pack,
            meta,
        }
    }

    pub fn unpack(meta: Meta) -> Self {
        Expr {
            expr: ExprKind::Unpack,
            meta,
        }
    }

    pub fn match_(m: MatchExpr<'src, Meta>, meta: Meta) -> Self {
        Expr {
            expr: ExprKind::Match(m),
            meta,
        }
    }

    pub fn while_(condition: Vec<Self>, body: Self, meta: Meta) -> Self {
        Expr {
            expr: ExprKind::While {
                condition,
                body: Box::new(body),
            },
            meta,
        }
    }

    pub fn iff(then: Expr<'src, Meta>, otherwise: Expr<'src, Meta>, meta: Meta) -> Self {
        Expr {
            expr: ExprKind::If(IfExpr {
                then: Box::new(then),
                otherwise: Box::new(otherwise),
            }),
            meta: meta,
        }
    }

    pub fn read(meta: Meta) -> Self {
        Expr {
            expr: ExprKind::Read,
            meta,
        }
    }

    pub fn write(meta: Meta) -> Self {
        Expr {
            expr: ExprKind::Write,
            meta,
        }
    }

    pub fn map_meta<M2, F: FnMut(Meta) -> M2>(self, f: &mut F) -> Expr<'src, M2> {
        let kind = match self.expr {
            ExprKind::U8(n) => ExprKind::U8(n),
            ExprKind::U64(n) => ExprKind::U64(n),
            ExprKind::Bool(b) => ExprKind::Bool(b),
            ExprKind::String(s) => ExprKind::String(s),
            ExprKind::CString(s) => ExprKind::CString(s),
            ExprKind::Char(c) => ExprKind::Char(c),
            ExprKind::Place(place) => ExprKind::Place(place),
            ExprKind::Projection(proj) => ExprKind::Projection(proj),
            ExprKind::Ref { place, mutability } => ExprKind::Ref { place, mutability },
            ExprKind::Block(exprs) => {
                ExprKind::Block(exprs.into_iter().map(|e| e.map_meta(f)).collect())
            }
            ExprKind::Tuple(exprs) => {
                ExprKind::Tuple(exprs.into_iter().map(|e| e.map_meta(f)).collect())
            }
            ExprKind::Bind(vars) => ExprKind::Bind(vars),
            ExprKind::Call => ExprKind::Call,
            ExprKind::Type(tid) => ExprKind::Type(tid),
            ExprKind::UncheckedCast => ExprKind::UncheckedCast,
            ExprKind::UntypedEq => ExprKind::UntypedEq,
            ExprKind::UntypedNe => ExprKind::UntypedNe,
            ExprKind::UntypedLt => ExprKind::UntypedLt,
            ExprKind::UntypedLe => ExprKind::UntypedLe,
            ExprKind::UntypedGt => ExprKind::UntypedGt,
            ExprKind::UntypedGe => ExprKind::UntypedGe,
            ExprKind::Add(tid) => ExprKind::Add(tid),
            ExprKind::Sub(tid) => ExprKind::Sub(tid),
            ExprKind::Mul(tid) => ExprKind::Mul(tid),
            ExprKind::Pack => ExprKind::Pack,
            ExprKind::Unpack => ExprKind::Unpack,
            ExprKind::SizeOf => ExprKind::SizeOf,
            ExprKind::Match(m) => {
                let cases = m
                    .cases
                    .into_iter()
                    .map(|case| MatchCase {
                        pattern: case.pattern,
                        expr: Box::new(case.expr.map_meta(f)),
                    })
                    .collect();

                let finally = m.finally.map(|e| Box::new(e.map_meta(f)));

                ExprKind::Match(MatchExpr { cases, finally })
            }
            ExprKind::While { condition, body } => ExprKind::While {
                condition: condition.into_iter().map(|e| e.map_meta(f)).collect(),
                body: Box::new(body.map_meta(f)),
            },

            ExprKind::If(if_expr) => ExprKind::If(IfExpr {
                then: Box::new(if_expr.then.map_meta(f)),
                otherwise: Box::new(if_expr.otherwise.map_meta(f)),
            }),
            ExprKind::Read => ExprKind::Read,
            ExprKind::Write => ExprKind::Write,
        };

        Expr {
            expr: kind,
            meta: f(self.meta),
        }
    }
}

impl<'src, Meta> Into<Vec<Expr<'src, Meta>>> for Expr<'src, Meta> {
    fn into(self) -> Vec<Expr<'src, Meta>> {
        vec![self]
    }
}
