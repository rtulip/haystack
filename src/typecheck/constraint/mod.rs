use std::fmt::Debug;

use crate::typecheck::{
    environment::TypePredicate,
    types::{
        typ::{Stack, StackState},
        type_id::TypeId,
    },
};

use super::{expr::Var, types::typ::Mutability};

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Member {
    Named(String),
    Idx(usize),
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ConstraintType {
    Equal(TypeId, TypeId),
    Subtype {
        subty: TypeId,
        superty: TypeId,
    },
    Join {
        output: TypeId,
        inputs: Vec<TypeId>,
    },
    Unreachable(StackState),
    Predicate(TypePredicate),
    Arity {
        expected: Vec<TypeId>,
        found: Vec<TypeId>,
    },
    HasEnoughArgs {
        expected: Vec<TypeId>,
        found: Vec<TypeId>,
    },
    HasMember {
        base_tid: TypeId,
        member: Member,
        member_tid: TypeId,
    },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ConstraintOrigin {
    OutputUnreachable,
    OutputSubtyping {
        expected: Stack,
        found: Stack,
    },
    FunctionCall {
        input: Stack,
        expected: Stack,
    },
    Identifier(TypeId),
    Branching {
        fresh_stack: Stack,
        stacks: Vec<StackState>,
    },
    TakeRef {
        var: Var,
        mutability: Mutability,
    },
    StructDef,
    EnumDef,
    UnboundVarInBody,
    ConflictingImpls,
    IfCondition,
    TypeInstance(TypeId),
    NamedMemberAccess(TypeId),
    WhileCondition,
    PlaceProjection,
    WhileHeader {
        before: Box<StackState>,
        header: Box<StackState>,
        body: Box<StackState>,
    },
    CallExpr,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Constraint<M>
where
    M: Debug + Clone + PartialEq + Eq,
{
    pub constraint: ConstraintType,
    pub origin: ConstraintOrigin,
    pub meta: M,
}

impl<M> Constraint<M>
where
    M: Debug + Clone + PartialEq + Eq,
{
    pub fn new(constraint: ConstraintType, origin: ConstraintOrigin, meta: &M) -> Constraint<M> {
        Constraint {
            constraint,
            origin,
            meta: meta.clone(),
        }
    }
}
