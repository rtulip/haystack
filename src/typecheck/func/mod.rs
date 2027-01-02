use std::{fmt::Debug, unreachable};

use crate::typecheck::{
    environment::{Environment, TypePredicate},
    expr::Expr,
    types::{
        typ::{FunctionType, StackState, Type},
        type_id::TypeId,
        type_var::TypeVar,
    },
    typestore::{inference::InferenceError, MemberLookup, TypeStore},
};

use super::constraint::ConstraintOrigin;

#[derive(Debug, PartialEq, Eq, Clone)]
pub struct Function<'src, Meta> {
    pub ty: FunctionType,
    pub params: Vec<TypeVar>,
    pub predicates: Vec<TypePredicate>,
    pub expr: Expr<'src, Meta>,
}

impl<'src, Meta> Function<'src, Meta>
where
    Meta: std::fmt::Debug + Clone,
{
    pub fn new<Input, Output, Preds, Vars>(
        input: Input,
        output: Output,
        params: Vars,
        predicates: Preds,
        expr: Expr<'src, Meta>,
    ) -> Self
    where
        Input: Into<Vec<TypeId>>,
        Output: Into<StackState>,
        Vars: Into<Vec<TypeVar>>,
        Preds: Into<Vec<TypePredicate>>,
    {
        Self {
            ty: FunctionType {
                input: input.into(),
                output: output.into(),
            },
            params: params.into(),
            predicates: predicates.into(),
            expr,
        }
    }

    pub fn type_check<Lookup>(
        self,
        typestore: &mut TypeStore<Meta>,
        env: &Environment,
        lookup: &Lookup,
    ) -> Result<Function<'src, (Meta, TypeId)>, InferenceError<Meta>>
    where
        Meta: Debug + Clone + PartialEq + Eq,
        Lookup: MemberLookup,
    {
        typestore.solidify_vars(&self.params)?;
        let (mut env, associated_type_origins) =
            env.assume_predicates(typestore, &self.predicates, &self.expr.meta)?;

        let type_checked_expr =
            typestore.type_check(self.expr, &self.ty.input, &self.ty.output, &mut env, lookup)?;

        if !type_checked_expr.unbound.is_empty() {
            let mut vars: Vec<_> = type_checked_expr.unbound.into_iter().collect();
            vars.sort();

            for var in &vars {
                let root = typestore.lookup.find_key(*var);

                eprintln!("Unresolved variable: {var:?}");
                eprintln!("Representative: {root:?}");
                eprintln!("Solution: {:?}", typestore.lookup.get(root));
                eprintln!(
                    "Bounds: Lower: {} Upper {}",
                    typestore.fmt_many(typestore.bounds[root.0].lower.keys()),
                    typestore.fmt_many(typestore.bounds[root.0].upper.keys())
                );
            }

            return Err(InferenceError::unbound_var(
                vars[0],
                &ConstraintOrigin::UnboundVarInBody,
                &type_checked_expr.expr.meta.0,
            ));
        }

        let expr = type_checked_expr.expr.map_meta(&mut |(m, tid)| {
            let tid = typestore.normalize_ty(&env, tid, &m).unwrap().1;
            let tid = typestore.replace(tid, &associated_type_origins);
            let tid = typestore.lower(tid);

            (m, tid)
        });

        let tid = typestore.intern(Type::Function(self.ty));
        let tid = typestore.normalize_ty(&env, tid, &expr.meta.0).unwrap().1;

        let tid = typestore.replace(tid, &associated_type_origins);
        let tid = typestore.lower(tid);

        let Type::Function(ty) = typestore.get(tid).unwrap().clone() else {
            unreachable!()
        };

        Ok(Function {
            ty,
            params: self.params,
            predicates: self.predicates,
            expr,
        })
    }
}
