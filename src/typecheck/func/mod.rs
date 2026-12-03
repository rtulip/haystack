use std::{collections::HashMap, fmt::Debug, todo, vec};

use crate::typecheck::{
    environment::{Coherence, Environment, InterfaceImpl, TypePredicate}, expr::Expr, typ::{
        typ::{FunctionType, Projection, StackState, Type}, type_id::TypeId, type_var::TypeVar,
    }, typestore::{MemberLookup, TypeStore, inference::InferenceError},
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

        let mut env = env.clone();

        let mut associated_type_origins = HashMap::new();

        for p in &self.predicates {
            let (unbound, p) = typestore.substitute_predicate(p);
            if !unbound.is_empty() {
                todo!(
                    "{:?}: I'd expect that predicates are concrete for typechecking functions",
                    self.expr.meta
                );
            }

            

            let associated_types =
                (0..env.typeclasses[p.cid.0].associated_types_count)
                    .map(|idx| {
                        let tyvar = typestore.fresh_type_var();

                        let projection = typestore.intern(
                            Type::Projection(Projection {
                                cid: p.cid,
                                args: p.args.clone(),
                                idx,
                            })
                        );

                        associated_type_origins.insert(tyvar, projection);

                        typestore.intern(Type::RigidTypeVar(tyvar))
                    })
                    .collect();

            let p_impl = InterfaceImpl {
                cid: p.cid,
                vars: vec![],
                args: p.args,
                associated_types,
                predicates: vec![],
                coherence: Coherence::Overlapping,
            };

            env.add_impl(typestore, p.cid, p_impl, &self.expr.meta)?;
        }

        let (expr, unbound) =
            typestore.type_check(self.expr, &self.ty.input, &self.ty.output, &mut env, lookup)?;

        if !unbound.is_empty() {
            let mut vars: Vec<_> = unbound.into_iter().collect();
            vars.sort();

            return Err(InferenceError::unbound_var(
                vars[0],
                &ConstraintOrigin::UnboundVarInBody,
                &expr.meta.0,
            ));
        }

        let mut expr = expr.map_meta(&mut |(m, tid)| {
            let tid = typestore.normalize_ty(&env, tid, &m).unwrap().1;
            let tid = typestore.replace(
                tid,
                &associated_type_origins,
            );
            let tid = typestore.lower(tid);

            (m, tid)
        });

        let ty = FunctionType {
            input: self.ty.input,
            output: match &self.ty.output {
                StackState::Reachable(output) => StackState::Reachable(
                    output
                        .iter()
                        .map(|tid| typestore.normalize_ty(&env, *tid, &expr.meta.0).unwrap().1)
                        .collect(),
                ),
                StackState::Unreachable => StackState::Unreachable,
            },
        };

        Ok(Function {
            ty,
            params: self.params,
            predicates: self.predicates,
            expr,
        })
    }
}
