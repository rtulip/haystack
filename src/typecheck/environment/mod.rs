use std::{collections::HashMap, fmt::Debug, todo};

use crate::typecheck::{
    constraint::ConstraintOrigin,
    expr::Var,
    typ::{
        typ::{Projection, Type},
        type_id::TypeId,
        type_var::TypeVar,
    },
    typestore::{inference::InferenceError, TypeStore},
};

#[derive(Debug, Clone, Copy, Hash, PartialEq, Eq, PartialOrd, Ord, Default)]
pub struct TypeClassId(pub usize);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Coherence {
    Unique,
    Overlapping,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Variance {
    Covariant,
    Invariant,
    Contravariant,
}

impl Variance {
    pub fn compose(self, inner: Self) -> Self {
        match (self, inner) {
            (_, Variance::Invariant) | (Variance::Invariant, _) => Variance::Invariant,
            (Variance::Covariant, Variance::Covariant) => Variance::Covariant,
            (Variance::Covariant, Variance::Contravariant) => Variance::Contravariant,
            (Variance::Contravariant, Variance::Covariant) => Variance::Contravariant,
            (Variance::Contravariant, Variance::Contravariant) => Variance::Covariant,
        }
    }

    pub fn combine(left: Option<Self>, right: Option<Self>) -> Option<Self> {
        match (left, right) {
            (None, None) => None,
            (None, Some(v)) | (Some(v), None) => Some(v),
            (Some(left), Some(right)) => {
                if left == right {
                    Some(left)
                } else {
                    Some(Variance::Invariant)
                }
            }
        }
    }
}

#[derive(Debug, Clone)]
pub struct Interface {
    pub vars: Vec<TypeVar>,
    pub associated_types_count: usize,
    pub coherence: Coherence,
}

#[derive(Debug, Clone)]
pub struct InterfaceFunction {
    pub var: Var,
    pub scheme: Scheme,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InterfaceImpl {
    pub cid: TypeClassId,
    pub vars: Vec<TypeVar>,
    pub args: Vec<TypeId>,
    pub associated_types: Vec<TypeId>,
    pub predicates: Vec<TypePredicate>,
    pub coherence: Coherence,
}

#[derive(Debug, Clone)]
pub struct QualifiedInterfaceImpl {
    pub cid: TypeClassId,
    pub args: Vec<TypeId>,
    pub associated_types: Vec<TypeId>,
    pub predicates: Vec<TypePredicate>,
    pub coherence: Coherence,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TypePredicate {
    pub cid: TypeClassId,
    pub args: Vec<TypeId>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Scheme {
    pub vars: Vec<TypeVar>,
    pub tid: TypeId,
    pub predicates: Vec<TypePredicate>,
}

impl Scheme {
    pub fn new<Vars, Preds>(vars: Vars, tid: TypeId, preds: Preds) -> Scheme
    where
        Vars: Into<Vec<TypeVar>>,
        Preds: Into<Vec<TypePredicate>>,
    {
        Scheme {
            vars: vars.into(),
            tid,
            predicates: preds.into(),
        }
    }
}

#[derive(Debug)]
pub struct QualifiedType {
    pub tid: TypeId,
    pub predicates: Vec<TypePredicate>,
}

/// Environment
///
/// This is a map from all variables in scope to an Type Scheme.
#[derive(Debug, Clone)]
pub struct Environment {
    pub typeclasses: Vec<Interface>,
    pub impls: HashMap<TypeClassId, Vec<InterfaceImpl>>,
    pub idents: HashMap<Var, Scheme>,
    next_var: usize,
}

impl Environment {
    pub fn new() -> Environment {
        Environment {
            typeclasses: vec![],
            impls: HashMap::new(),
            idents: HashMap::new(),
            next_var: 0,
        }
    }

    pub fn fresh_var(&mut self) -> Var {
        let v = self.next_var;
        self.next_var += 1;
        Var(v)
    }

    pub fn add_typeclass(&mut self, iface: Interface) -> TypeClassId {
        let cid = TypeClassId(self.typeclasses.len());
        self.typeclasses.push(iface);

        cid
    }

    fn impls_overlap<M>(
        &self,
        env: &Environment,
        typestore: &mut TypeStore<M>,
        a: &InterfaceImpl,
        b: &InterfaceImpl,
        meta: &M,
    ) -> Result<(), InferenceError<M>>
    where
        M: Debug + Clone + PartialEq + Eq,
    {
        assert!(a.cid == b.cid);
        assert!(a.args.len() == b.args.len());

        if self.typeclasses[a.cid.0].coherence == Coherence::Overlapping
            && a.coherence == Coherence::Overlapping
            && b.coherence == Coherence::Overlapping
        {
            return Ok(());
        }

        let q_a = typestore.freshen_impl(a, meta);
        let q_b = typestore.freshen_impl(b, meta);
        if q_a
            .args
            .into_iter()
            .zip(q_b.args.into_iter())
            .all(|(a, b)| typestore.unify_ty_ty(env, a, b, meta).is_ok())
        {
            Err(InferenceError::conflicting_impls(
                a.cid,
                a.clone(),
                b.clone(),
                &ConstraintOrigin::ConflictingImpls,
                meta,
            ))
        } else {
            Ok(())
        }
    }

    pub fn add_impl<M>(
        &mut self,
        typestore: &mut TypeStore<M>,
        cid: TypeClassId,
        iface_impl: InterfaceImpl,
        meta: &M,
    ) -> Result<(), InferenceError<M>>
    where
        M: Debug + Clone + PartialEq + Eq,
    {
        assert_eq!(cid, iface_impl.cid);

        if self.typeclasses[cid.0].vars.len() != iface_impl.args.len() {
            todo!("Error: wrong number of args")
        }

        if let Some(impls) = self.impls.get(&cid) {
            impls
                .iter()
                .map(|i| self.impls_overlap(&self, typestore, i, &iface_impl, meta))
                .collect::<Result<Vec<_>, _>>()?;
        }

        if let Some(impls) = self.impls.get_mut(&cid) {
            assert!(impls
                .iter()
                .find(|impl_| impl_.args == iface_impl.args)
                .is_none());
            impls.push(iface_impl);
        } else {
            self.impls.insert(cid, vec![iface_impl]);
        }
        Ok(())
    }

    pub fn get_var(&self, var: &Var) -> Option<&Scheme> {
        self.idents.get(var)
    }

    pub fn bind_scheme(&mut self, var: Var, scheme: Scheme) -> Option<Scheme> {
        self.idents.insert(var, scheme)
    }

    pub fn bind(&mut self, var: Var, tid: TypeId) -> Option<Scheme> {
        self.idents.insert(
            var,
            Scheme {
                vars: vec![],
                tid,
                predicates: vec![],
            },
        )
    }

    pub fn get_impls(&self, cid: &TypeClassId) -> Option<&Vec<InterfaceImpl>> {
        self.impls.get(cid)
    }

    pub fn get_typeclass(&self, cid: TypeClassId) -> &Interface {
        &self.typeclasses[cid.0]
    }

    pub fn assume_predicates<M>(
        &self,
        typestore: &mut TypeStore<M>,
        predicates: &[TypePredicate],
        meta: &M,
    ) -> Result<(Self, HashMap<TypeVar, TypeId>), InferenceError<M>>
    where
        M: Debug + Clone + PartialEq + Eq,
    {
        let mut env = self.clone();

        let mut associated_type_origins = HashMap::new();

        for p in predicates {
            let (unbound, p) = typestore.substitute_predicate(p);
            if !unbound.is_empty() {
                todo!(
                    "{:?}: I'd expect that predicates are concrete for typechecking functions",
                    meta
                );
            }

            let associated_types = (0..env.typeclasses[p.cid.0].associated_types_count)
                .map(|idx| {
                    let tyvar = typestore.fresh_type_var();

                    let projection = typestore.intern(Type::Projection(Projection {
                        cid: p.cid,
                        args: p.args.clone(),
                        idx,
                    }));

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
                coherence: Coherence::Unique,
            };

            env.add_impl(typestore, p.cid, p_impl, meta)?;
        }

        Ok((env, associated_type_origins))
    }
}
