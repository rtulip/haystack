use std::collections::HashMap;

use crate::typecheck::{constraint::ConstraintOrigin, types::type_id::TypeId};

#[derive(Debug, Clone)]
pub struct BoundOrigin<M> {
    pub meta: M,
    pub origin: ConstraintOrigin,
}

#[derive(Debug, Clone)]
pub struct TypeVarBounds<M> {
    pub lower: HashMap<TypeId, BoundOrigin<M>>,
    pub upper: HashMap<TypeId, BoundOrigin<M>>,
}
