use std::collections::HashSet;

use crate::typecheck::types::type_id::TypeId;

#[derive(Debug, Default)]
pub struct TypeVarBounds {
    pub solution: Option<TypeId>,
    pub lower: HashSet<TypeId>,
    pub upper: HashSet<TypeId>,
}
