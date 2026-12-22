#[derive(Debug, Clone, Copy, Hash, PartialEq, Eq, PartialOrd, Ord)]
pub struct TypeVar(pub usize);
impl From<usize> for TypeVar {
    fn from(value: usize) -> Self {
        TypeVar(value)
    }
}

impl From<TypeVar> for usize {
    fn from(val: TypeVar) -> Self {
        val.0
    }
}
