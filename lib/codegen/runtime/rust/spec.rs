/// The spec a core was generated from. A persisted record carries it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Spec {
    pub name: &'static str,
    pub version: i64,
    pub hash: &'static str,
}
