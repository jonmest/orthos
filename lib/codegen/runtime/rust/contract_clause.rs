/// The clause of a contract a call breaks: a `requires` clause its
/// arguments break, an `ensures` clause its result breaks, or (found only
/// by the contract checks) purity: two results for the same arguments.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ContractClause {
    Requires(&'static str),
    Ensures(&'static str),
    Pure,
}
