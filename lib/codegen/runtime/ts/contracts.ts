/** Abandons a call that breaks a contract; see `ContractViolation`. */
class ContractBreach extends Error {
  readonly violation: ContractViolation;
  constructor(violation: ContractViolation) {
    super(`${violation.fn} breaks its contract: ${violation.kind} ${violation.clause}`);
    this.violation = violation;
  }
}

/** `run()`, or `broken(violation)` when a call it makes breaks a contract. */
function withContracts<T>(run: () => T, broken: (violation: ContractViolation) => T): T {
  try {
    return run();
  } catch (e) {
    if (e instanceof ContractBreach) return broken(e.violation);
    throw e;
  }
}
