# Generated Code Reference

`orthos gen` compiles a verified spec into a single, dependency-free module in **TypeScript**, **Rust**, or **OCaml**. Every target exposes the same conceptual API:

- **`create`** — construct a validated initial state,
- **`step`** — pure transition function returning an explicit 4-case outcome,
- **`encode`** / **`restore`** — versioned, hash-checked persistence with invariant re-checking,
- **`SPEC`** — domain name, version number, and SHA-256 spec hash.

---

## Type mapping

| `.orthos` type | TypeScript (`--target ts`) | Rust (`--target rust`) | OCaml (`--target ocaml`) |
| --- | --- | --- | --- |
| `Int` | `bigint` (exact) | `i64` (checked `+`/`-`, panics on overflow) | `int` (checked `+!`/`-!`, raises `Int_overflow`) |
| `Bool` | `boolean` | `bool` | `bool` |
| `String` | `string` | `String` | `string` |
| `Enum` | `"A" \| "B" \| ...` | `enum Name` (with `Name::ALL`, `name`, `from_name`) | `module Name` (`Name.t`, `Name.all`, `name`, `of_name`) |
| `Set<T>` | `readonly T[]` | `Vec<T>` | `t list` |
| `Map<K, V>` | `Readonly<Record<string, V>>` | `std::collections::BTreeMap<K, V>` | `(k * v) list` |
| `Map<Enum, V>` | `Readonly<Record<Enum, V>>` | `EnumMap<V>` (fixed array, `put`, `from_fn`) | `'v Enum.map` (`Enum.get`, `Enum.put`, `Enum.make`) |
| `Map<K, Alias>` | map to `AliasStatus` string union | `BTreeMap<K, AliasStatus>` | `(k * Alias_status.t) list` |
| `type Name = ...` | branded `Name` with `Name.of` | newtype `struct Name` | `module Name` with a private `t` |

> Generated code **never silently wraps integers or loses precision**: TypeScript uses `bigint`, Rust uses checked arithmetic even in release builds, and OCaml uses checked operators that raise `Int_overflow`.

---

## TypeScript (`--target ts`)

For a domain `Escrow`:

```ts
export const SPEC = {
  name: "Escrow",
  version: 1,
  hash: "sha256:...",
} as const;

export type EscrowStatus = "Created" | "Funded" | "Released" | "Disputed" | "Refunded" | "Cancelled";

export type EscrowState = {
  readonly [stateBrand]: true;
  readonly tag: EscrowStatus;
  readonly amount: bigint;
  readonly fee: bigint;
  // ...one field per declaration
};

export type EscrowEvent =
  | { readonly tag: "Fund"; readonly deposit_amount: bigint }
  | { readonly tag: "Cancel" }
  // ...one variant per event

export type EscrowCommand =
  | { readonly tag: "PersistState"; readonly state: EscrowState }
  | { readonly tag: "TransferToSeller" }
  // ...one variant per command

export type EscrowStepResult =
  | { readonly outcome: "transitioned"; readonly rule: string; readonly state: EscrowState; readonly commands: readonly EscrowCommand[] }
  | { readonly outcome: "rejected";     readonly rule: string; readonly reason: string; readonly state: EscrowState }
  | { readonly outcome: "ignored";      readonly rule: string; readonly reason: string; readonly state: EscrowState }
  | { readonly outcome: "unhandled";    readonly state: EscrowState };

export type EscrowInit = { readonly amount: bigint; /* scalar & total-map fields */ };
export type EscrowCreateResult =
  | { readonly ok: true;  readonly state: EscrowState }
  | { readonly ok: false; readonly errors: readonly RestoreError[] };

export type Persisted = {
  readonly spec: "Escrow";
  readonly version: number;
  readonly hash: string;
  readonly state: unknown;
};

export type RestoreResult =
  | { readonly ok: true;  readonly state: EscrowState; readonly migrated: readonly string[] }
  | { readonly ok: false; readonly errors: readonly RestoreError[] };

export function create(init: EscrowInit): EscrowCreateResult;
export function step(state: EscrowState, event: EscrowEvent): EscrowStepResult;
export function encode(state: EscrowState): Persisted;
export function restore(raw: unknown): RestoreResult;
```

When a state declares payload fields of its own (`Active { assignee: String }`), the common fields are factored into a `<Domain>Base` type and each status is an intersection with its payload, so `state.assignee` is available exactly where the type checker allows it.

`step` is a small router over one focused `handle<Event>` handler per event, and each guard carries the spec rule (`// @satisfies(...)`). A handler takes the state and, of the event and the context, only what its rules read.

### Fitting a TypeScript project

Three flags adapt the output to the project around it. They combine, and `--with-tests` follows them.

- `--out-dir DIR` writes `types.ts`, `core.ts` (`create`, `step`, `runCommand`), `codec.ts` (`parseEvent`, `encode`, `restore`) and an `index.ts` that exports all three. A frontend that neither stores state nor parses events from the wire imports `core.ts` and leaves the codec out.
- `--ts-number` compiles `Int` to `number` instead of `bigint`. Arithmetic is then exact only up to 2^53 - 1. A persisted `Int` is a decimal string in both modes, so a record written in one is read in the other.
- `--ts-camel-case` turns the spec's `snake_case` names into `lowerCamelCase` properties. `encode` and `restore` still read and write the spec's names.

Generated TypeScript compiles under `tsc --strict --noUnusedLocals --noUnusedParameters`. An exported function keeps a parameter its body does not read, named with a leading underscore.

Exclude generated files from your formatter: `orthos gen --check` compares the file byte for byte, so it reports a reformatted one (or one with an added license header) as hand-edited.

### Additional TypeScript targets

- `--target ts-test` (or `--target ts -o file.ts --with-tests`): generates a property-based test file checking invariants and forbidden emissions over randomized event sequences starting from `create`.
- `--target ts-sim`: generates a seeded deterministic simulator that emits ITF JSON traces (with `{"#bigint": "..."}` integers and step metadata in `#meta`) ready for `orthos verify`.

---

## Rust (`--target rust`)

Zero external crate dependencies (no `serde` required in the core):

- **Types:** `Status` enum, `<Domain>State` struct, `<Domain>Event` enum, `<Domain>Command` enum, `<Domain>Outcome` enum (`Transitioned { rule, state, commands }`, `Rejected { rule, reason, state }`, `Ignored { rule, reason, state }`, `Unhandled { state }`, with `outcome.state()`), `<Domain>Init`, `Persisted`, `<Domain>Raw`, and `RestoreError`.
- **Functions:**
  - `pub fn create(init: EscrowInit) -> Result<EscrowState, Vec<RestoreError>>`
  - `pub fn step(state: &EscrowState, event: EscrowEvent) -> EscrowOutcome`
  - `pub fn encode(state: &EscrowState) -> Persisted`
  - `pub fn restore(raw: Persisted) -> Result<EscrowState, Vec<RestoreError>>`
- **Persistence:** `Persisted` holds a `<Domain>Raw` struct whose fields are all `Option<...>` (with string names for statuses/enums and `Vec<(K, V)>` for maps), so your shell can deserialize JSON using whatever crate it prefers and hand the raw struct to `restore`.

---

## OCaml (`--target ocaml`)

Zero external library dependencies:

- **Types:** `status`, `state`, `event`, `command`, `outcome` (`Transitioned | Rejected | Ignored | Unhandled`, with `state_of_outcome`), `restore_error`, `Raw.t`, and `Persisted.t`.
- **Functions:**
  - `create ~field1 ~field2 ... : (state, restore_error list) result`
  - `step : state -> event -> outcome`
  - `encode : state -> Persisted.t`
  - `restore : Persisted.t -> (state, restore_error list) result`
- **Enums and sub-machine statuses:** each enum gets a submodule with `t`, `all`, `name`, and `of_name`; each imported sub-machine gets `<Alias>_status` with `t`, `name`, and `of_name`.

---

## State-scoped fields

A spec whose states declare their own fields ([State-scoped fields](spec-language.md#state-scoped-fields)) gets types where a field exists only in its states. For the `Payment` example:

```ts
export type PaymentState =
  | { readonly tag: "Pending"; readonly amount: bigint }
  | { readonly tag: "Authorized"; readonly amount: bigint; readonly auth_code: string }
  | { readonly tag: "Captured"; readonly amount: bigint; readonly auth_code: string; readonly capture_id: string };
```

```rust
pub enum PaymentPayload {
    Pending,
    Authorized { auth_code: String },
    Captured { auth_code: String, capture_id: String },
}
// PaymentState holds the payload: state.status() and state.payload()
```

```ocaml
module Payload : sig
  type t =
    | Pending
    | Authorized of { auth_code : string }
    | Captured of { auth_code : string; capture_id : string }
end
(* state is abstract: status state, payload state *)
```

`create` builds the initial state's payload from its inputs. `encode` writes a state's fields only in that state, and `restore` requires them there: a field of another state is not read. Raw records (`<Domain>Raw`, `Raw.t`) keep one optional field per name.

---

## Configuration

A spec with `config` declarations ([Configuration](spec-language.md#configuration)) gets a `configure` function. It checks every `where` once, and returns a configuration value that only it can build; `create`, `restore` and `step` take that value as their **last** argument. Nothing else changes: the state, the events, `encode` and the persisted record are the same as without configuration, so a deployment's settings are never stored with an entity. For `config floor_ms: Int where floor_ms >= 0` in a domain `Canary`:

```ts
export type CanaryConfigValues = { readonly floor_ms: bigint };
export type CanaryConfig = CanaryConfigValues & { readonly [__configured]: true }; // branded: only configure makes one
export type ConfigError = { readonly kind: "config"; readonly name: string };
export function configure(values: CanaryConfigValues): ConfigureResult; // { ok: true, config } | { ok: false, errors }
export function create(init: CanaryInit, config: CanaryConfig): CanaryCreateResult;
export function restore(raw: unknown, config: CanaryConfig): RestoreResult;
export function step(state: CanaryState, event: CanaryEvent, config: CanaryConfig): CanaryStepResult;
```

```rust
pub struct CanaryConfigValues { pub floor_ms: i64 }
pub struct CanaryConfig { /* private fields; getters floor_ms() */ }
pub struct ConfigError { pub name: &'static str }
pub fn configure(values: CanaryConfigValues) -> Result<CanaryConfig, Vec<ConfigError>>;
pub fn create(init: CanaryInit, config: &CanaryConfig) -> Result<CanaryState, Vec<RestoreError>>;
pub fn restore(raw: Persisted, config: &CanaryConfig) -> Result<Restored, Vec<RestoreError>>;
pub fn step(state: &CanaryState, event: CanaryEvent, config: &CanaryConfig) -> CanaryOutcome;
```

```ocaml
type config = private { floor_ms : int }
type config_error = Config of string
val configure : floor_ms:int -> (config, config_error list) result
val create : contract:int -> config -> (state, restore_error list) result
val restore : Persisted.t -> config -> (Restored.t, restore_error list) result
val step : state -> event -> config -> outcome
```

Why this shape: the configuration is an input of the pure core, like the event, so the core stays Sans-I/O and a shell that serves several deployments passes each its own. Checking the `where` in `configure` once, rather than in every `step`, keeps `step` total; the branded (TypeScript), private-field (Rust) or private (OCaml) type means a configuration that skipped the check does not type-check. `restore` re-checks the invariants under the configuration it is given, so a record that a lower setting allowed (a canary below a raised floor) is refused, not served.

The property tests (`runCorePropertyTests(initial, config)`) and the simulator (`runSimulation(initial, config, seed, steps)`) take the configuration too; the simulated trace records it in a `config` variable, which `orthos verify` checks against each `where`.

---

## Named and range types

Each `type` declaration ([Named and range types](spec-language.md#named-and-range-types)) becomes a type of its own in every target, with one checked way in. For `type Percent = Int in 0..100` and `type OrderId = String`:

```ts
export type Percent = bigint & { readonly [__PercentBrand]: true };
export const Percent: {
  of(value: bigint): { readonly ok: true; readonly value: Percent } | { readonly ok: false; readonly expected: string };
};
export type OrderId = string & { readonly [__OrderIdBrand]: true };
export const OrderId: { of(value: string): { readonly ok: true; readonly value: OrderId } };
```

```rust
pub struct Percent(i64);
impl Percent { pub fn get(self) -> i64 }
impl TryFrom<i64> for Percent { type Error = &'static str; } // Err("Percent (0..100)")
pub struct OrderId(String);
impl OrderId { pub fn as_str(&self) -> &str }
impl From<String> for OrderId {}
impl From<&str> for OrderId {}
```

```ocaml
module Percent : sig
  type t = private int
  val of_int : int -> (t, string) result   (* Error "Percent (0..100)" *)
end
module OrderId : sig
  type t = private string
  val of_string : string -> t
end
```

A type without a range has an unchecked constructor (`OrderId.of` returns only `ok`, Rust has `From`, OCaml returns `t`): the name only keeps two kinds of value apart. A range type's constructor checks the range. Reading the value back is free: a TypeScript brand is a `bigint` or a `string`, Rust has `get()` and `as_str()`, and an OCaml private type coerces (`(p :> int)`).

Fields, event params, command payloads and configuration values have their declared type, so `step` takes a `Percent` and cannot receive a value out of range. The boundaries check the untyped input: `parseEvent`, `create`, `restore` and (TypeScript) `configure` report a value out of range as `bad-field` with the type and its range as `expected`, such as `{ kind: "bad-field", field: "state.pct", expected: "Percent (0..100)" }`. In TypeScript a cast can forge a brand (`101n as Percent`), so `create` and `configure` check the range of their typed inputs again. Inside `step`, every value a rule computes for a range-typed slot is in range because lint proved it (`range-violation`); the generated code still builds it through the checked constructor, so a value out of range there (a spec that was not linted) fails loudly instead of being stored.

---

## Pure functions

A spec that declares pure functions ([Pure functions](spec-language.md#pure-functions)) gets a typed port for them: the shell implements the calculations, and the core takes the implementation as a parameter of `create`, `restore` and `step` (after the configuration, if any). The core stays Sans-I/O: it calls the functions, never anything else. Every call goes through a checked wrapper that checks the `requires` before the call and the `ensures` after it. A call that breaks either stops the step: the outcome is `contract-violated`, with the state unchanged and a typed violation that names the function, the clause, the arguments and (for an `ensures`) the result. For `pure fn refund(paid: Int, used_days: Int, period_days: Int) -> Int` in a domain `Subscription`:

```ts
export interface SubscriptionFunctions {
  readonly refund: (paid: bigint, used_days: bigint, period_days: bigint) => bigint;
}
export type RefundArgs = { readonly paid: bigint; readonly used_days: bigint; readonly period_days: bigint };
export type ContractViolation = {
  readonly fn: "refund";
  readonly kind: "requires" | "ensures" | "pure";
  readonly clause: string;           // "result <= paid"
  readonly args: RefundArgs;
  readonly result?: bigint;
};
export function refundViolation(args: RefundArgs, result?: bigint): ContractViolation | undefined;
export function checkedRefund(fns: SubscriptionFunctions, paid: bigint, used_days: bigint, period_days: bigint): bigint;
export const refundSamples: readonly RefundArgs[];
export function checkRefundContract(impl: SubscriptionFunctions["refund"], samples?: readonly RefundArgs[]): ContractViolation[];
export function create(init: SubscriptionInit, fns: SubscriptionFunctions): SubscriptionCreateResult;
export function restore(raw: unknown, fns: SubscriptionFunctions): RestoreResult;
export function step(state: SubscriptionState, event: SubscriptionEvent, fns: SubscriptionFunctions): SubscriptionStepResult;
// SubscriptionStepResult adds { outcome: "contract-violated"; violation: ContractViolation; state }
// RestoreError adds { kind: "contract"; violation: ContractViolation }
```

```rust
pub trait SubscriptionFunctions {
    fn refund(&self, paid: i64, used_days: i64, period_days: i64) -> i64;
}
pub struct RefundArgs { pub paid: i64, pub used_days: i64, pub period_days: i64 }
pub enum ContractClause { Requires(&'static str), Ensures(&'static str), Pure }
pub enum ContractViolation {
    Refund { clause: ContractClause, args: RefundArgs, result: Option<i64> },
}
pub fn refund_violation(args: RefundArgs, result: Option<i64>) -> Option<ContractViolation>;
pub fn refund_samples() -> Vec<RefundArgs>;
pub fn check_refund_contract(fns: &dyn SubscriptionFunctions, samples: &[RefundArgs]) -> Vec<ContractViolation>;
pub fn create(init: SubscriptionInit, fns: &dyn SubscriptionFunctions) -> Result<SubscriptionState, Vec<RestoreError>>;
pub fn restore(raw: Persisted, fns: &dyn SubscriptionFunctions) -> Result<Restored, Vec<RestoreError>>;
pub fn step(state: &SubscriptionState, event: SubscriptionEvent, fns: &dyn SubscriptionFunctions) -> SubscriptionOutcome;
// SubscriptionOutcome adds ContractViolated { violation, state }; RestoreError adds Contract { violation }
```

```ocaml
module type FUNCTIONS = sig
  val refund : paid:int -> used_days:int -> period_days:int -> int
end
type functions = (module FUNCTIONS)
module Refund_args : sig type t = { paid : int; used_days : int; period_days : int } end
type contract_clause = Requires of string | Ensures of string | Pure
type contract_violation =
  | Refund_violation of { clause : contract_clause; args : Refund_args.t; result : int option }
val refund_violation : ?result:int -> Refund_args.t -> contract_violation option
val refund_samples : Refund_args.t list
val check_refund_contract : functions -> Refund_args.t list -> contract_violation list
val create : paid:int -> period_days:int -> used_days:int -> refunded:int -> functions -> (state, restore_error list) result
val restore : Persisted.t -> functions -> (Restored.t, restore_error list) result
val step : state -> event -> functions -> outcome
(* outcome adds Contract_violated of { violation; state }; restore_error adds Contract of contract_violation *)
```

- `create`, `restore` and the invariant checks call the functions too, when the initial declaration or an invariant does; a broken contract there is a `contract` error.
- The `requires` clauses are checked in declaration order, then the `ensures` clauses; the violation names the first one broken.
- The arguments are evaluated as in the spec: the right operand of `and` (`or`) only when the left one holds (fails), so a guard such as `period_days > 0 and refund(...) > 0` makes no call that breaks the `requires`.
- `check<Fn>Contract` (`check_<fn>_contract`) tests an implementation on its own: every sample whose arguments meet the `requires` must give a result that meets the `ensures`, and the same result twice. The samples are small values, the neighbours of the contract's literals, and every Bool and enum value (at most 1000 per function). The property tests run it first, then fail on any `contract-violated` step.
- The simulator (`runSimulation(initial, config, fns, seed, steps)`) records each step's calls in a `calls` variable of the trace (`[{ fn, args, result }]`). `orthos verify` evaluates the spec's calls with the recorded results, and checks each recorded call against its contract (`trace-contract-violation`: a `requires`, an `ensures`, or two results for the same arguments); a call the spec makes that the trace does not record is `trace-missing-call`.

Why this shape: the calculation is the host's, so the core takes it as an input, like the event and the configuration, and stays pure. Lint proves the rules for every implementation that meets the contract; the checked wrapper is what makes that assumption hold at run time, so a wrong implementation stops a step with a named clause instead of storing a state the proofs never covered.

---

## `RestoreError` kinds

Both `create` and `restore` return every problem at once using the same error type:

| Error kind | When it is returned |
| --- | --- |
| `unknown-version` | Persisted record was written by a different spec version. |
| `hash-mismatch` | Same version number, but the spec's normalized content hash changed. |
| `unknown-state` | `status` is not a declared state of this spec. |
| `bad-field` | Field value has the wrong type, or is outside the range of its range type (includes path like `state.items[2]` and expected type, such as `Percent (0..100)`). |
| `missing-field` | A required field or total-map enum key is missing. |
| `invariant` | Values are well-typed but violate a rule (includes the rule ID, or `"initial"` for the `initial ... where` predicate). |
| `contract` | A pure function the initial declaration or an invariant calls broke its contract while the state was checked (see [Pure functions](#pure-functions)). |
