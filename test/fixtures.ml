(* Small specs for test_equiv *)

(* Map lookups, Int sums and a configuration value *)
let ledger =
  {|domain Ledger {
  config limit: Int where limit > 0
  entity Ledger { holds: Map<String, Int>, total: Int }
  states { Open, Paused, Closed }
  initial Open where total == 0
  terminal Closed
  events { Hold(k: String, n: Int), Release(k: String), Pause, Resume, Close }
  commands { Reserve(k: String, n: Int), Free(k: String, n: Int), PersistState persists }
}

[L-01] Every Ledger shall have total >= 0 and total <= limit.

[L-02] When Hold(k, n) occurs,
       if (status == Open or status == Paused) and n > 0 and total + n <= limit and not (k in holds),
       the system shall stay
       and set holds = put(holds, k, n), total = total + n
       and emit PersistState, Reserve(k, n).
[L-03] When Hold(k, n) occurs,
       if (status == Open or status == Paused) and (n <= 0 or total + n > limit or k in holds),
       the system shall reject with "the hold does not fit".
[L-04] When Release(k) occurs,
       if status == Open and k in holds and holds[k] > 0,
       the system shall stay
       and emit PersistState, Free(k, holds[k]).
[L-05] When Release(k) occurs,
       if status == Open and not (k in holds and holds[k] > 0),
       the system shall ignore because "nothing is held under that key".
[L-06] When Pause occurs, if status == Open,
       the system shall transition to Paused and emit PersistState.
[L-07] When Resume occurs, if status == Paused,
       the system shall transition to Open and emit PersistState.
[L-08] When Close occurs, if status == Open or status == Paused,
       the system shall transition to Closed and emit PersistState.
|}

(* Two states the new spec merges into one *)
let toggle =
  {|domain Toggle {
  entity Toggle { n: Int }
  states { On, Off, Done }
  initial On where n == 0
  terminal Done
  events { Flip, Stop }
  commands { Flipped }
}

[T-01] When Flip occurs, if status == On, the system shall transition to Off and emit Flipped.
[T-02] When Flip occurs, if status == Off, the system shall transition to On and emit Flipped.
[T-03] When Stop occurs, if status == On or status == Off, the system shall transition to Done.
|}

let toggle_merged =
  {|domain Toggle {
  entity Toggle { n: Int }
  states { On, Done }
  initial On where n == 0
  terminal Done
  events { Flip, Stop }
  commands { Flipped }
}

[T-01] When Flip occurs, if status == On, the system shall stay and emit Flipped.
[T-03] When Stop occurs, if status == On, the system shall transition to Done.
|}

let merge_map = "equivalence Toggle\n\n[EQ-01] Off -> On.\n"

(* An invariant that is not inductive: restore accepts b < 0 *)
let counter =
  {|domain Counter {
  entity Counter { a: Int, b: Int }
  states { Open, Closed }
  initial Open where a == 0 and b == 0
  terminal Closed
  events { Inc, Close }
  commands { }
}

[C-01] Every Counter shall have a >= 0.
[C-02] When Inc occurs, if status == Open,
       the system shall stay and set a = a + b.
[C-03] When Close occurs, if status == Open,
       the system shall transition to Closed.
|}

(* A pure function whose [requires] a guard establishes before the call *)
let fee =
  {|domain Fee {
  entity Fee { amount: Int }
  states { Open, Done }
  initial Open where amount == 0
  terminal Done
  events { Charge(n: Int) }
  commands { Bill(c: Int) }

  pure fn fee(n: Int) -> Int
    requires n > 0
    ensures result >= 0
}

[F-01] When Charge(n) occurs, if status == Open and n > 0 and fee(n) > 0,
       the system shall transition to Done and set amount = fee(n) and emit Bill(fee(n)).
[F-02] When Charge(n) occurs, if status == Open and not (n > 0 and fee(n) > 0),
       the system shall reject with "no fee is due".
|}
