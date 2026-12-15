(* What bounded model checking searches for: a path that exhibits a
   candidate finding, one that reaches a state, or one that ends stuck *)
type probe = Candidate of int | Reach of string | Stuck of string | Vacuity of int

type triage = {
  target : probe -> probe Bmc.target;
  fields : string list;
  reached : string;
  unreached : int -> string;
}

type candidate = { finding : Ears.Finding.finding; triage : triage option }

let settled finding = { finding; triage = None }
let at_step holds id = Bmc.At_step (id, holds)
let steps n = Printf.sprintf "%d step%s" n (if n = 1 then "" else "s")

type context = {
  ts : Transition_system.t;
  s : Symbolic.state;
  e : Transition_system.step;
  background : unit -> Z3.Solver.solver;
  event_fields : string -> string list;
  witness : Z3.Solver.solver -> fields:string list -> event:string -> Ears.Finding.witness option;
}
