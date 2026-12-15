(* The generated core for examples/subscription/subscription.orthos takes the
   shell's implementation of [refund] and checks its contract at every
   call: a result that breaks the ensures, or arguments that break the
   requires, make the step a typed contract violation that names the
   function, the clause and the arguments, with the state unchanged. *)

module S = Subscription

module Prorated = struct
  let refund ~paid ~used_days ~period_days = paid * (period_days - used_days) / period_days
end

(* Refunds more than was paid: breaks [result <= paid] *)
module Generous = struct
  let refund ~paid ~used_days:_ ~period_days:_ = paid + 1
end

(* Gives a different answer every time *)
module Drifting = struct
  let calls = ref 0

  let refund ~paid:_ ~used_days:_ ~period_days:_ =
    incr calls;
    !calls
end

let prorated : S.functions = (module Prorated)
let generous : S.functions = (module Generous)
let drifting : S.functions = (module Drifting)
let args ~paid ~used_days ~period_days = { S.Refund_args.paid; used_days; period_days }

(* The clauses of the violations found *)
let clauses = List.map (fun (S.Refund_violation { clause; _ }) -> clause)

let settle state fns =
  match S.step state S.Cancel fns with
  | S.Transitioned { state; _ } -> S.step state S.Settle fns
  | S.Rejected _ | S.Ignored _ | S.Unhandled _ | S.Contract_violated _ ->
      failwith "Cancel did not transition"

let () =
  let state =
    match S.create ~paid:3000 ~period_days:30 ~used_days:0 ~refunded:0 prorated with
    | Ok state -> state
    | Error _ -> failwith "valid field values rejected"
  in
  let used = S.state_of_outcome (S.step state S.UseDay prorated) in
  (match settle used prorated with
  | S.Transitioned { state; commands; _ } ->
      if S.refunded state <> 2900 then failwith "prorated refund";
      if not (List.mem (S.PayOut { amount = 2900 }) commands) then
        failwith "PayOut carries the refund"
  | S.Rejected _ | S.Ignored _ | S.Unhandled _ | S.Contract_violated _ -> failwith "prorated refund");
  (* An implementation that breaks the ensures: the step is a typed violation *)
  (match settle state generous with
  | S.Contract_violated { violation; state } ->
      let expected =
        S.Refund_violation
          {
            clause = S.Ensures "result <= paid";
            args = args ~paid:3000 ~used_days:0 ~period_days:30;
            result = Some 3001;
          }
      in
      if violation <> expected then failwith "unexpected violation";
      if S.status state <> S.Cancelled then failwith "the state changed"
  | S.Transitioned _ | S.Rejected _ | S.Ignored _ | S.Unhandled _ ->
      failwith "expected a violation of [result <= paid]");
  (* Arguments that break the requires *)
  if
    clauses (Option.to_list (S.refund_violation (args ~paid:1 ~used_days:5 ~period_days:3)))
    <> [ S.Requires "used_days <= period_days" ]
  then failwith "expected a violation of [used_days <= period_days]";
  (* The contract checks *)
  if S.check_refund_contract prorated S.refund_samples <> [] then
    failwith "prorated breaks its contract";
  if
    not
      (List.mem (S.Ensures "result <= paid")
         (clauses (S.check_refund_contract generous S.refund_samples)))
  then failwith "generous passes its contract check";
  if
    not
      (List.mem S.Pure
         (clauses
            (S.check_refund_contract drifting [ args ~paid:1000 ~used_days:0 ~period_days:1 ])))
  then failwith "drifting passes its contract check"
