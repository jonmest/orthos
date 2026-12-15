open Ears.Ast

type kind = Saga | Lease | Recurring

let string_of_kind = function Saga -> "saga" | Lease -> "lease" | Recurring -> "recurring"

type hint = {
  kind : kind;
  key : string;
  text : string;
  after : occurrence list;
  never : occurrence list;
  until : occurrence list;
  trigger : string option;
  reason : string;
}

(* --- Names --- *)

let contains ~sub s =
  let n = String.length sub and m = String.length s in
  let rec at i = i + n <= m && (String.sub s i n = sub || at (i + 1)) in
  at 0

let sounds_like words name =
  let name = String.lowercase_ascii name in
  List.exists (fun sub -> contains ~sub name) words

let failed_words =
  [ "cancel"; "refund"; "fail"; "reject"; "expire"; "revok"; "void"; "abort"; "declin"; "dead" ]

let sounds_failed = sounds_like failed_words

let sounds_final =
  sounds_like
    (failed_words
    @ [
        "close";
        "delet";
        "complet";
        "done";
        "terminat";
        "archiv";
        "finish";
        "settle";
        "retire";
        "remov";
      ])

(* The first word of a CamelCase name, lowercase: [ChargeCard] is [charge] *)
let verb name =
  let n = String.length name in
  let rec stop i = if i < n && Char.lowercase_ascii name.[i] = name.[i] then stop (i + 1) else i in
  String.lowercase_ascii (String.sub name 0 (if n = 0 then 0 else stop 1))

(* A command that does something outside worth undoing, by its verb *)
let sounds_effect name =
  List.mem (verb name)
    [ "charge"; "capture"; "pay"; "transfer"; "debit"; "reserve"; "book"; "withdraw"; "lock" ]

(* A command that undoes one *)
let sounds_undo =
  sounds_like
    [
      "refund";
      "release";
      "revert";
      "rollback";
      "undo";
      "compensat";
      "reverse";
      "credit";
      "unlock";
      "unreserve";
      "void";
    ]

let names (sigs : signature list) = List.map (fun (s : signature) -> s.sig_name) sigs

let acquires (spec : spec) c =
  List.exists
    (fun o ->
      o.effect_command = c
      && List.exists (function Acquire _ -> true | Release _ | Release_all _ -> false) o.effects)
    spec.obligations

let declares_effects (spec : spec) c = List.exists (fun o -> o.effect_command = c) spec.obligations

(* --- Saga --- *)

(* Every rule that emits the command ends the lifecycle: nothing can
   follow it to leave it uncompensated *)
let only_at_the_end (spec : spec) c =
  let terminal = terminal_states spec in
  List.for_all
    (fun (r : rule) ->
      match r.kind with
      | EventDriven { outcome = Transition { target; commands; _ }; _ }
        when List.exists (fun e -> e.cmd_name = c) commands -> (
          match target with Goto t -> List.mem t terminal | Stay -> false)
      | EventDriven _ | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> true)
    spec.rules

let saga (spec : spec) =
  let irreversible = commands_with spec Irreversible in
  let commands = names spec.commands in
  let effects =
    List.filter
      (fun c ->
        (List.mem c irreversible || acquires spec c || sounds_effect c)
        && (not (sounds_undo c))
        && not (only_at_the_end spec c))
      commands
  in
  let failures = List.filter sounds_failed (terminal_states spec) in
  List.concat_map
    (fun c ->
      let undo =
        List.filter (fun k -> k <> c && (List.mem k irreversible || sounds_undo k)) commands
      in
      let without =
        match undo with
        | [] -> "with nothing undone"
        | ks -> "with none of " ^ String.concat ", " ks ^ " emitted"
      in
      List.map
        (fun t ->
          {
            kind = Saga;
            key = Printf.sprintf "saga:%s:%s" c t;
            text = Printf.sprintf "Once %s is emitted, can %s be entered %s?" c t without;
            after = [ Emits c ];
            never = [ Enters t ];
            until = List.map (fun k -> Emits k) undo;
            trigger = None;
            reason = Printf.sprintf "saga: %s is an effect, and %s ends the lifecycle badly" c t;
          })
        failures)
    effects

(* --- Lease --- *)

let acquire_prefixes = [ "Acquire"; "Reserve"; "Lock"; "Hold"; "Allocate"; "Claim"; "Lease" ]
let release_prefixes = [ "Release"; "Unlock"; "Free"; "Deallocate"; "Unreserve"; "Return" ]

let strip_prefix p s =
  let n = String.length p in
  if String.length s > n && String.sub s 0 n = p then Some (String.sub s n (String.length s - n))
  else None

(* [R] releases what [A] acquires, by their names: the same rest after an
   acquire and a release word ([ReserveSeat], [ReleaseSeat]), or [Un]
   before the acquire ([Lock], [Unlock]) *)
let releases a r =
  r = "Un" ^ String.uncapitalize_ascii a
  || List.exists
       (fun pa ->
         match strip_prefix pa a with
         | Some rest -> List.exists (fun pr -> strip_prefix pr r = Some rest) release_prefixes
         | None -> false)
       acquire_prefixes

let lease (spec : spec) =
  let commands = names spec.commands in
  let ends = terminal_states spec in
  if ends = [] then []
  else
    List.concat_map
      (fun a ->
        if declares_effects spec a then []
        else
          List.filter_map
            (fun r ->
              if r <> a && releases a r then
                Some
                  {
                    kind = Lease;
                    key = Printf.sprintf "lease:%s:%s" a r;
                    text = Printf.sprintf "Once %s is emitted, can the lifecycle end before %s?" a r;
                    after = [ Emits a ];
                    never = List.map (fun t -> Enters t) ends;
                    until = [ Emits r ];
                    trigger = None;
                    reason =
                      Printf.sprintf
                        "lease: %s releases what %s acquires (by their names), and no resource is \
                         declared for leaked-obligation to check"
                        r a;
                  }
              else None)
            commands)
      commands

(* --- Recurring --- *)

(* The commands a rule emits without changing the state, with the rule *)
let recurring_commands (spec : spec) =
  List.concat_map
    (fun (r : rule) ->
      match r.kind with
      | EventDriven { guard; outcome = Transition { target; commands; _ }; _ } ->
          let stays =
            match target with Stay -> true | Goto s -> guard_states spec guard = [ s ]
          in
          if stays then List.map (fun c -> (c.cmd_name, r.id)) commands else []
      | EventDriven { outcome = Reject _ | Ignore _; _ }
      | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
          [])
    spec.rules

let recurring (spec : spec) ~marked =
  let persists = commands_with spec Persists in
  let terminal = terminal_states spec in
  let states =
    List.filter
      (fun s -> sounds_final s && (not (List.mem s terminal)) && not (List.mem s marked))
      spec.states
  in
  let seen = ref [] in
  List.concat_map
    (fun (c, rule) ->
      if List.mem c persists || List.mem c !seen then []
      else (
        seen := c :: !seen;
        List.map
          (fun s ->
            {
              kind = Recurring;
              key = Printf.sprintf "recurring:%s:%s" s c;
              text = Printf.sprintf "After %s, can %s still be emitted?" s c;
              after = [ Enters s ];
              never = [ Emits c ];
              until = [];
              trigger = Some s;
              reason =
                Printf.sprintf
                  "recurring: %s emits %s without changing the state, and %s sounds final" rule c s;
            })
          states))
    (recurring_commands spec)

let recognise spec ~marked = saga spec @ lease spec @ recurring spec ~marked
