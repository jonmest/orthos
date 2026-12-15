open Finding_types
open Finding_kind

let rec string_of_value = function
  | Int n -> string_of_int n
  | Bool b -> string_of_bool b
  | String s -> Printf.sprintf "%S" s
  | State s | Opaque s -> s
  | Enum (e, v) -> e ^ "::" ^ v
  | Set members -> "{" ^ String.concat ", " (List.map string_of_value members) ^ "}"
  | Map entries ->
      "{"
      ^ String.concat ", "
          (List.map (fun (k, v) -> string_of_value k ^ ": " ^ string_of_value v) entries)
      ^ "}"

let string_of_witness w =
  List.map (fun (name, value) -> name ^ " = " ^ string_of_value value) w |> String.concat ", "

let string_of_call { fn; args; result } =
  Printf.sprintf "%s(%s) = %s" fn
    (String.concat ", " (List.map string_of_value args))
    (string_of_value result)

let string_of_emitted { command; args } =
  match args with
  | [] -> command
  | args ->
      Printf.sprintf "%s(%s)" command
        (String.concat ", " (List.map (fun (_, v) -> string_of_value v) args))

let string_of_step_outcome = function
  | Transitioned id -> id
  | Rejected id -> "rejected by " ^ id
  | Ignored id -> "ignored by " ^ id
  | Unhandled -> "unhandled: no rule matches"

(* --- Delta traces ---

   A path is shown as its initial state in full, then one block per step:
   the event, the rule that handled it, and only what the step changed. *)

type field_change = { field : string; before : value option; after : value option }

(* The status leads, the other fields keep their declared order *)
let status_first (w : witness) =
  let status, rest = List.partition (fun (name, _) -> name = Ast.state_field) w in
  status @ rest

let field_changes ~before ~after =
  let differs (name, v) = List.assoc_opt name before <> Some v in
  let entered_or_changed =
    List.filter_map
      (fun ((name, v) as f) ->
        if differs f then Some { field = name; before = List.assoc_opt name before; after = Some v }
        else None)
      (status_first after)
  in
  let left =
    List.filter_map
      (fun (name, v) ->
        if List.mem_assoc name after then None
        else Some { field = name; before = Some v; after = None })
      (status_first before)
  in
  entered_or_changed @ left

let string_of_field_change { field; before; after } =
  let show = function Some v -> string_of_value v | None -> "(absent)" in
  Printf.sprintf "%s: %s -> %s" field (show before) (show after)

let string_of_event step =
  match step.params with
  | [] -> step.event
  | ps -> Printf.sprintf "%s(%s)" step.event (string_of_witness ps)

let format_path ~header { config; initial; steps } =
  let detail s = "         " ^ s in
  let step_lines i before step =
    let head =
      Printf.sprintf "    %d. %s [%s]" i (string_of_event step)
        (string_of_step_outcome step.outcome)
    in
    let calls = List.map (fun c -> "call " ^ string_of_call c) step.calls in
    let changes =
      match field_changes ~before ~after:step.state with
      | [] -> [ "(no state change)" ]
      | cs -> List.map string_of_field_change cs
    in
    let emits =
      match step.commands with
      | [] -> []
      | cs -> [ "emit " ^ String.concat ", " (List.map string_of_emitted cs) ]
    in
    head :: List.map detail (calls @ changes @ emits)
  in
  let lines, _ =
    List.fold_left
      (fun (lines, (i, before)) step -> (lines @ step_lines i before step, (i + 1, step.state)))
      ([], (1, initial))
      steps
  in
  let config = match config with [] -> [] | c -> [ "    config: " ^ string_of_witness c ] in
  let initial =
    "    0. initial: "
    ^ match initial with [] -> "(no fields)" | w -> string_of_witness (status_first w)
  in
  String.concat "\n" ((header :: config) @ (initial :: lines))

let format_counterexample path =
  format_path path
    ~header:
      (Printf.sprintf "  counterexample (%d step%s from the initial state):"
         (List.length path.steps)
         (if List.length path.steps = 1 then "" else "s"))

let format_other_order path =
  format_path path
    ~header:"  other order (the last two events swapped, from the state before them):"

(* "file:line: error[kind] ids: message"; the location prefix is omitted
   when the finding has no line *)
let format_finding ?file f =
  let loc =
    match (file, f.line) with
    | Some file, Some l -> Printf.sprintf "%s:%d: " file l
    | None, Some l -> Printf.sprintf "line %d: " l
    | _, None -> ""
  in
  let ids = match f.rule_ids with [] -> "" | ids -> " " ^ String.concat ", " ids ^ ":" in
  let head =
    Printf.sprintf "%s%s[%s]%s %s" loc (string_of_severity f.severity) (string_of_kind f.kind) ids
      f.message
  in
  let witness =
    match f.witness with
    | Some (_ :: _ as w) -> [ "  witness: " ^ string_of_witness w ]
    | Some [] | None -> []
  in
  let counterexample = Option.to_list (Option.map format_counterexample f.counterexample) in
  let other_order = Option.to_list (Option.map format_other_order f.other_order) in
  String.concat "\n" ((head :: witness) @ counterexample @ other_order)
