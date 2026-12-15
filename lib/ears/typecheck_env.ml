(* What the checks share: the context and scope they carry, and where findings are reported. *)

open Ast
open Finding
open Suggest
open Vty

let builtin_types = [ "Int"; "Bool"; "String"; "State"; "Set"; "Map" ]

(* The type a constant's name has where it is read: one of type Int or
   String names a literal, and mixes with any type of that base *)
let constant_vty ty =
  match ty with
  | TInt -> Num
  | TString -> Str
  | TBool | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _ | TMap _ -> vty_of_ty ty

let builtin_functions = [ "add"; "remove"; "put"; "set_status" ]

type ctx = {
  spec : spec;
  imported : (string * spec) list;
  aliases : string list;
  report : ids:string list -> line:int option -> kind -> string -> unit;
}

(* Where findings are reported (the rule IDs and source line they carry),
   the params in scope (an event's, or a predicate's in its body), and
   the predicates an expression may call: all of them, except in a
   predicate body, which may call only those defined before it *)
type scope = {
  ids : string list;
  line : int option;
  params : (string * vty) list;
  callable : predicate list;
  defining : string option;  (** the predicate whose body this is *)
  pinned : string option;
      (** the state the expression is evaluated in, when it is known to be one: the state of a
          [While in S] invariant, or the single state a rule's guard admits. *)
  admitted : string list;
      (** the states the expression may be evaluated in (from [While in S] or [guard_states]). A
          state-scoped payload field may be read or carried whenever every state in [admitted]
          declares it (F-20). *)
  context : string;  (** how the expression is scoped, for messages *)
  closed : string option;
      (** what the expression declares, when it may read only constants and configuration values (a
          constant's value, a configuration's [where]) rather than the entity: the names it may read
          are [visible] *)
  visible : string list;
  in_contract : bool;  (** a clause of a pure function's contract *)
}

(* The declarations, which have no rule ID or line of their own *)
let top =
  {
    ids = [];
    line = None;
    params = [];
    callable = [];
    defining = None;
    pinned = None;
    admitted = [];
    context = "";
    closed = None;
    visible = [];
    in_contract = false;
  }

let rule_scope ctx (rule : rule) =
  let pinned, admitted, context =
    match rule.kind with
    | StateDriven { state; _ } | StateForbidEmit { state; _ } -> (Some state, [ state ], "")
    (* A temporal rule names states, events and commands, and reads no field *)
    | Temporal _ -> (None, [], "")
    | Ubiquitous _ ->
        (None, ctx.spec.states, "an Every invariant holds in every state; scope it `While in S`")
    | EventDriven { guard; _ } -> (
        let admitted = guard_states ctx.spec guard in
        match guard_pinned_state ctx.spec guard with
        | Some s -> (Some s, [ s ], "")
        | None -> (
            match admitted with
            | [ s ] -> (Some s, [ s ], "")
            | _ ->
                ( None,
                  admitted,
                  "the rule's guard does not pin the state; add a top-level `status == S` to it" )))
  in
  {
    top with
    ids = [ rule.id ];
    line = Some rule.line;
    callable = ctx.spec.predicates;
    pinned;
    admitted;
    context;
  }

let find_predicate name predicates = List.find_opt (fun p -> p.pred_name = name) predicates

(* The predicates defined before [p] *)
let earlier_predicates (spec : spec) (p : predicate) =
  let rec take = function [] -> [] | q :: rest -> if q == p then [] else q :: take rest in
  take spec.predicates

(* The entity fields a predicate reads, through the predicates it calls *)
let rec predicate_fields (spec : spec) (p : predicate) =
  let callable = earlier_predicates spec p in
  let read acc x =
    match (var_name x, call_of x) with
    | Some v, _ ->
        if List.mem_assoc v spec.fields && not (List.mem_assoc v p.pred_params) then v :: acc
        else acc
    | None, Some (fn, _) -> (
        match find_predicate fn callable with
        | Some q -> predicate_fields spec q @ acc
        | None -> acc)
    | None, None -> acc
  in
  List.sort_uniq String.compare (fold_expr read [] p.pred_body)

let error ctx scope kind fmt = Printf.ksprintf (ctx.report ~ids:scope.ids ~line:scope.line kind) fmt

(* A payload field is read only where every state the expression may run in
   declares it (F-20); a predicate body is checked where the predicate is called *)
let check_in_state ctx scope field =
  if Option.is_none scope.defining then
    match field_scope ctx.spec field with
    | None -> ()
    | Some states ->
        let exists =
          scope.admitted <> [] && List.for_all (fun s -> List.mem s states) scope.admitted
        in
        if not exists then
          let where =
            match scope.pinned with
            | Some s -> Printf.sprintf "this expression is evaluated in %s" s
            | None -> scope.context
          in
          error ctx scope FieldOutOfState "field %s exists only in %s, but %s" field
            (String.concat ", " states)
            (if where = "" then "this expression is not scoped to one of them" else where)

(* The type of a constant or a configuration value *)
let constant_ty (spec : spec) name =
  match (find_const name spec, find_config name spec) with
  | Some c, _ -> Some (constant_vty c.const_ty)
  | None, Some c -> Some (vty_of_ty c.config_ty)
  | None, None -> None

let resolve_state ctx scope s =
  if not (List.mem s ctx.spec.states) then
    error ctx scope UnknownName "unknown state %s%s" s (suggest s ctx.spec.states)

let show = String.concat ", "

(* Names appearing more than once, in first-occurrence order *)
let duplicates names =
  let rec go seen dups = function
    | [] -> List.rev dups
    | n :: rest ->
        if List.mem n seen && not (List.mem n dups) then go seen (n :: dups) rest
        else go (n :: seen) dups rest
  in
  go [] [] names

let split_dotted_field name =
  match String.index_opt name '.' with
  | None -> None
  | Some i -> Some (String.sub name 0 i, String.sub name (i + 1) (String.length name - i - 1))
