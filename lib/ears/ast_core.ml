type ty =
  | TInt
  | TBool
  | TString
  | TState of string
  | TSet of ty
  | TMap of ty * ty  (** total when the key is an enum: it holds every key *)
  | TRef of string  (** a sub-machine imported under this alias *)
  | TEnum of string  (** a declared enum; the parser resolves names to it *)
  | TNamed of named
      (** a declared type ([type Percent = Int in 0..100]); the parser resolves names to it, so
          every use carries the declaration *)

(* A named type: nominal, so that two named types never mix, and with an
   optional range of the values it admits. Its values are its base's. *)
and named = {
  named_name : string;
  named_base : ty;  (** Int or String, once type-checked *)
  named_range : range option;  (** [in lo..hi], only on an Int: both bounds included *)
}

(* An interval of Ints; an absent bound is unbounded on that side *)
and range = { lo : int option; hi : int option }

let string_of_range { lo; hi } =
  let bound = function Some n -> string_of_int n | None -> "" in
  bound lo ^ ".." ^ bound hi

let rec string_of_ty = function
  | TInt -> "Int"
  | TBool -> "Bool"
  | TString -> "String"
  | TState _ -> "State"
  | TRef r | TEnum r -> r
  | TNamed n -> n.named_name
  | TSet t -> Printf.sprintf "Set<%s>" (string_of_ty t)
  | TMap (k, v) -> Printf.sprintf "Map<%s, %s>" (string_of_ty k) (string_of_ty v)

(* What a value of a named type must be, for messages and generated
   errors: ["Percent (0..100)"], or just the name without a range *)
let describe_named n =
  match n.named_range with
  | Some r -> Printf.sprintf "%s (%s)" n.named_name (string_of_range r)
  | None -> n.named_name

(* The declaration of a named type, as spec text *)
let string_of_named n =
  Printf.sprintf "type %s = %s%s" n.named_name (string_of_ty n.named_base)
    (match n.named_range with Some r -> " in " ^ string_of_range r | None -> "")

(* The range a value of the type must lie in, if it has one *)
let range_of = function
  | TNamed { named_range; _ } -> named_range
  | TInt | TBool | TString | TState _ | TSet _ | TMap _ | TRef _ | TEnum _ -> None

let within { lo; hi } n =
  (match lo with Some l -> l <= n | None -> true)
  && match hi with Some h -> n <= h | None -> true

(* The range admits every value of the other: it is no narrower *)
let range_contains outer inner =
  let below a b =
    match (a, b) with None, _ -> true | Some _, None -> false | Some x, Some y -> x <= y
  in
  let above a b =
    match (a, b) with None, _ -> true | Some _, None -> false | Some x, Some y -> x >= y
  in
  below outer.lo inner.lo && above outer.hi inner.hi

(* The type with every named type replaced by its base: how a value of it
   is represented (in Z3, in traces, in persisted records) *)
let rec erase = function
  | TNamed n -> erase n.named_base
  | TSet t -> TSet (erase t)
  | TMap (k, v) -> TMap (erase k, erase v)
  | (TInt | TBool | TString | TState _ | TRef _ | TEnum _) as t -> t

type binop = Eq | Neq | Lt | Lte | Gt | Gte | And | Or | Implies | Add | Sub | Mul | Div | Mod
type quantifier = All | Any

type expr =
  | Var of string
  | IntLit of int
  | BoolLit of bool
  | StringLit of string
  | StateLit of string
  | QualState of string * string  (** [Alias::State]: a sub-machine's state *)
  | EnumLit of string * string  (** [Enum::Value] *)
  | Quant of quantifier * string * string * expr
      (** [all v: Enum (body)] or [any v: Enum (body)] *)
  | BinOp of binop * expr * expr
  | Not of expr
  | In of expr * expr
  | Index of expr * expr
  | FieldAccess of expr * string
  | Call of string * expr list

let string_of_binop = function
  | Eq -> "=="
  | Neq -> "!="
  | Lt -> "<"
  | Lte -> "<="
  | Gt -> ">"
  | Gte -> ">="
  | And -> "and"
  | Or -> "or"
  | Implies -> "implies"
  | Add -> "+"
  | Sub -> "-"
  | Mul -> "*"
  | Div -> "/"
  | Mod -> "%"

(* How tightly an expression binds, as the parser reads it: [implies] binds
   loosest, then [or], [and], [not], comparisons and [in], [+] and [-],
   and atoms tightest *)
let precedence = function
  | BinOp (Implies, _, _) -> -1
  | BinOp (Or, _, _) -> 0
  | BinOp (And, _, _) -> 1
  | Not _ -> 2
  | BinOp ((Eq | Neq | Lt | Lte | Gt | Gte), _, _) | In _ -> 3
  | BinOp ((Add | Sub), _, _) -> 4
  | BinOp ((Mul | Div | Mod), _, _) -> 5
  | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
  | Index _ | FieldAccess _ | Call _ ->
      6

(* Encodes a record literal `R { f1: e1, f2: e2 }` as a synthetic [Call]
   before elaboration, avoiding churn across post-elaboration modules that
   match on [expr]. *)
let record_ctor_prefix = "@record:"

let make_record_lit name fields =
  let header = record_ctor_prefix ^ name ^ ":" ^ String.concat "," (List.map fst fields) in
  Call (header, List.map snd fields)

let decode_record_lit = function
  | Call (tag, args) when String.starts_with ~prefix:record_ctor_prefix tag -> (
      let rest =
        String.sub tag
          (String.length record_ctor_prefix)
          (String.length tag - String.length record_ctor_prefix)
      in
      match String.index_opt rest ':' with
      | None -> None
      | Some i ->
          let rname = String.sub rest 0 i in
          let fstr = String.sub rest (i + 1) (String.length rest - i - 1) in
          let fnames = if fstr = "" then [] else String.split_on_char ',' fstr in
          if List.length fnames = List.length args then Some (rname, List.combine fnames args)
          else None)
  | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
  | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
      None

(* Source syntax, for messages: parses back to the same expression, with
   parentheses only where precedence needs them (and around the operand
   of [not], for readability) *)
let rec string_of_expr e =
  let operand min e =
    if precedence e < min then "(" ^ string_of_expr e ^ ")" else string_of_expr e
  in
  match decode_record_lit e with
  | Some (rname, fields) ->
      Printf.sprintf "%s { %s }" rname
        (List.map (fun (f, v) -> Printf.sprintf "%s: %s" f (string_of_expr v)) fields
        |> String.concat ", ")
  | None -> (
      match e with
      | IntLit n -> string_of_int n
      | BoolLit b -> string_of_bool b
      | StringLit s -> Printf.sprintf "%S" s
      | StateLit s | Var s -> s
      | QualState (m, s) | EnumLit (m, s) -> m ^ "::" ^ s
      | Quant (q, v, e, body) ->
          Printf.sprintf "%s %s: %s (%s)"
            (match q with All -> "all" | Any -> "any")
            v e (string_of_expr body)
      | Not e -> "not " ^ operand 4 e
      | In (a, b) -> operand 4 a ^ " in " ^ operand 4 b
      | Index (m, k) -> Printf.sprintf "%s[%s]" (string_of_expr m) (string_of_expr k)
      | FieldAccess ((Index _ as b), f) -> Printf.sprintf "%s->%s" (string_of_expr b) f
      | FieldAccess (b, f) -> Printf.sprintf "%s.%s" (string_of_expr b) f
      | Call (fn, args) ->
          Printf.sprintf "%s(%s)" fn (List.map string_of_expr args |> String.concat ", ")
      | BinOp (op, l, r) ->
          (* [or], [and], [+] and [-] associate to the left; comparisons do
         not associate *)
          let left, right =
            match op with
            | Implies -> (0, -1)
            | Or -> (0, 1)
            | And -> (1, 2)
            | Eq | Neq | Lt | Lte | Gt | Gte -> (4, 4)
            | Add | Sub -> (4, 5)
            | Mul | Div | Mod -> (5, 6)
          in
          Printf.sprintf "%s %s %s" (operand left l) (string_of_binop op) (operand right r))

type import_decl = { import_path : string; import_alias : string }
type command_emit = { cmd_name : string; cmd_args : expr list }

(* Where a transition leaves the status *)
type target =
  | Goto of string  (** [transition to S] or [stay in S]: the status becomes S *)
  | Stay  (** [stay]: the status is unchanged, whatever it is *)

(* What an event-driven rule does when its guard holds. [Reject] and
   [Ignore] leave the state unchanged and emit nothing; their reason says
   why, so that a deliberately unhandled input is never a silent no-op. *)
type outcome =
  | Transition of { target : target; updates : (string * expr) list; commands : command_emit list }
  | Reject of string  (** reason: the input is invalid *)
  | Ignore of string  (** reason: the input is harmless and dropped *)

(* What a step can do, as a temporal rule names it. Each also holds, or
   not, at the start of a lifecycle: the initial state enters its state,
   and accepts and emits nothing. *)
type occurrence =
  | Enters of string  (** the status changes to this state *)
  | Accepts of string  (** a transition rule for this event fires (not a reject or ignore) *)
  | Emits of string  (** the step emits this command *)

(* A temporal rule: a safety pattern of Dwyer, Avrunin and Corbett's
   catalogue, over the steps of one lifecycle. Each list is a
   disjunction: one of its occurrences is enough. *)
type pattern =
  | Absence of { after : occurrence list; never : occurrence list; until : occurrence list }
      (** [After P, the system shall never Q.], or with [until R] ([... shall not Q until R.]): once
          P has occurred, no later step does Q, until a step does R; the step that does R is outside
          the scope. [until] is empty for the unscoped form. *)
  | Precedence of { occurs : occurrence list; only_after : occurrence list }
      (** [The system shall Q only after P.]: a step does Q only when P occurred before it, or in
          the same step *)

type rule_kind =
  | Ubiquitous of { entity : string; predicate : expr }
  | StateDriven of { state : string; entity : string; predicate : expr }
  | StateForbidEmit of { state : string; entity : string; commands : string list }
  | Temporal of pattern
  | EventDriven of {
      event : string;
      params : (string * ty option) list;
      guard : expr option;
      otherwise : bool;
      outcome : outcome;
    }

(* [line] is the 1-based source line of the rule's ID tag. [critical] is
   set by [@critical] after the ID ([[INV-01] @critical Every ...]): the
   safety rule must be proved for every reachable state, so evidence that
   is only bounded is a lint error instead of a note. Only safety rules can
   be critical; the parser refuses it on an event rule. *)
type rule = { id : string; kind : rule_kind; line : int; critical : bool }

(* A declared event (params) or command (payload fields) *)
type signature = { sig_name : string; sig_params : (string * ty) list; sig_line : int }

(* The events that answer a command: [Cmd(...) replies E1 | E2] in the
   commands block. While a reply is outstanding, every reply event must be
   handled (by a transition, a stay or an explicit ignore) in every state
   the machine can be in; lint checks it.

   With [correlated by k], [k] is a field of the entity that names the
   current attempt (a generation, a request id): the command carries it in
   its payload field [k], and each reply carries it back as its first
   param. Every emission of the command is a new attempt, and the replies
   of an earlier one may still arrive after it; lint checks that the
   command carries the field's new value and that no reply of a superseded
   attempt is ever applied ({!Correlation}). *)
type reply_decl = {
  request : string;  (** the command *)
  reply_events : string list;  (** in declaration order *)
  correlation : string option;  (** [correlated by k]: the entity field [k] *)
  reply_line : int;  (** 1-based source line of the command declaration *)
}

(* What a command does to a resource the entity must give back before its
   lifecycle ends (a stock reservation, a lock, a hold on funds):
   [Cmd(...) acquires r] takes one unit of [r], [releases r] gives one
   back, and [releases all r] gives back every unit held. Lint counts the
   units held with a ghost counter per resource (never in generated code)
   and reports a terminal state reached with a unit still held. *)
type resource_effect = Acquire of string | Release of string | Release_all of string

let resource_of_effect = function Acquire r | Release r | Release_all r -> r

(* The resource effects a command declares, after its payload (and
   replies) in the commands block *)
type obligation_decl = {
  effect_command : string;
  effects : resource_effect list;  (** in declaration order *)
  effect_line : int;  (** 1-based source line of the command declaration *)
}

(* What a command means for crash consistency. The shell executes a
   step's commands in emit order and may crash between any two.
   [Cmd persists] durably saves the entity's state when it is executed;
   until then a crash leaves the entity at its last saved state.
   [Cmd irreversible] has an effect the outside world keeps and that must
   not happen twice (moving money, shipping goods): emitted before the
   state is saved, a crash and a redelivery of the event repeat it. *)
type command_role = Persists | Irreversible

(* What an Int field of the entity is (FIND-07), after its type:
   [refunded: Int money at most captured]. A role is sugar: [money] and
   the bounds are invariants, [counter] a check that no transition lowers
   the field. *)
type field_role =
  | Money  (** never negative *)
  | Counter  (** never decreases *)
  | At_most of string  (** never above this field, constant or config value *)
  | At_least of string  (** never below it *)

type field_role_decl = { role_field : string; role : field_role; role_line : int }

(* The ID of a role's rule: the field and the role, [refunded:at-most:captured] *)
let field_role_id d =
  d.role_field ^ ":"
  ^
  match d.role with
  | Money -> "money"
  | Counter -> "counter"
  | At_most g -> "at-most:" ^ g
  | At_least g -> "at-least:" ^ g

(* The invariant a role means, if it is one *)
let field_role_predicate d =
  let f = Var d.role_field in
  match d.role with
  | Money -> Some (BinOp (Gte, f, IntLit 0))
  | At_most g -> Some (BinOp (Lte, f, Var g))
  | At_least g -> Some (BinOp (Gte, f, Var g))
  | Counter -> None

(* A named predicate: [define name(param: Type, ...) = body]. It is Bool,
   not recursive (a body calls only predicates defined before it), and
   calls to it are inlined before any check ({!Elaborate}); it exists so
   that a condition that recurs is written, and reviewed, once. *)
type predicate = {
  pred_name : string;
  pred_params : (string * ty) list;
  pred_body : expr;
  pred_line : int;  (** 1-based source line of the definition *)
}

(* A named constant: [const NAME: Type = value]. Its value is a closed
   expression (literals and constants declared before it), and every use
   is replaced by the value before any check ({!Elaborate}): a constant is
   a name for a number, not a variable. *)
type const_decl = {
  const_name : string;
  const_ty : ty;
  const_value : expr;
  const_line : int;  (** 1-based source line of the declaration *)
}

(* A configuration value: [config NAME: Type where predicate]. It is fixed
   when the system is deployed and unknown to the spec: the checks treat
   it as a symbolic value that satisfies [config_where] and never changes,
   so that what they prove holds for every allowed value; the generated
   core receives it from the shell and never persists it. *)
type config_decl = {
  config_name : string;
  config_ty : ty;
  config_where : expr option;
  config_line : int;  (** 1-based source line of the declaration *)
}

(* A pure function the host implements, behind a contract:
   [pure fn name(param: Type, ...) -> Type requires P ensures Q]. The spec
   never computes it: rules and invariants call it, the checks treat each
   call as a value constrained only by [fn_ensures] (once [fn_requires] is
   shown to hold where it is called), so what they prove holds for every
   implementation that meets the contract, and the generated core takes
   the implementation from the shell and checks the contract at every
   call. Each clause is one condition: [requires a and b] is two clauses,
   so that a violation, and a change, names the one it is about. In the
   [ensures] clauses, [result] is the value the call returns. *)
type fn_decl = {
  fn_name : string;
  fn_params : (string * ty) list;
  fn_result : ty;
  fn_requires : expr list;  (** over the params, in source order *)
  fn_ensures : expr list;  (** over the params and [result], in source order *)
  fn_line : int;  (** 1-based source line of the declaration *)
}

(* The name an [ensures] clause reads the returned value under *)
let result_name = "result"

(* [Call (conditional, [c; a; b])] is [a] when [c] holds, else [b]: no
   source can write it (no name starts with [#]); the proofs of a system's
   aggregates build it *)
let conditional = "#if"

(* The conditions of a [requires] or [ensures]: its top-level conjuncts *)
let rec conjuncts = function
  | BinOp (And, l, r) -> conjuncts l @ conjuncts r
  | ( Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
    | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ) as e ->
      [ e ]

(* A definitions file: [definitions { const ...  define ... }]. It holds
   constants and named predicates that several specs share, and no
   entity: its predicates read only their params, its constants and the
   predicates defined before them. A spec imports it under an alias and
   uses its names qualified ([compat::fits(...)], [compat::MAX]); linking
   ({!Link}) copies them into the spec under those names. *)
type definitions = {
  def_consts : const_decl list;  (** in declaration order *)
  def_predicates : predicate list;  (** in definition order *)
}

(* The name [alias::name] of a declaration linked from a definitions file *)
let qualify alias name = alias ^ "::" ^ name

(* The alias of the definitions file a qualified name comes from *)
let linked_from name =
  match String.index_opt name ':' with
  | Some i when i + 1 < String.length name && name.[i + 1] = ':' -> Some (String.sub name 0 i)
  | Some _ | None -> None

let is_linked name = Option.is_some (linked_from name)

(* The initial-state declaration: [initial <State> where <predicate>].
   Every assignment of field values that satisfies [init_where] and the
   invariants that apply in [init_state] is a valid initial state; Set and
   Map fields start empty. *)
type initial = {
  init_state : string;
  init_where : expr option;
  init_line : int;  (** 1-based source line of the declaration *)
}

(* The terminal declaration: [terminal <State>, ...]. A terminal state is
   where a lifecycle ends: no transition may fire in it. Lint reports a
   reachable state that is not terminal and in which no transition can
   fire (a deadlock). Without the declaration no state is terminal. *)
type terminal = {
  terminal_states : string list;
  terminal_line : int;  (** 1-based source line of the declaration *)
}

(* The ID that findings and generated validators use for the initial
   declaration. Rule IDs are upper case, so it never clashes with one. *)
let initial_id = "initial"

(* A Map keyed by an enum is total: it holds a value for every key *)
let is_total_map = function
  | TMap (TEnum _, _) -> true
  | TMap _ | TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TSet _ | TNamed _ -> false

(* Set fields and partial Map fields start empty, so they are not
   constructor inputs; a total map is, like a scalar field *)
let starts_empty = function
  | TSet _ -> true
  | TMap _ as t -> not (is_total_map t)
  | TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _ -> false

(* A value a witness shows in full: a scalar or a total map. A solver model
   gives a Set or a partial Map only at the keys some step wrote. *)
let is_shown_in_full ty = not (starts_empty ty)

(* The state field is not declared in the entity block: the parser adds it
   as the first field, so rules can test [status == State]. *)
let state_field = "status"

(* An enum declaration: [enum Slot { A, B, C }]. Its values are written
   [Slot::A]. *)
type enum_decl = {
  enum_name : string;
  enum_values : string list;  (** in declaration order *)
  enum_line : int;  (** 1-based source line of the declaration *)
}

(* A type declaration: [type Percent = Int in 0..100] or
   [type OrderId = String]. A named type is nominal: its values do not mix
   with another named type's, nor with plain values of its base (literals
   aside). A range is an assumption on every input of the type and an
   obligation on every value the rules make of it. *)
type type_decl = {
  type_named : named;
  type_line : int;  (** 1-based source line of the declaration *)
}

(* A record declaration: [record Build { id: String, contract: Int, sdk: Int }].
   Desugared to flat scalar fields by {!Elaborate.spec} so the solver and all
   backends see ordinary decidable fields (F-22). *)
type record_decl = {
  record_name : string;
  record_fields : (string * ty) list;  (** in declaration order *)
  record_line : int;  (** 1-based source line of the declaration *)
}

type spec = {
  imports : import_decl list;
      (** the specs imported as sub-machines; before linking ({!Link}), also the definitions files
      *)
  uses : import_decl list;
      (** the definitions files imported, once linked: their constants and predicates are in
          [consts] and [predicates] *)
  domain : string;
  version : int;
      (** [version N] in the domain block, 1 when absent: the version persisted records carry,
          bumped when the spec changes *)
  enums : enum_decl list;
  types : type_decl list;  (** in declaration order *)
  records : record_decl list;  (** in declaration order *)
  consts : const_decl list;
      (** the spec's constants, in declaration order, after those linked from the definitions files
          it imports (named [alias::NAME]) *)
  configs : config_decl list;  (** in declaration order *)
  entity_name : string;
  states : string list;
  payloads : (string * (string * ty) list) list;
      (** the fields a state declares in the states block ([Authorized { auth_code: String }]), for
          each state that declares some, in declaration order. A field in a state's payload exists
          only while the entity is in that state; [fields] also lists it (once, at its first
          declaration), so that the checks treat it as an ordinary field that is meaningful only in
          its states. *)
  initial : initial;
  terminal : terminal option;
  fields : (string * ty) list;
  events : signature list;
  commands : signature list;
  replies : reply_decl list;  (** the commands that declare replies, in order *)
  obligations : obligation_decl list;  (** the commands that declare resource effects, in order *)
  at_least_once : string list;
      (** the events marked [at-least-once], which may be delivered twice in a row: every rule for
          them must be idempotent *)
  timeout_events : string list;  (** the events marked [timeout] (ASYNC-02) *)
  waits_indefinitely : string list;  (** states explicitly marked [waits indefinitely] (ASYNC-02) *)
  roles : (string * command_role) list;
      (** the commands declared [persists] or [irreversible], in order *)
  field_labels : (string * string list) list;
      (** information-flow labels on entity/payload fields (TYPE-02) *)
  field_roles : field_role_decl list;
      (** the roles of entity fields, in order (FIND-07); [money] and the bounds are also among
          [rules], as the invariants they mean *)
  event_param_labels : (string * (string * string list) list) list;
      (** information-flow labels on event parameters, keyed by event name (TYPE-02) *)
  external_commands : (string * string list) list;
      (** commands marked [external] and the labels they declare [allows] (TYPE-02) *)
  predicates : predicate list;
      (** in definition order, after those linked from the definitions files it imports (named
          [alias::name]) *)
  fns : fn_decl list;  (** the pure functions the host implements, in declaration order *)
  rules : rule list;
}

(* A parsed source file: a spec, or a definitions file *)
type source = Spec of spec | Definitions of definitions

let find_record name (spec : spec) = List.find_opt (fun r -> r.record_name = name) spec.records
let find_const name (spec : spec) = List.find_opt (fun c -> c.const_name = name) spec.consts
let find_config name (spec : spec) = List.find_opt (fun c -> c.config_name = name) spec.configs

(* The one place that knows which expressions an expression is made of:
   every structural walk goes through it *)
let children = function
  | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ -> []
  | Quant (_, _, _, body) -> [ body ]
  | Not a | FieldAccess (a, _) -> [ a ]
  | BinOp (_, l, r) | In (l, r) | Index (l, r) -> [ l; r ]
  | Call (_, args) -> args

let rec fold_expr f acc e = List.fold_left (fold_expr f) (f acc e) (children e)
let rec exists_expr p e = p e || List.exists (exists_expr p) (children e)

(* One constructor at a time, so that a walk over [fold_expr] or
   [exists_expr] names what it looks for without a wildcard *)
let var_name = function
  | Var v -> Some v
  | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _ | BinOp _
  | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
      None

let int_literal = function
  | IntLit n -> Some n
  | Var _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _ | BinOp _
  | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
      None

let call_of = function
  | Call (fn, args) -> Some (fn, args)
  | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
  | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ ->
      None

let binop_of = function
  | BinOp (op, _, _) -> Some op
  | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
  | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
      None

let is_config (spec : spec) name = Option.is_some (find_config name spec)
let has_configs (spec : spec) = spec.configs <> []
let find_fn name (spec : spec) = List.find_opt (fun f -> f.fn_name = name) spec.fns
let is_fn (spec : spec) name = Option.is_some (find_fn name spec)
let has_fns (spec : spec) = spec.fns <> []

(* The calls of pure functions in an expression, innermost (the ones its
   arguments make) first, each once, in first-occurrence order after [acc] *)
let rec fn_calls_in ~is_fn acc e =
  let acc = List.fold_left (fn_calls_in ~is_fn) acc (children e) in
  match call_of e with
  | Some (fn, _) when is_fn fn && not (List.mem e acc) -> acc @ [ e ]
  | Some _ | None -> acc

let fn_calls (spec : spec) e = fn_calls_in ~is_fn:(is_fn spec) [] e

(* The names of the pure functions an expression calls, each once *)
let fns_called (spec : spec) es =
  List.fold_left
    (fun acc e ->
      List.fold_left
        (fun acc call ->
          match call with
          | Call (fn, _) when not (List.mem fn acc) -> acc @ [ fn ]
          | Call _ | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _
          | EnumLit _ | Quant _ | BinOp _ | Not _ | In _ | Index _ | FieldAccess _ ->
              acc)
        acc (fn_calls spec e))
    [] es
