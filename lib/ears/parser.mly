%{
  open Ast

  let fail pos message = raise (Grammar_error.Error { pos; message })

  (* A word that is a keyword only where a temporal rule expects it
     ([never], [until], [only], [after], [is], [emitted]), so that specs
     may still use it as a name *)
  let expect pos ~expected word =
    if word <> expected then
      fail pos (Printf.sprintf "syntax error at %S: expected %s" word expected)

  (* The invariants the entity's field roles mean, as rules named after
     the field and the role *)
  let role_rules ~entity decls =
    List.filter_map
      (fun d ->
        Option.map
          (fun predicate ->
            { id = field_role_id d; kind = Ubiquitous { entity; predicate };
              line = d.role_line; critical = false })
          (field_role_predicate d))
      decls

  (* Reject and ignore rules leave the state as it is *)
  let no_effects ~what pos = function
    | [], [] -> ()
    | _ ->
        fail pos
          (Printf.sprintf
             "%s rule cannot set fields or emit commands; it leaves the \
              state unchanged"
             what)
%}

%token IMPORT AS DOMAIN STATES INITIAL WHERE TERMINAL WAITS INDEFINITELY ENTITY EVENTS COMMANDS REPLIES PERSISTS IRREVERSIBLE ACQUIRES RELEASES AT_LEAST_ONCE TIMEOUT DEFINE ENUM RECORD TYPE CONST CONFIG PURE REQUIRES ENSURES DEFINITIONS ALL ANY EVERY WHILE WHEN AFTER OCCURS IF OTHERWISE THE SYSTEM TRANSITION STAY REJECT WITH IGNORE BECAUSE SET TO EMIT ENTER ACCEPT IN SHALL HAVE AND OR IMPLIES NOT
(* Keywords of migration files only; see [Lexer.migration_token] *)
%token MIGRATION FROM DROP FIELD HOST
(* Keywords of equivalence map files only; see [Lexer.equivalence_token] *)
%token EQUIVALENCE REVERSE
(* Keywords of system files only, and [.f] right after an expression (a
   component's field); see [Lexer.system_token] *)
%token ONE MANY BY ON VIA PER CREATE STEP IT COUNT SUM
%token <string> MEMBER
%token TINT TBOOL TSTRING TSTATE TSET TMAP
%token EQ NEQ LT LTE GT GTE PLUS MINUS STAR SLASH PERCENT ASSIGN ARROW DCOLON PIPE DOTDOT
%token LBRACE RBRACE LPAREN RPAREN LBRACKET RBRACKET COLON COMMA DOT AT EOF
%token <string> IDENT RULE_ID STRING
%token <int> INT
%token <bool> BOOL

(* In a migration clause [S where m[k] -> T], [m[k] ->] reads as a
   sub-machine's field access: a guard ending in an index needs
   parentheses *)
%nonassoc below_ARROW
%nonassoc ARROW

%right IMPLIES
%left OR
%left AND
%nonassoc NOT
%nonassoc EQ NEQ LT LTE GT GTE
%left PLUS MINUS
%left STAR SLASH PERCENT

%start <Ast.source> source
%start <Migration_ast.t> migration
%start <Equiv_ast.t> equivalence
%start <System_ast.t> system_file
%%

import_decl:
  | IMPORT path=STRING AS alias=IDENT
    { { import_path = path; import_alias = alias } }

(* A spec, or a definitions file *)
source:
  | s=spec { Spec s }
  | imports=list(import_decl) DEFINITIONS LBRACE items=list(definition_item) RBRACE EOF
    { if imports <> [] then
        fail $startpos(imports)
          "a definitions file imports nothing: the specs that use it import it";
      Definitions
        { def_consts = List.filter_map (function `Const c -> Some c | `Define _ -> None) items;
          def_predicates =
            List.filter_map (function `Define p -> Some p | `Const _ -> None) items } }

definition_item:
  | c=const_decl { `Const c }
  | p=predicate { `Define p }

(* What the domain block declares before the entity: enums, named types,
   constants and configuration values, in any order *)
top_decl:
  | e=enum_decl { `Enum e }
  | r=record_decl { `Record r }
  | t=type_decl { `Type t }
  | c=const_decl { `Const c }
  | c=config_decl { `Config c }

record_decl:
  | RECORD name=IDENT LBRACE fields=separated_nonempty_list(COMMA, field) RBRACE
    { { record_name = name; record_fields = fields; record_line = $startpos.Lexing.pos_lnum } }

(* [type Percent = Int in 0..100], [type OrderId = String]. Any base
   parses, so that the type checker can say which ones a type may have. *)
type_decl:
  | TYPE name=IDENT ASSIGN base=ty range=option(preceded(IN, range))
    { { type_named = { named_name = name; named_base = base; named_range = range };
        type_line = $startpos.Lexing.pos_lnum } }

(* [lo..hi], [lo..] or [..hi]: integer literals, both bounds included *)
range:
  | lo=bound DOTDOT hi=option(bound) { { lo = Some lo; hi } }
  | DOTDOT hi=bound { { lo = None; hi = Some hi } }

bound:
  | n=INT { n }
  | MINUS n=INT { - n }

const_decl:
  | CONST name=IDENT COLON t=ty ASSIGN value=expr
    { { const_name = name; const_ty = t; const_value = value;
        const_line = $startpos.Lexing.pos_lnum } }

config_decl:
  | CONFIG name=IDENT COLON t=ty where_=option(preceded(WHERE, expr))
    { { config_name = name; config_ty = t; config_where = where_;
        config_line = $startpos.Lexing.pos_lnum } }

spec:
  | imports=list(import_decl)
    DOMAIN name=IDENT LBRACE
      version=option(version_decl)
      decls=list(top_decl)
      ENTITY ename=IDENT LBRACE efields=separated_list(COMMA, entity_field) RBRACE
      STATES LBRACE states=separated_nonempty_list(COMMA, state_decl) RBRACE
      initial=initial_decl
      terminal=option(terminal_decl)
      waits_indefinitely=option(waits_indefinitely_decl)
      EVENTS LBRACE events=separated_list(COMMA, event_decl) RBRACE
      COMMANDS LBRACE commands=separated_list(COMMA, command_decl) RBRACE
      tail=list(tail_decl)
    RBRACE
    rules=list(any_rule)
    EOF
    { let fields = List.map fst efields in
      let field_roles = List.concat_map snd efields in
      let entity_fields = List.map fst fields in
      let entity_labels =
        List.filter_map (fun ((name, _), ls) -> if ls = [] then None else Some (name, ls)) fields
      in
      let state_payloads =
        List.map (fun (st, lfs) -> (st, List.map fst lfs)) states
      in
      let payload_labels =
        List.concat_map
          (fun (_, lfs) ->
            List.filter_map
              (fun ((name, _), ls) -> if ls = [] then None else Some (name, ls))
              lfs)
          states
      in
      let rules =
        role_rules ~entity:ename field_roles
        @ List.map (fun rule -> rule (List.map fst states)) rules
      in
      resolve_type_names {
        imports;
        uses = [];
        domain = name;
        version = Option.value version ~default:1;
        enums = List.filter_map (function `Enum e -> Some e | `Record _ | `Type _ | `Const _ | `Config _ -> None) decls;
        types = List.filter_map (function `Type t -> Some t | `Enum _ | `Record _ | `Const _ | `Config _ -> None) decls;
        records = List.filter_map (function `Record r -> Some r | `Enum _ | `Type _ | `Const _ | `Config _ -> None) decls;
        consts = List.filter_map (function `Const c -> Some c | `Enum _ | `Record _ | `Type _ | `Config _ -> None) decls;
        configs = List.filter_map (function `Config c -> Some c | `Enum _ | `Record _ | `Type _ | `Const _ -> None) decls;
        entity_name = ename;
        states = List.map fst states;
        payloads = List.filter (fun (_, fs) -> fs <> []) state_payloads;
        initial;
        terminal;
        fields =
          flatten_fields ~entity:entity_fields
            (List.filter (fun (_, fs) -> fs <> []) state_payloads);
        events = List.map (fun (s, _, _, _) -> s) events;
        commands = List.map (fun (s, _, _, _, _) -> s) commands;
        replies = List.filter_map (fun (_, _, _, r, _) -> r) commands;
        obligations = List.filter_map (fun (_, _, _, _, o) -> o) commands;
        roles =
          List.filter_map
            (fun (s, role, _, _, _) -> Option.map (fun r -> (s.sig_name, r)) role)
            commands;
        field_labels = entity_labels @ payload_labels;
        field_roles;
        event_param_labels =
          List.filter_map
            (fun (s, pls, _, _) -> if pls = [] then None else Some (s.sig_name, pls))
            events;
        external_commands =
          List.filter_map
            (fun (s, _, ext, _, _) -> Option.map (fun allowed -> (s.sig_name, allowed)) ext)
            commands;
        at_least_once =
          List.filter_map (fun (s, _, alo, _) -> if alo then Some s.sig_name else None) events;
        timeout_events =
          List.filter_map (fun (s, _, _, to_) -> if to_ then Some s.sig_name else None) events;
        waits_indefinitely = Option.value waits_indefinitely ~default:[];
        predicates = List.filter_map (function `Define p -> Some p | `Fn _ -> None) tail;
        fns = List.filter_map (function `Fn f -> Some f | `Define _ -> None) tail;
        rules;
      } }

(* A state, and the fields that exist only while in it:
   [Authorized { auth_code: String }] *)
state_decl:
  | name=IDENT
    payload=loption(delimited(LBRACE, separated_list(COMMA, labeled_field), RBRACE))
    { (name, payload) }

(* [version N]: not a keyword, so that [version] stays usable as a name *)
version_decl:
  | kw=IDENT n=INT
    { if kw <> "version" then
        fail $startpos(kw)
          (Printf.sprintf "syntax error at %S: expected version, enum or entity" kw);
      if n < 1 then fail $startpos(n) "the version of a spec is at least 1";
      n }

initial_decl:
  | INITIAL state=IDENT where_=option(preceded(WHERE, expr))
    { { init_state = state;
        init_where = where_;
        init_line = $startpos.Lexing.pos_lnum } }
  | (* missing *)
    { fail $endpos
        "missing initial declaration after the states block: \
         initial <State> [where <predicate>]" }

terminal_decl:
  | TERMINAL states=separated_nonempty_list(COMMA, IDENT)
    { { terminal_states = states; terminal_line = $startpos.Lexing.pos_lnum } }

enum_decl:
  | ENUM name=IDENT LBRACE values=separated_nonempty_list(COMMA, IDENT) RBRACE
    { { enum_name = name; enum_values = values;
        enum_line = $startpos.Lexing.pos_lnum } }

(* What the domain block declares after the commands: named predicates
   and pure functions, in any order *)
tail_decl:
  | p=predicate { `Define p }
  | f=pure_fn { `Fn f }

(* [pure fn name(p: T, ...) -> T requires P ensures Q]: [fn] is not a
   keyword, so that it stays usable as a name. Each top-level conjunct of
   a [requires] or [ensures] is a clause of its own. *)
pure_fn:
  | PURE kw=IDENT name=IDENT LPAREN params=separated_list(COMMA, field) RPAREN
    ARROW result=ty clauses=list(contract_clause)
    { expect $startpos(kw) ~expected:"fn" kw;
      { fn_name = name; fn_params = params; fn_result = result;
        fn_requires = List.concat_map (function `Requires es -> es | `Ensures _ -> []) clauses;
        fn_ensures = List.concat_map (function `Ensures es -> es | `Requires _ -> []) clauses;
        fn_line = $startpos.Lexing.pos_lnum } }

contract_clause:
  | REQUIRES e=expr { `Requires (conjuncts e) }
  | ENSURES e=expr { `Ensures (conjuncts e) }

predicate:
  | DEFINE name=IDENT LPAREN params=separated_list(COMMA, field) RPAREN
    ASSIGN body=expr
    { { pred_name = name; pred_params = params; pred_body = body;
        pred_line = $startpos.Lexing.pos_lnum } }

signature:
  | name=IDENT
    params=loption(delimited(LPAREN, separated_list(COMMA, field), RPAREN))
    { { sig_name = name; sig_params = params; sig_line = $startpos.Lexing.pos_lnum } }

label:
  | AT id=IDENT { id }

(* An entity field, with its roles after the type (FIND-07):
   [refunded: Int money at most captured]. The roles are plain words, so
   that [money] and [counter] stay usable as names. *)
entity_field:
  | pre=list(label) name=IDENT COLON t=ty words=list(IDENT) post=list(label)
    { let role_line = $startpos(name).Lexing.pos_lnum in
      let rec roles = function
        | [] -> []
        | "money" :: rest -> Money :: roles rest
        | "counter" :: rest -> Counter :: roles rest
        | "at" :: "most" :: g :: rest -> At_most g :: roles rest
        | "at" :: "least" :: g :: rest -> At_least g :: roles rest
        | w :: _ ->
            fail $startpos(words)
              (Printf.sprintf
                 "syntax error at %S: expected a field role (money, counter, at most F, at least \
                  F), a label or `,`"
                 w)
      in
      ( ((name, t), pre @ post),
        List.map (fun role -> { role_field = name; role; role_line }) (roles words) ) }

labeled_field:
  | pre=list(label) name=IDENT COLON t=ty post=list(label)
    { ((name, t), pre @ post) }

labeled_signature:
  | name=IDENT
    params=loption(delimited(LPAREN, separated_list(COMMA, labeled_field), RPAREN))
    { let sig_params = List.map fst params in
      let labels =
        List.filter_map
          (fun ((pname, _), ls) -> if ls = [] then None else Some (pname, ls))
          params
      in
      ({ sig_name = name; sig_params; sig_line = $startpos.Lexing.pos_lnum }, labels) }

waits_indefinitely_decl:
  | WAITS INDEFINITELY ss=separated_nonempty_list(COMMA, IDENT) { ss }

(* An event, whether it may be delivered more than once, and whether it is
   a timeout event: [E(...) at-least-once timeout] *)
event_decl:
  | sl=labeled_signature at_least_once=boption(AT_LEAST_ONCE) is_timeout=boption(TIMEOUT)
    { let s, labels = sl in
      (s, labels, at_least_once, is_timeout) }

(* A command, its role for crash consistency, its boundary (external/internal),
   the events that answer it and what it does to resources:
   [Cmd(...) irreversible external allows pii replies A | B acquires r releases all q] *)
command_decl:
  | s=signature
    role=option(command_role)
    boundary=option(command_boundary)
    replies=option(preceded(REPLIES, replies_clause))
    effects=list(effect_clause)
    { ( s,
        role,
        Option.join boundary,
        Option.map
          (fun (events, correlation) ->
            { request = s.sig_name; reply_events = events; correlation;
              reply_line = s.sig_line })
          replies,
        match List.concat effects with
        | [] -> None
        | effects ->
            Some { effect_command = s.sig_name; effects; effect_line = s.sig_line } ) }

command_boundary:
  | kw=IDENT allows=option(allows_clause)
    { match kw with
      | "external" -> Some (Option.value allows ~default:[])
      | "internal" ->
          if Option.is_some allows then
            fail $startpos(kw) "internal commands do not take an `allows` clause";
          None
      | _ ->
          fail $startpos(kw)
            (Printf.sprintf
               "syntax error at %S: expected external, internal, persists, \
                irreversible, replies, acquires or releases"
               kw) }

allows_clause:
  | kw=IDENT labels=separated_nonempty_list(PIPE, IDENT)
    { expect $startpos(kw) ~expected:"allows" kw;
      labels }

(* [A | B] and, optionally, [correlated by k]: not keywords, so that
   [correlated] and [by] stay usable as names *)
replies_clause:
  | events=separated_nonempty_list(PIPE, IDENT) correlation=option(correlation)
    { (events, correlation) }

correlation:
  | kw=IDENT by=IDENT key=IDENT
    { if kw <> "correlated" || by <> "by" then
        fail $startpos(kw)
          (Printf.sprintf
             "syntax error at %S: after the replies, expected correlated by <field>" kw);
      key }

command_role:
  | PERSISTS { Persists }
  | IRREVERSIBLE { Irreversible }

effect_clause:
  | ACQUIRES rs=separated_nonempty_list(AND, IDENT) { List.map (fun r -> Acquire r) rs }
  | RELEASES rs=separated_nonempty_list(AND, released) { rs }

released:
  | ALL r=IDENT { Release_all r }
  | r=IDENT { Release r }

field:
  | name=IDENT COLON t=ty { (name, t) }

ty:
  | TINT                           { TInt }
  | TBOOL                          { TBool }
  | TSTRING                        { TString }
  | TSTATE                         { TState "State" }
  | TSET LT t=ty GT                { TSet t }
  | TMAP LT k=ty COMMA v=ty GT     { TMap (k, v) }
  | name=IDENT                     { TRef name }

entity_ref:
  | _art=IDENT e=IDENT { e }
  | e=IDENT { e }

event_param:
  | name=IDENT COLON t=ty { (name, Some t) }
  | name=IDENT { (name, None) }

event_params:
  | LPAREN params=separated_list(COMMA, event_param) RPAREN { params }
  | { [] }

guard_clause:
  | IF e=expr COMMA { e }

event_guard_clause:
  | IF e=expr COMMA { (Some e, false) }
  | IF e=expr COMMA OTHERWISE option(COMMA) { (Some e, true) }
  | OTHERWISE option(COMMA) { (None, true) }
  | OTHERWISE COMMA IF e=expr COMMA { (Some e, true) }
  | { (None, false) }

command_emit:
  | name=IDENT LPAREN args=separated_list(COMMA, expr) RPAREN
    { { cmd_name = name; cmd_args = args } }
  | name=IDENT
    { { cmd_name = name; cmd_args = [] } }

(* An update's RHS accepts any expression (including unparenthesised Bool
   expressions with `and`/`or`/`implies`/`not`), while still letting a
   trailing `and emit ...` close the `set` clause with LR(1) lookahead. *)
cmp_expr:
  | a=arith_expr { a }
  | NOT e=cmp_expr { Not e }
  | l=arith_expr IN r=arith_expr { In (l, r) }
  | l=arith_expr EQ r=arith_expr { BinOp (Eq, l, r) }
  | l=arith_expr NEQ r=arith_expr { BinOp (Neq, l, r) }
  | l=arith_expr LT r=arith_expr { BinOp (Lt, l, r) }
  | l=arith_expr LTE r=arith_expr { BinOp (Lte, l, r) }
  | l=arith_expr GT r=arith_expr { BinOp (Gt, l, r) }
  | l=arith_expr GTE r=arith_expr { BinOp (Gte, l, r) }

pure_and:
  | e=cmp_expr { e }
  | l=pure_and AND r=cmp_expr { BinOp (And, l, r) }

pure_or:
  | e=pure_and { e }
  | l=pure_or OR r=pure_and { BinOp (Or, l, r) }

pure_expr:
  | e=pure_or { e }
  | l=pure_or IMPLIES r=pure_expr { BinOp (Implies, l, r) }

emit_and:
  | l=pure_and AND EMIT cmds=separated_nonempty_list(COMMA, command_emit) { (l, cmds) }

emit_or:
  | p=emit_and { p }
  | l=pure_or OR r=emit_and { let re, cmds = r in (BinOp (Or, l, re), cmds) }

emit_expr:
  | p=emit_or { p }
  | l=pure_or IMPLIES r=emit_expr { let re, cmds = r in (BinOp (Implies, l, re), cmds) }

set_lhs:
  | name=IDENT { name }
  | name=IDENT f=MEMBER { name ^ "." ^ f }

set_tail:
  | lhs=set_lhs ASSIGN e=pure_expr
    { ([ (lhs, e) ], []) }
  | lhs=set_lhs ASSIGN e=pure_expr COMMA rest=set_tail
    { let us, cs = rest in ((lhs, e) :: us, cs) }
  | lhs=set_lhs ASSIGN rhs=emit_expr
    { let e, cs = rhs in ([ (lhs, e) ], cs) }

effect_tail:
  | EMIT cmds=separated_nonempty_list(COMMA, command_emit) { ([], cmds) }
  | SET eff=set_tail { eff }

event_effects:
  | { ([], []) }
  | AND eff=effect_tail { eff }

(* A rule's ID, and whether [@critical] follows it: the rule must be
   proved, not only model-checked. [critical] is not a keyword, so that it
   stays usable as a name. *)
rule_head:
  | id=RULE_ID { (id, false) }
  | id=RULE_ID AT mark=IDENT
    { expect $startpos(mark) ~expected:"critical" mark;
      (id, true) }

rule:
  | head=rule_head EVERY entity=IDENT SHALL HAVE predicate=expr DOT
    { { id = fst head; kind = Ubiquitous { entity; predicate }; line = $startpos.Lexing.pos_lnum; critical = snd head } }
  | head=rule_head WHILE IN state=IDENT COMMA entity=entity_ref SHALL HAVE predicate=expr DOT
    { { id = fst head; kind = StateDriven { state; entity; predicate }; line = $startpos.Lexing.pos_lnum; critical = snd head } }
  | head=rule_head WHILE IN state=IDENT COMMA entity=entity_ref SHALL NOT EMIT commands=separated_nonempty_list(COMMA, IDENT) DOT
    { { id = fst head; kind = StateForbidEmit { state; entity; commands }; line = $startpos.Lexing.pos_lnum; critical = snd head } }
  | head=rule_head WHEN event=IDENT params=event_params OCCURS COMMA
    gc=event_guard_clause
    THE SYSTEM SHALL outcome=outcome DOT
    { let id, critical = head in
      if critical then
        fail $startpos(head)
          (Printf.sprintf
             "%s is an event rule: only a safety rule (an invariant, a \
              forbidden emission or a temporal rule) can be @critical" id);
      let guard, otherwise = gc in
      if otherwise then (
        match outcome with
        | Transition _ ->
            fail $startpos(outcome)
              "otherwise may only be used with reject or ignore rules"
        | Reject _ | Ignore _ -> ());
      {
        id;
        kind = EventDriven { event; params; guard; otherwise; outcome };
        line = $startpos.Lexing.pos_lnum;
        critical = false;
      } }

(* A temporal rule names states and events bare, so it is resolved once
   the states are known *)
any_rule:
  | r=rule { fun _ -> r }
  | r=temporal_rule { r }

temporal_rule:
  | head=rule_head AFTER after=triggers COMMA THE SYSTEM SHALL never=IDENT q=verbs DOT
    { expect $startpos(never) ~expected:"never" never;
      fun states ->
        { id = fst head;
          kind = Temporal (Absence { after = after states; never = snd q; until = [] });
          line = $startpos.Lexing.pos_lnum; critical = snd head } }
  | head=rule_head AFTER after=triggers COMMA THE SYSTEM SHALL NOT q=verbs
    until_=IDENT r=triggers DOT
    { expect $startpos(until_) ~expected:"until" until_;
      fun states ->
        { id = fst head;
          kind = Temporal (Absence { after = after states; never = snd q; until = r states });
          line = $startpos.Lexing.pos_lnum; critical = snd head } }
  | head=rule_head THE SYSTEM SHALL q=verbs only=IDENT after_=IDENT p=triggers DOT
    { expect $startpos(only) ~expected:"only" only;
      expect $startpos(after_) ~expected:"after" after_;
      fun states ->
        { id = fst head;
          kind = Temporal (Precedence { occurs = snd q; only_after = p states });
          line = $startpos.Lexing.pos_lnum; critical = snd head } }

(* What starts or ends a temporal scope: a state or an event, named bare
   (a state when the spec declares one by the name), or [C is emitted] *)
trigger:
  | name=IDENT
    { fun states -> if List.mem name states then Enters name else Accepts name }
  | name=IDENT is=IDENT emitted=IDENT
    { expect $startpos(is) ~expected:"is" is;
      expect $startpos(emitted) ~expected:"emitted" emitted;
      fun _ -> Emits name }

triggers:
  | ts=separated_nonempty_list(OR, trigger)
    { fun states -> List.map (fun t -> t states) ts }

(* What a step does: [enter S], [accept E] or [emit C]; [or] joins them,
   and a verb carries over to the names after it: [enter A or B or emit C] *)
verb:
  | ENTER { fun s -> Enters s }
  | ACCEPT { fun e -> Accepts e }
  | EMIT { fun c -> Emits c }

verbs:
  | v=verb name=IDENT { (v, [ v name ]) }
  | vs=verbs OR name=IDENT { let v, os = vs in (v, os @ [ v name ]) }
  | vs=verbs OR v=verb name=IDENT { let _, os = vs in (v, os @ [ v name ]) }

outcome:
  | TRANSITION TO state=IDENT eff=event_effects
  | STAY IN state=IDENT eff=event_effects
    { let updates, commands = eff in
      Transition { target = Goto state; updates; commands } }
  | STAY eff=event_effects
    { let updates, commands = eff in
      Transition { target = Stay; updates; commands } }
  | REJECT WITH reason=STRING eff=event_effects
    { no_effects ~what:"a reject" $startpos(eff) eff;
      Reject reason }
  | IGNORE BECAUSE reason=STRING eff=event_effects
    { no_effects ~what:"an ignore" $startpos(eff) eff;
      Ignore reason }
  | REJECT
    { fail $endpos "a reject rule needs a reason: shall reject with \"...\"" }
  | IGNORE
    { fail $endpos "an ignore rule needs a reason: shall ignore because \"...\"" }

record_lit_field:
  | f=IDENT COLON e=expr { (f, e) }

atom:
  | LPAREN e=expr RPAREN   { e }
  | i=INT                  { IntLit i }
  | b=BOOL                 { BoolLit b }
  | s=STRING               { StringLit s }
  | name=IDENT LBRACE fields=separated_nonempty_list(COMMA, record_lit_field) RBRACE
    { make_record_lit name fields }
  | name=IDENT LPAREN args=separated_list(COMMA, expr) RPAREN
    { Call (name, args) }
  | base=IDENT LBRACKET key=arith_expr RBRACKET ARROW field=IDENT
    { FieldAccess (Index (Var base, key), field) }
  | base=IDENT LBRACKET key=arith_expr RBRACKET %prec below_ARROW
    { Index (Var base, key) }
  /* Any type parses, so that the type checker can say that only enums
     are quantified over */
  | ALL v=IDENT COLON t=ty LPAREN body=expr RPAREN
    { Quant (All, v, string_of_ty t, body) }
  | ANY v=IDENT COLON t=ty LPAREN body=expr RPAREN
    { Quant (Any, v, string_of_ty t, body) }
  (* A predicate of a definitions file the spec imports *)
  | mod_name=IDENT DCOLON name=IDENT LPAREN args=separated_list(COMMA, expr) RPAREN
    { Call (qualify mod_name name, args) }
  | mod_name=IDENT DCOLON state_name=IDENT
    { QualState (mod_name, state_name) }
  | v=IDENT                { Var v }
  (* In system files only: a component's field [x.f], one of its
     predicates [x.p(...)], and a quantifier over a population *)
  | base=atom f=MEMBER     { FieldAccess (base, f) }
  | base=atom f=MEMBER LPAREN args=separated_list(COMMA, expr) RPAREN
    { Call (System_ast.method_name f, base :: args) }
  | ALL v=IDENT IN p=IDENT LPAREN body=expr RPAREN
    { Quant (All, v, p, body) }
  | ANY v=IDENT IN p=IDENT LPAREN body=expr RPAREN
    { Quant (Any, v, p, body) }
  (* Aggregates, in system invariants only *)
  | COUNT LPAREN v=IDENT IN p=IDENT on=option(preceded(ON, arith_expr)) WHERE body=expr RPAREN
    { System_ast.(aggregate { agg_kind = Count; agg_var = v; agg_pop = p; agg_on = on;
                              agg_body = body }) }
  | SUM LPAREN v=IDENT IN p=IDENT on=option(preceded(ON, arith_expr)) COMMA body=expr RPAREN
    { System_ast.(aggregate { agg_kind = Sum; agg_var = v; agg_pop = p; agg_on = on;
                              agg_body = body }) }

arith_expr:
  | a=atom                         { a }
  | MINUS a=atom
    { match a with
      | IntLit n -> IntLit (-n)
      | Var _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _ | BinOp _
      | Not _ | In _ | Index _ | FieldAccess _ | Call _ -> BinOp (Sub, IntLit 0, a) }
  | l=arith_expr PLUS r=arith_expr  { BinOp (Add, l, r) }
  | l=arith_expr MINUS r=arith_expr { BinOp (Sub, l, r) }
  | l=arith_expr STAR r=arith_expr  { BinOp (Mul, l, r) }
  | l=arith_expr SLASH r=arith_expr { BinOp (Div, l, r) }
  | l=arith_expr PERCENT r=arith_expr { BinOp (Mod, l, r) }

expr:
  | a=arith_expr           { a }
  | NOT e=expr             { Not e }
  | l=arith_expr IN r=arith_expr { In (l, r) }
  | l=expr EQ r=expr       { BinOp (Eq, l, r) }
  | l=expr NEQ r=expr      { BinOp (Neq, l, r) }
  | l=expr LT r=expr       { BinOp (Lt, l, r) }
  | l=expr LTE r=expr      { BinOp (Lte, l, r) }
  | l=expr GT r=expr       { BinOp (Gt, l, r) }
  | l=expr GTE r=expr      { BinOp (Gte, l, r) }
  | l=expr AND r=expr      { BinOp (And, l, r) }
  | l=expr OR r=expr       { BinOp (Or, l, r) }
  | l=expr IMPLIES r=expr  { BinOp (Implies, l, r) }

(* --- Migration files --- *)

migration:
  | MIGRATION name=IDENT FROM from_path=STRING TO to_path=STRING
    items=list(migration_item) EOF
    { { Migration_ast.name; from_path; to_path; items } }

migration_item:
  | id=RULE_ID source=IDENT guard=option(preceded(WHERE, expr)) ARROW target=IDENT
    sets=loption(preceded(AND, preceded(SET, separated_nonempty_list(COMMA, migration_set))))
    DOT
    { { Migration_ast.id;
        kind = Migration_ast.Clause { source; guard; target; sets };
        line = $startpos.Lexing.pos_lnum } }
  | id=RULE_ID SET sets=separated_nonempty_list(COMMA, migration_set) DOT
    { { Migration_ast.id; kind = Migration_ast.Global_set sets;
        line = $startpos.Lexing.pos_lnum } }
  | id=RULE_ID DROP FIELD fields=separated_nonempty_list(COMMA, IDENT) DOT
    { { Migration_ast.id; kind = Migration_ast.Drop fields;
        line = $startpos.Lexing.pos_lnum } }
  | id=RULE_ID CONFIG config=IDENT FROM before=expr TO after=expr DOT
    { { Migration_ast.id; kind = Migration_ast.Config_change { config; before; after };
        line = $startpos.Lexing.pos_lnum } }

(* --- Equivalence map files: migration items, and reverse clauses --- *)

equivalence:
  | EQUIVALENCE name=IDENT items=list(equivalence_item) EOF
    { { Equiv_ast.name; items } }

equivalence_item:
  | i=migration_item
    { { Equiv_ast.id = i.Migration_ast.id; kind = Equiv_ast.Forward i.Migration_ast.kind;
        line = i.Migration_ast.line } }
  | id=RULE_ID REVERSE source=IDENT guard=option(preceded(WHERE, expr)) ARROW target=IDENT
    sets=loption(preceded(AND, preceded(SET, separated_nonempty_list(COMMA, migration_set))))
    DOT
    { { Equiv_ast.id; kind = Equiv_ast.Reverse { source; guard; target; sets };
        line = $startpos.Lexing.pos_lnum } }

migration_set:
  | field=IDENT ASSIGN HOST ENSURES p=expr
    { { Migration_ast.field; value = Migration_ast.Host p } }
  | field=IDENT ASSIGN e=expr
    { { Migration_ast.field; value = Migration_ast.Value e } }

(* --- System files --- *)

system_file:
  | SYSTEM name=IDENT imports=list(import_decl) items=list(system_item) EOF
    { let open System_ast in
      { name;
        imports;
        components =
          List.filter_map
            (function `Component c -> Some c | `Events _ | `Rule _ | `Invariant _ -> None) items;
        events =
          List.concat_map
            (function `Events es -> es | `Component _ | `Rule _ | `Invariant _ -> []) items;
        rules =
          List.filter_map
            (function `Rule r -> Some r | `Component _ | `Events _ | `Invariant _ -> None) items;
        invariants =
          List.filter_map
            (function `Invariant i -> Some i | `Component _ | `Events _ | `Rule _ -> None) items } }

system_item:
  | ONE name=IDENT COLON alias=IDENT
    { `Component { System_ast.name; spec_alias = alias; kind = System_ast.One;
                   comp_line = $startpos.Lexing.pos_lnum } }
  | MANY name=IDENT COLON alias=IDENT BY key=ty parent=option(parent_link)
    { `Component { System_ast.name; spec_alias = alias;
                   kind = System_ast.Many { key; parent };
                   comp_line = $startpos.Lexing.pos_lnum } }
  | EVENTS LBRACE events=separated_list(COMMA, system_event) RBRACE
    { `Events events }
  | id=RULE_ID EVERY var=IDENT other=option(preceded(COMMA, IDENT)) IN pop=IDENT
    SHALL HAVE predicate=expr DOT
    { `Invariant { System_ast.inv_id = id; head = System_ast.Members { var; other; pop };
                   predicate; inv_line = $startpos.Lexing.pos_lnum } }
  | id=RULE_ID THE SYSTEM SHALL HAVE predicate=expr DOT
    { `Invariant { System_ast.inv_id = id; head = System_ast.Whole; predicate;
                   inv_line = $startpos.Lexing.pos_lnum } }
  | id=RULE_ID WHEN event=IDENT
    params=loption(delimited(LPAREN, separated_list(COMMA, IDENT), RPAREN))
    OCCURS COMMA guard=option(guard_clause)
    THE SYSTEM SHALL outcome=system_outcome DOT
    { `Rule { System_ast.id; event; params; guard; outcome;
              line = $startpos.Lexing.pos_lnum } }

parent_link:
  | ON parent_pop=IDENT VIA via=IDENT { { System_ast.parent_pop; via } }

system_event:
  | name=IDENT
    groups=loption(delimited(LPAREN, separated_list(COMMA, system_params), RPAREN))
    { { System_ast.ev_name = name; ev_params = List.concat groups;
        ev_line = $startpos.Lexing.pos_lnum } }

(* [x: T], or [per P (x: T, ...)]: one value per instance of P *)
system_params:
  | f=field
    { [ { System_ast.param_name = fst f; param_ty = snd f; per = None } ] }
  | PER pop=IDENT LPAREN fs=separated_nonempty_list(COMMA, field) RPAREN
    { List.map (fun (n, t) -> { System_ast.param_name = n; param_ty = t; per = Some pop }) fs }

system_outcome:
  | actions=separated_nonempty_list(AND, system_action)
    { (* [and step it with E] belongs to the [create] before it *)
      let rec attach = function
        | `Create (pop, key, on, values) :: `It call :: rest ->
            System_ast.Create { pop; key; on; values; then_step = Some call } :: attach rest
        | `Create (pop, key, on, values) :: rest ->
            System_ast.Create { pop; key; on; values; then_step = None } :: attach rest
        | `It _ :: _ ->
            fail $startpos(actions) "`step it with ...` must follow the `create` it steps"
        | `Action a :: rest -> a :: attach rest
        | [] -> []
      in
      System_ast.Effects (attach actions) }
  | REJECT WITH reason=STRING { System_ast.Reject reason }
  | IGNORE BECAUSE reason=STRING { System_ast.Ignore reason }
  | REJECT
    { fail $endpos "a reject rule needs a reason: shall reject with \"...\"" }
  | IGNORE
    { fail $endpos "an ignore rule needs a reason: shall ignore because \"...\"" }

field_update:
  | name=IDENT ASSIGN e=arith_expr { (name, e) }

system_action:
  | CREATE pop=IDENT LBRACKET key=arith_expr RBRACKET on=option(preceded(ON, arith_expr))
    values=loption(preceded(WITH, separated_nonempty_list(COMMA, field_update)))
    { `Create (pop, key, on, values) }
  | STEP IT WITH call=step_call { `It call }
  | STEP EVERY var=IDENT IN pop=IDENT on=option(preceded(ON, arith_expr)) WITH call=step_call
    { `Action (System_ast.Step_every { var; pop; on; call }) }
  | STEP name=IDENT WITH call=step_call
    { `Action (System_ast.Step { target = System_ast.Singleton name; call }) }
  | STEP pop=IDENT LBRACKET key=arith_expr RBRACKET WITH call=step_call
    { `Action (System_ast.Step { target = System_ast.Instance (pop, key); call }) }

step_call:
  | name=IDENT args=loption(delimited(LPAREN, separated_list(COMMA, arith_expr), RPAREN))
    { { System_ast.call_event = name; args } }
