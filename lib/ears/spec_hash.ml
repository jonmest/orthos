(* The normalized syntax tree of a spec as an s-expression, and its
   SHA-256 *)

open Ast

(* --- SHA-256 (FIPS 180-4), over native ints masked to 32 bits --- *)

let k =
  [|
    0x428a2f98;
    0x71374491;
    0xb5c0fbcf;
    0xe9b5dba5;
    0x3956c25b;
    0x59f111f1;
    0x923f82a4;
    0xab1c5ed5;
    0xd807aa98;
    0x12835b01;
    0x243185be;
    0x550c7dc3;
    0x72be5d74;
    0x80deb1fe;
    0x9bdc06a7;
    0xc19bf174;
    0xe49b69c1;
    0xefbe4786;
    0x0fc19dc6;
    0x240ca1cc;
    0x2de92c6f;
    0x4a7484aa;
    0x5cb0a9dc;
    0x76f988da;
    0x983e5152;
    0xa831c66d;
    0xb00327c8;
    0xbf597fc7;
    0xc6e00bf3;
    0xd5a79147;
    0x06ca6351;
    0x14292967;
    0x27b70a85;
    0x2e1b2138;
    0x4d2c6dfc;
    0x53380d13;
    0x650a7354;
    0x766a0abb;
    0x81c2c92e;
    0x92722c85;
    0xa2bfe8a1;
    0xa81a664b;
    0xc24b8b70;
    0xc76c51a3;
    0xd192e819;
    0xd6990624;
    0xf40e3585;
    0x106aa070;
    0x19a4c116;
    0x1e376c08;
    0x2748774c;
    0x34b0bcb5;
    0x391c0cb3;
    0x4ed8aa4a;
    0x5b9cca4f;
    0x682e6ff3;
    0x748f82ee;
    0x78a5636f;
    0x84c87814;
    0x8cc70208;
    0x90befffa;
    0xa4506ceb;
    0xbef9a3f7;
    0xc67178f2;
  |]

let mask = 0xFFFFFFFF
let rotr x n = (x lsr n) lor (x lsl (32 - n)) land mask

let sha256_hex s =
  let h =
    [|
      0x6a09e667; 0xbb67ae85; 0x3c6ef372; 0xa54ff53a; 0x510e527f; 0x9b05688c; 0x1f83d9ab; 0x5be0cd19;
    |]
  in
  let len = String.length s in
  (* the message, a 1 bit, zeros, and its length in bits as 64 bits *)
  let padded = (len + 9 + 63) / 64 * 64 in
  let msg = Bytes.make padded '\000' in
  Bytes.blit_string s 0 msg 0 len;
  Bytes.set msg len '\x80';
  for i = 0 to 7 do
    Bytes.set msg (padded - 1 - i) (Char.chr (((len * 8) lsr (8 * i)) land 0xff))
  done;
  let w = Array.make 64 0 in
  for chunk = 0 to (padded / 64) - 1 do
    for t = 0 to 15 do
      let byte i = Char.code (Bytes.get msg ((chunk * 64) + (t * 4) + i)) in
      w.(t) <- (byte 0 lsl 24) lor (byte 1 lsl 16) lor (byte 2 lsl 8) lor byte 3
    done;
    for t = 16 to 63 do
      let s0 = rotr w.(t - 15) 7 lxor rotr w.(t - 15) 18 lxor (w.(t - 15) lsr 3) in
      let s1 = rotr w.(t - 2) 17 lxor rotr w.(t - 2) 19 lxor (w.(t - 2) lsr 10) in
      w.(t) <- (w.(t - 16) + s0 + w.(t - 7) + s1) land mask
    done;
    let v = Array.copy h in
    for t = 0 to 63 do
      let a = v.(0) and e = v.(4) in
      let s1 = rotr e 6 lxor rotr e 11 lxor rotr e 25 in
      let ch = e land v.(5) lxor (lnot e land mask land v.(6)) in
      let t1 = (v.(7) + s1 + ch + k.(t) + w.(t)) land mask in
      let s0 = rotr a 2 lxor rotr a 13 lxor rotr a 22 in
      let maj = a land v.(1) lxor (a land v.(2)) lxor (v.(1) land v.(2)) in
      let t2 = (s0 + maj) land mask in
      v.(7) <- v.(6);
      v.(6) <- v.(5);
      v.(5) <- v.(4);
      v.(4) <- (v.(3) + t1) land mask;
      v.(3) <- v.(2);
      v.(2) <- v.(1);
      v.(1) <- v.(0);
      v.(0) <- (t1 + t2) land mask
    done;
    Array.iteri (fun i x -> h.(i) <- (h.(i) + x) land mask) v
  done;
  String.concat "" (Array.to_list (Array.map (Printf.sprintf "%08x") h))

(* --- The canonical form --- *)

type sexp = Atom of string | List of sexp list

let rec to_buffer buf = function
  | Atom a ->
      (* quoted, so that no atom reads as structure *)
      Buffer.add_char buf '"';
      String.iter
        (function
          | '"' -> Buffer.add_string buf "\\\""
          | '\\' -> Buffer.add_string buf "\\\\"
          | c -> Buffer.add_char buf c)
        a;
      Buffer.add_char buf '"'
  | List items ->
      Buffer.add_char buf '(';
      List.iteri
        (fun i x ->
          if i > 0 then Buffer.add_char buf ' ';
          to_buffer buf x)
        items;
      Buffer.add_char buf ')'

let tagged tag items = List (Atom tag :: items)
let atoms xs = List (List.map (fun x -> Atom x) xs)
let opt f = function None -> List [] | Some x -> List [ f x ]

let rec ty = function
  | TInt -> Atom "Int"
  | TBool -> Atom "Bool"
  | TString -> Atom "String"
  | TState _ -> Atom "State"
  | TRef r -> tagged "ref" [ Atom r ]
  | TEnum e -> tagged "enum" [ Atom e ]
  | TSet t -> tagged "Set" [ ty t ]
  | TMap (k, v) -> tagged "Map" [ ty k; ty v ]
  | TNamed n -> tagged "named" [ Atom n.named_name; ty n.named_base; opt range n.named_range ]

and range { lo; hi } =
  let bound = opt (fun n -> Atom (string_of_int n)) in
  tagged "range" [ bound lo; bound hi ]

let rec expr = function
  | Var v -> tagged "var" [ Atom v ]
  | IntLit n -> tagged "int" [ Atom (string_of_int n) ]
  | BoolLit b -> tagged "bool" [ Atom (string_of_bool b) ]
  | StringLit s -> tagged "string" [ Atom s ]
  | StateLit s -> tagged "state" [ Atom s ]
  | QualState (m, s) -> tagged "qualstate" [ Atom m; Atom s ]
  | EnumLit (e, v) -> tagged "enumlit" [ Atom e; Atom v ]
  | Quant (q, v, e, body) ->
      tagged (match q with All -> "all" | Any -> "any") [ Atom v; Atom e; expr body ]
  | BinOp (op, l, r) -> tagged (string_of_binop op) [ expr l; expr r ]
  | Not e -> tagged "not" [ expr e ]
  | In (a, b) -> tagged "in" [ expr a; expr b ]
  | Index (a, b) -> tagged "index" [ expr a; expr b ]
  | FieldAccess (b, f) -> tagged "field" [ expr b; Atom f ]
  | Call (fn, args) -> tagged "call" (Atom fn :: List.map expr args)

let typed (name, t) = List [ Atom name; ty t ]
let signature s = tagged s.sig_name (List.map typed s.sig_params)
let target = function Goto s -> tagged "goto" [ Atom s ] | Stay -> Atom "stay"

let outcome = function
  | Transition { target = t; updates; commands } ->
      tagged "transition"
        [
          target t;
          List (List.map (fun (f, e) -> List [ Atom f; expr e ]) updates);
          List (List.map (fun c -> tagged c.cmd_name (List.map expr c.cmd_args)) commands);
        ]
  | Reject reason -> tagged "reject" [ Atom reason ]
  | Ignore reason -> tagged "ignore" [ Atom reason ]

let rule_kind = function
  | Ubiquitous { entity; predicate } -> tagged "every" [ Atom entity; expr predicate ]
  | StateDriven { state; entity; predicate } ->
      tagged "while" [ Atom state; Atom entity; expr predicate ]
  | StateForbidEmit { state; entity; commands } ->
      tagged "forbid" [ Atom state; Atom entity; atoms commands ]
  | Temporal pattern -> (
      let occurrences os =
        List
          (List.map
             (function
               | Enters s -> tagged "enters" [ Atom s ]
               | Accepts e -> tagged "accepts" [ Atom e ]
               | Emits c -> tagged "emits" [ Atom c ])
             os)
      in
      match pattern with
      | Absence { after; never; until } ->
          tagged "absence" [ occurrences after; occurrences never; occurrences until ]
      | Precedence { occurs; only_after } ->
          tagged "precedence" [ occurrences occurs; occurrences only_after ])
  | EventDriven { event; params; guard; otherwise; outcome = o } ->
      tagged "when"
        ([
           Atom event;
           List (List.map (fun (p, t) -> List [ Atom p; opt ty t ]) params);
           opt expr guard;
           outcome o;
         ]
        @ if otherwise then [ Atom "otherwise" ] else [])

let imports_entry imported_states spec =
  tagged "imports"
    (List.map
       (fun i ->
         tagged i.import_alias
           (match List.assoc_opt i.import_alias imported_states with
           | Some states -> [ atoms states ]
           | None -> []))
       spec.imports)

let header_entries imported_states spec =
  [
    imports_entry imported_states spec;
    tagged "domain" [ Atom spec.domain ];
    tagged "enums" (List.map (fun e -> tagged e.enum_name [ atoms e.enum_values ]) spec.enums);
    tagged "entity" (Atom spec.entity_name :: List.map typed spec.fields);
    tagged "states" [ atoms spec.states ];
  ]

(* Each of these entries is present only when the spec has the construct, so
   that the hash of a spec without it is what it was before the construct
   existed. Constants linked from a definitions file are here under their
   qualified names, so a change to the file changes the hash of every spec
   that imports it. *)
let optional_declaration_entries spec =
  let when_present present entry = if present then [ entry () ] else [] in
  when_present (spec.types <> []) (fun () ->
      tagged "types" (List.map (fun d -> ty (TNamed d.type_named)) spec.types))
  @ when_present (spec.records <> []) (fun () ->
      tagged "records"
        (List.map (fun r -> tagged r.record_name (List.map typed r.record_fields)) spec.records))
  @ when_present (spec.consts <> []) (fun () ->
      tagged "consts"
        (List.map (fun c -> tagged c.const_name [ ty c.const_ty; expr c.const_value ]) spec.consts))
  @ when_present (spec.configs <> []) (fun () ->
      tagged "configs"
        (List.map
           (fun c -> tagged c.config_name [ ty c.config_ty; opt expr c.config_where ])
           spec.configs))
  @ when_present (has_payloads spec) (fun () ->
      tagged "payloads" (List.map (fun (s, fs) -> tagged s (List.map typed fs)) spec.payloads))

(* Only a correlated command has the correlation entry, so that the hash of a
   spec without correlation is what it was before *)
let reply_entry r =
  tagged r.request
    (atoms r.reply_events
    :: (match r.correlation with Some k -> [ tagged "correlated" [ Atom k ] ] | None -> []))

let effect_entry = function
  | Acquire r -> tagged "acquires" [ Atom r ]
  | Release r -> tagged "releases" [ Atom r ]
  | Release_all r -> tagged "releases-all" [ Atom r ]

let role_name = function Persists -> "persists" | Irreversible -> "irreversible"

let behaviour_entries spec =
  [
    tagged "initial" [ Atom spec.initial.init_state; opt expr spec.initial.init_where ];
    tagged "terminal" [ atoms (terminal_states spec) ];
    tagged "events" (List.map signature spec.events);
    tagged "commands" (List.map signature spec.commands);
    tagged "replies" (List.map reply_entry spec.replies);
    tagged "obligations"
      (List.map
         (fun o -> tagged o.effect_command (List.map effect_entry o.effects))
         spec.obligations);
    tagged "roles" (List.map (fun (c, role) -> tagged c [ Atom (role_name role) ]) spec.roles);
    tagged "at-least-once" [ atoms spec.at_least_once ];
    tagged "predicates"
      (List.map
         (fun p -> tagged p.pred_name [ List (List.map typed p.pred_params); expr p.pred_body ])
         spec.predicates);
  ]

let fn_entry f =
  tagged f.fn_name
    [
      List (List.map typed f.fn_params);
      ty f.fn_result;
      tagged "requires" (List.map expr f.fn_requires);
      tagged "ensures" (List.map expr f.fn_ensures);
    ]

(* Only a spec with pure functions has the entry, so that the hash of a spec
   without them is what it was before they existed *)
let fns_entries spec = if has_fns spec then [ tagged "fns" (List.map fn_entry spec.fns) ] else []

(* Only a spec with a [counter] has the entry, so that the hash of a spec
   without one is what it was before roles existed; the other roles are
   rules, and hashed as such *)
let counters_entries spec =
  match
    List.filter_map
      (fun d ->
        match d.role with Counter -> Some d.role_field | Money | At_most _ | At_least _ -> None)
      spec.field_roles
  with
  | [] -> []
  | fields -> [ tagged "counters" [ atoms fields ] ]

let canonical ?(imported_states = []) (spec : spec) =
  let sexp =
    tagged "spec"
      (header_entries imported_states spec
      @ optional_declaration_entries spec @ behaviour_entries spec @ fns_entries spec
      @ counters_entries spec
      @ [
          tagged "rules" (List.map (fun (r : rule) -> tagged r.id [ rule_kind r.kind ]) spec.rules);
        ])
  in
  let buf = Buffer.create 4096 in
  to_buffer buf sexp;
  Buffer.contents buf

let hash ?imported_states spec = "sha256:" ^ sha256_hex (canonical ?imported_states spec)
