open Ears.Ast
open Ears.System_ast

(* A member's types as the system sees them: states and enum values travel as strings *)
let rec rust_ty = function
  | TInt -> "i64"
  | TBool -> "bool"
  | TString -> "String"
  | TState _ | TRef _ | TEnum _ -> "String"
  | TNamed n -> rust_ty n.named_base
  | TSet t -> Printf.sprintf "Vec<%s>" (rust_ty t)
  | TMap (_, v) -> Printf.sprintf "BTreeMap<String, %s>" (rust_ty v)

let mod_of_import (imp : import_decl) =
  Names.snake_case (Filename.remove_extension (Filename.basename imp.import_path))

let member_mod ~(sys : Ears.System_ast.t) alias =
  match List.find_opt (fun (i : import_decl) -> i.import_alias = alias) sys.imports with
  | Some imp -> mod_of_import imp
  | None -> Names.snake_case alias

(* The value a member's field takes when a rule creates it without giving one
   ({!Ears.Ast.creation_default}) *)
let default_rust_val ~(mod_name : string) (sp : spec) (fname : string) (ty : ty) : string =
  let wrap_named (n : named) raw =
    match n.named_range with
    | Some _ -> Printf.sprintf "%s::%s::try_from(%s).expect(\"in range\")" mod_name n.named_name raw
    | None -> Printf.sprintf "%s::%s::from(%s)" mod_name n.named_name raw
  in
  let literal = function
    | IntLit n -> string_of_int n
    | BoolLit b -> string_of_bool b
    | StringLit "" -> "String::new()"
    | StringLit s -> Printf.sprintf "String::from(%s)" (Rust_syntax.string_lit s)
    | StateLit s -> Printf.sprintf "%s::Status::%s" mod_name s
    | EnumLit (en, v) -> Printf.sprintf "%s::%s::%s" mod_name en v
    | BinOp _ | Var _ | QualState _ | Quant _ | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
        invalid_arg "System_rust_member.default_rust_val: creation_default returns a literal"
  in
  match (ty, creation_default sp fname ty) with
  | TNamed n, Some v -> wrap_named n (literal v)
  | _, Some v -> literal v
  | TMap (TEnum e, vt), None ->
      Printf.sprintf "%s::%sMap::from_fn(|_| %s)" mod_name e
        (match vt with
        | TInt -> "0"
        | TBool -> "false"
        | TString -> "String::new()"
        | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _ | TMap _ -> "Default::default()")
  | TMap _, None -> "BTreeMap::new()"
  | TSet _, None -> "Vec::new()"
  | (TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _), None ->
      invalid_arg "System_rust_member.default_rust_val: every scalar type has a creation default"

(* A member's field, read through its getter ([status()] for the state field) *)
let read_member_field ~mod_name ~(sp : spec) ~state_expr fname =
  if fname = state_field then Printf.sprintf "%s.status()" state_expr
  else if is_payload_field sp fname then
    let holders = List.filter (fun st -> List.mem_assoc fname (payload_of sp st)) sp.states in
    let ty = Option.value (List.assoc_opt fname sp.fields) ~default:TInt in
    let body = if Rust_expr.is_owned ty then fname ^ ".as_str()" else "*" ^ fname in
    let payload_enum = sp.domain ^ "Payload" in
    let arms =
      String.concat " | "
        (List.map
           (fun st -> Printf.sprintf "%s::%s::%s { %s, .. }" mod_name payload_enum st fname)
           holders)
    in
    let others =
      if List.length holders < List.length sp.states then
        Printf.sprintf ", _ => unreachable!(\"%s is read only in its states\")" fname
      else ""
    in
    Printf.sprintf "match %s.payload() { %s => %s%s }" state_expr arms body others
  else Printf.sprintf "%s.%s()" state_expr fname

(* A value read from the system's own expressions, owned for a member's event or input *)
let owned_arg ~(ty : ty) ~(is_str_ref : bool) expr_rs =
  match ty with
  | TString ->
      if is_str_ref then Printf.sprintf "String::from(%s)" expr_rs else expr_rs ^ ".clone()"
  | TSet _ | TMap _ -> expr_rs ^ ".clone()"
  | TNamed n when Rust_expr.is_owned n.named_base -> expr_rs ^ ".clone()"
  | TInt | TBool | TState _ | TRef _ | TEnum _ | TNamed _ -> expr_rs
