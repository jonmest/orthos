open Ears.Ast
open Model.Ir

let rec ty_of ~(model : model) ~param_tys = function
  | Var v -> (
      match List.assoc_opt v param_tys with
      | Some t -> Some t
      | None -> (
          match List.assoc_opt v model.fields with
          | Some t -> Some t
          | None ->
              List.find_map
                (fun c -> if c.config_name = v then Some c.config_ty else None)
                model.configs))
  | Index (m, _) -> (
      match ty_of ~model ~param_tys m with
      | Some (TMap (_, vt)) -> Some vt
      | Some (TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _) | None ->
          None)
  | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _ | BinOp _
  | Not _ | In _ | FieldAccess _ | Call _ ->
      None

let of_expr ~model ~param_tys e =
  match ty_of ~model ~param_tys e with
  | Some (TNamed n) -> Some n
  | Some (TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TSet _ | TMap _) | None -> None

let needs_wrap ~model ~param_tys ty e =
  match ty with
  | TNamed n -> if of_expr ~model ~param_tys e = Some n then None else Some n
  | TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TSet _ | TMap _ -> None

let element_ty ~model ~param_tys coll =
  match ty_of ~model ~param_tys coll with
  | Some (TSet t) -> Some t
  | Some (TMap (k, _)) -> Some k
  | Some (TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _) | None -> None

let value_ty ~model ~param_tys coll =
  match ty_of ~model ~param_tys coll with
  | Some (TMap (_, v)) -> Some v
  | Some (TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _) | None -> None

let erase_model (model : model) =
  let fields = List.map (fun (f, t) -> (f, erase t)) in
  {
    model with
    types = [];
    fields = fields model.fields;
    payloads = List.map (fun (s, fs) -> (s, fields fs)) model.payloads;
    configs = List.map (fun c -> { c with config_ty = erase c.config_ty }) model.configs;
    commands =
      List.map
        (fun (c : command_spec) -> { c with cmd_spec_fields = fields c.cmd_spec_fields })
        model.commands;
    event_rules =
      List.map (fun (r : event_rule) -> { r with params = fields r.params }) model.event_rules;
  }

let in_range ~lo_le ~le_hi n =
  match n.named_range with
  | None -> None
  | Some { lo; hi } ->
      Some
        (String.concat " && "
           (Option.to_list (Option.map lo_le lo) @ Option.to_list (Option.map le_hi hi)))
