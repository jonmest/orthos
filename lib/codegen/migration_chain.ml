open Model.Ir

type hop = { old_model : model; new_model : model; plan : Ears.Migration_plan.t }

let old_version h = h.old_model.identity.version
let old_hash h = h.old_model.identity.hash
let new_version h = h.new_model.identity.version
let new_hash h = h.new_model.identity.hash

type host_method = {
  method_name : string;
  field : string;
  field_ty : Ears.Ast.ty;
  hop_old_version : int;
}

let validate ~(current : model) (hops : hop list) : (hop list, string) result =
  let cur_id = current.identity in
  match hops with
  | [] -> Ok []
  | _ :: _ -> (
      let sorted = List.sort (fun a b -> Int.compare (old_version a) (old_version b)) hops in
      let rec check_domain = function
        | [] -> Ok ()
        | h :: rest ->
            if h.old_model.domain <> current.domain || h.new_model.domain <> current.domain then
              Error
                (Printf.sprintf "migration for %s does not match target domain %s" h.plan.name
                   current.domain)
            else if Model.Ir.has_configs h.old_model then
              (* A generated hop reads the old version's fields only;
                     the configuration is the current version's *)
              Error
                (Printf.sprintf
                   "migration %s starts from version %d, which has configuration values: generated \
                    cores migrate only from versions without them"
                   h.plan.name (old_version h))
            else check_domain rest
      in
      let rec check_links = function
        | [] -> Ok ()
        | [ last ] ->
            if new_version last <> cur_id.version then
              Error
                (Printf.sprintf "migration chain ends at version %d, but %s is version %d"
                   (new_version last) current.domain cur_id.version)
            else if new_hash last <> cur_id.hash then
              Error
                (Printf.sprintf "migration chain's target spec hash (%s) does not match %s (%s)"
                   (new_hash last) current.domain cur_id.hash)
            else Ok ()
        | a :: (b :: _ as rest) ->
            if old_version a = old_version b then
              Error (Printf.sprintf "duplicate migration from version %d" (old_version a))
            else if new_version a <> old_version b then
              Error
                (Printf.sprintf "gap in migration chain: v%d -> v%d is followed by v%d -> v%d"
                   (old_version a) (new_version a) (old_version b) (new_version b))
            else if new_hash a <> old_hash b then
              Error
                (Printf.sprintf "hash mismatch at version %d between consecutive migrations"
                   (new_version a))
            else check_links rest
      in
      match check_domain sorted with
      | Error _ as e -> e
      | Ok () -> ( match check_links sorted with Error _ as e -> e | Ok () -> Ok sorted))

let hop_host_fields (h : hop) : (string * Ears.Ast.ty) list =
  let used =
    List.concat_map
      (fun (c : Ears.Migration_plan.clause) ->
        List.filter_map
          (fun (f, src) ->
            match src with
            | Ears.Migration_plan.Host _ -> Some f
            | Carried | Computed _ | Empty | Unset -> None)
          c.fields)
      h.plan.clauses
  in
  List.filter (fun (f, _) -> f <> h.new_model.state_field && List.mem f used) h.new_model.fields

let host_methods (hops : hop list) : host_method list =
  let raw =
    List.concat_map
      (fun h ->
        let v = old_version h in
        List.map (fun (field, field_ty) -> (v, field, field_ty)) (hop_host_fields h))
      hops
  in
  let count_field name =
    List.fold_left (fun acc (_, f, _) -> if f = name then acc + 1 else acc) 0 raw
  in
  List.map
    (fun (hop_old_version, field, field_ty) ->
      let method_name =
        if count_field field > 1 then Printf.sprintf "v%d_%s" hop_old_version field else field
      in
      { method_name; field; field_ty; hop_old_version })
    raw

let method_for methods ~old_version ~field =
  match List.find_opt (fun m -> m.hop_old_version = old_version && m.field = field) methods with
  | Some m -> m.method_name
  | None ->
      invalid_arg
        (Printf.sprintf "Migration_chain.method_for: missing host method for v%d.%s" old_version
           field)

let frozen hops =
  let last = List.length hops - 1 in
  List.mapi
    (fun i h ->
      {
        h with
        old_model = Named.erase_model h.old_model;
        new_model = (if i = last then h.new_model else Named.erase_model h.new_model);
      })
    hops
