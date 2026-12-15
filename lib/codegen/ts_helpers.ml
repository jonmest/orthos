module L = Layout

(* In emission order *)
let sources ~(mode : Ts_syntax.mode) =
  let by_int ~number ~bigint = match mode.numbers with Number -> number | Bigint -> bigint in
  [
    ("unwrapChecked", Runtime.ts_unwrap_checked);
    ("hasKey", Runtime.ts_has_key);
    ("intDiv", by_int ~number:Runtime.ts_int_div_number ~bigint:Runtime.ts_int_div_bigint);
    (* Euclidean, as the proofs assume *)
    ("intMod", by_int ~number:Runtime.ts_int_mod_number ~bigint:Runtime.ts_int_mod_bigint);
    ("deepEqual", Runtime.ts_deep_equal);
  ]

let called_by ~mode code =
  let read = Ts_identifiers.read_by code in
  let definition (name, source) =
    L.when_ (Ts_identifiers.mem read name) (fun () -> L.concat [ L.text source; L.blank ])
  in
  L.concat (List.map definition (sources ~mode))
