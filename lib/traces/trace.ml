(* Facade: the implementation lives in the [Trace_*] modules. *)
include Trace_types
include Trace_itf
include Trace_eval
include Trace_verify
include Trace_step

let rec value_of_finding = function
  | Ears.Finding.Int n -> VInt n
  | Ears.Finding.Bool b -> VBool b
  | Ears.Finding.String s -> VString s
  | Ears.Finding.State s | Ears.Finding.Opaque s -> VState s
  | Ears.Finding.Enum (_, v) -> VEnum v
  | Ears.Finding.Set xs -> VSet (List.map value_of_finding xs)
  | Ears.Finding.Map kvs ->
      VMap (List.map (fun (k, v) -> (value_of_finding k, value_of_finding v)) kvs)
