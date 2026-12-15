open Ears.Ast
open Model.Ir
open Ts_names
module L = Layout

(* The standalone contract test of the shell's pure functions *)

let random_fn_int ~(mode : Ts_syntax.mode) =
  match mode.numbers with
  | Number -> Runtime.ts_random_fn_int_number
  | Bigint -> Runtime.ts_random_fn_int_bigint

let random_arg ~mode ~model (pname, pty) =
  let gen =
    match erase pty with
    | TInt -> "randomFnInt(rng)"
    | TBool -> "rng() < 0.5"
    | TEnum e | TRef e -> Ts_random.random_enum ~model ~rng:"rng" e
    | TString | TState _ | TSet _ | TMap _ | TNamed _ -> {|""|}
  in
  Printf.sprintf "%s: %s" (Ts_syntax.ts_field ~mode pname) gen

let check_fn ~mode ~model (f : fn_decl) =
  let args_ty = args_type f and violation = violation_name f and check = check_name f in
  let field_inits = String.concat ", " (List.map (random_arg ~mode ~model) f.fn_params) in
  L.text
    (Printf.sprintf
       {|{
  const boundary = %s.filter((a) => %s(a) === undefined).length;
  const sampleViolations = %s(fns.%s, %s);
  if (sampleViolations.length > 0) {
    throw new Error(`%s breaks its contract on boundary samples: ${stringify(sampleViolations)}`);
  }
  const fuzzSamples: %s[] = [];
  let skipped = 0;
  for (let seed = 1; seed <= seeds; seed++) {
    const rng = mulberry32(seed);
    for (let i = 0; i < samplesPerSeed; i++) {
      const args: %s = { %s };
      if (%s(args) !== undefined) {
        skipped++;
        continue;
      }
      fuzzSamples.push(args);
    }
  }
  const fuzzViolations = %s(fns.%s, fuzzSamples);
  if (fuzzViolations.length > 0) {
    throw new Error(`%s breaks its contract on fuzzed inputs: ${stringify(fuzzViolations)}`);
  }
  const fuzzed = fuzzSamples.length;
  if (boundary + fuzzed === 0) {
    throw new Error(`No sample satisfied requires of %s: contract was not exercised`);
  }
  totalChecked += boundary + fuzzed;
  perFunction.%s = { boundary, fuzzed, skipped };
}|}
       (samples_name f) violation check f.fn_name (samples_name f) f.fn_name args_ty args_ty
       field_inits violation check f.fn_name f.fn_name f.fn_name f.fn_name)

let verify_functions ~mode ~(model : model) =
  L.concat
    [
      L.text
        (Printf.sprintf
           {|/**
 * Standalone contract test suite for the shell's pure functions.
 * Checks every Z3-synthesized boundary vector and sample in `<fn>Samples`,
 * plus seeded random inputs that satisfy `requires`, asserting `ensures`
 * and determinism on every tested call.
 */
export function verifyFunctions(
  fns: %s,
  options: FunctionTestOptions = {}
): {
  readonly totalChecked: number;
  readonly perFunction: Readonly<Record<keyof %s, FunctionTestSummary>>;
} {
  const seeds = options.seeds ?? 10;
  const samplesPerSeed = options.samplesPerSeed ?? 50;
  let totalChecked = 0;
  const perFunction = {} as Record<keyof %s, FunctionTestSummary>;|}
           (functions_type model) (functions_type model) (functions_type model));
      L.indent ~by:2
        (L.concat
           (List.map (check_fn ~mode ~model) model.fns
           @ [ L.line "return { totalChecked, perFunction };" ]));
      L.line "}";
      L.blank;
    ]

let section ~mode ~(model : model) =
  L.when_ (has_fns model) (fun () ->
      let verify = verify_functions ~mode ~model in
      L.concat
        [
          L.text Runtime.ts_function_tests;
          L.blank;
          L.when_
            Ts_identifiers.(mem (read_by verify) "randomFnInt")
            (fun () -> L.concat [ L.text (random_fn_int ~mode); L.blank ]);
          verify;
        ])
