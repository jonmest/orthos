#!/usr/bin/env bash
# Compile and run the code orthos generates for every example spec.
#
#   run.sh ORTHOS EXAMPLES_DIR INITS_DIR CREATE_DIR PATHS_DIR
#
# For each EXAMPLES_DIR/**/*.orthos, generates every target through the orthos
# CLI (so the harness never depends on spec syntax), and TypeScript again in
# its other modes (--ts-number, --ts-camel-case, --out-dir), then:
#   - type-checks all TypeScript (cores, property tests, simulators, drivers)
#     with tsc --strict, unused declarations refused, as a project's linter
#     would;
#   - compiles each Rust core with rustc, warnings denied;
#   - compiles each OCaml core with ocamlopt, strict warnings as errors;
#   - runs the generated TS property tests from the spec's initial state and
#     checks a simulated trace with `orthos verify`, with Int as bigint and
#     as number;
#   - runs the create and restore checks: programs in CREATE_DIR that call
#     the generated `create` of each target with valid and invalid field
#     values, and its `encode` and `restore` with valid and invalid records;
#   - replays every counterexample path `orthos lint` reports, for the
#     examples and for the specs in PATHS_DIR (written to have paths),
#     through the generated TS step function (replay_paths.mts). PATHS_DIR's
#     specs also get Rust and OCaml cores and create and restore checks (CREATE_DIR/paths).
#
# The spec defines which initial states are valid; the harness only picks
# field values. examples/a/b.orthos takes them from INITS_DIR/a/b.init.ts,
# which exports `init` for the generated `create`; tsc checks it against the
# generated <Domain>Init type, and the driver fails if `create` rejects it.
# For a spec with pure functions it also exports `fns`, the shell's
# implementation, which the driver passes to the core, the property tests and
# the simulator.
# A check CREATE_DIR/a/b_create.{ts,rs,ml} or CREATE_DIR/a/b_restore.{ts,rs,ml}
# is placed next to the generated code for examples/a/b.orthos and run.
#
# A missing toolchain skips its checks with a message; any failure exits 1.

set -uo pipefail

if [ $# -ne 5 ]; then
  echo "usage: $0 ORTHOS EXAMPLES_DIR INITS_DIR CREATE_DIR PATHS_DIR" >&2
  exit 2
fi
orthos=$(realpath "$1")
examples=$(realpath "$2")
inits=$(realpath "$3")
create_checks=$(realpath "$4")
path_specs=$(realpath "$5")
replay_paths=$(realpath "$(dirname "$0")/replay_paths.mts")

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

failures=()
fail() {
  failures+=("$1")
  echo "FAIL: $1" >&2
}
skips=0
skip() {
  skips=$((skips + 1))
  echo "SKIP: $1" >&2
}
have() { command -v "$1" >/dev/null 2>&1; }

# The .orthos files under a directory that are specs: a definitions file
# (F-19) has no code of its own, its definitions are inlined into the specs
# that import it
spec_files() {
  (cd "$1" && find . -name '*.orthos' | sed 's|^\./||' | sort) |
    while read -r f; do
      grep -qE '^definitions[[:space:]]*\{' "$1/$f" || echo "$f"
    done
}

# Generated sources mirror the examples tree, so relative imports between
# specs resolve as they do next to the .orthos files.
mapfile -t specs < <(spec_files "$examples")
if [ ${#specs[@]} -eq 0 ]; then
  echo "FAIL: no .orthos specs found under $examples" >&2
  exit 1
fi

target_file() {
  case $1 in
    ts) echo "$2.ts" ;;
    ts-test) echo "$2.prop.test.ts" ;;
    ts-sim) echo "$2.sim.ts" ;;
    rust) echo "$2.rs" ;;
    ocaml) echo "$2.ml" ;;
  esac
}

# --- Generate ---------------------------------------------------------------

# The TypeScript modes besides the default one: Int as number under
# $work/number, the modular layout under $work/modular (one directory per
# spec) and all the flags together under $work/modular-number.
gen_ts_modes() { # SOURCE SPEC_WITHOUT_EXTENSION
  local source=$1 stem=$2 target log
  mkdir -p "$(dirname "$work/number/$stem")"
  for target in ts ts-test ts-sim; do
    if ! log=$("$orthos" gen "$source" --target "$target" --ts-number \
      -o "$work/number/$(target_file "$target" "$stem")" 2>&1)
    then
      echo "$log" >&2
      fail "orthos gen --target $target --ts-number $stem"
    fi
  done
  if ! log=$("$orthos" gen "$source" --target ts --validate --with-tests \
    --out-dir "$work/modular/$stem" 2>&1)
  then
    echo "$log" >&2
    fail "orthos gen --target ts --out-dir $stem"
  fi
  if ! log=$("$orthos" gen "$source" --target ts --validate --with-tests --ts-number \
    --ts-camel-case --out-dir "$work/modular-number/$stem" 2>&1)
  then
    echo "$log" >&2
    fail "orthos gen --target ts --out-dir --ts-number --ts-camel-case $stem"
  fi
}

for spec in "${specs[@]}"; do
  gen_ts_modes "$examples/$spec" "${spec%.orthos}"
  dir=$work/$(dirname "$spec")
  base=$(basename "$spec" .orthos)
  mkdir -p "$dir"
  for target in ts ts-test ts-sim rust ocaml; do
    out=$dir/$(target_file "$target" "$base")
    extra_flags=()
    if [ "$target" = "ts" ] || [ "$target" = "rust" ] || [ "$target" = "ocaml" ]; then
      extra_flags=(--validate)
    fi
    # gen prints lint warnings on every run; show them only on failure.
    if ! log=$("$orthos" gen "$examples/$spec" --target "$target" "${extra_flags[@]}" -o "$out" 2>&1)
    then
      echo "$log" >&2
      fail "orthos gen --target $target $spec"
    fi
  done
done

# The specs whose lint paths are replayed: the examples, and PATHS_DIR's
# under paths/. Every one also gets a Rust and an OCaml core, compiled below;
# those with checks in CREATE_DIR/paths run them too.
extra_cores=()
mapfile -t extra < <(spec_files "$path_specs")
replayable=()
for spec in "${specs[@]}"; do replayable+=("$examples/$spec:$spec"); done
for spec in "${extra[@]}"; do
  gen_ts_modes "$path_specs/$spec" "paths/${spec%.orthos}"
  mkdir -p "$(dirname "$work/paths/$spec")"
  targets=(ts ts-test ts-sim rust ocaml)
  extra_cores+=("paths/${spec%.orthos}")
  for target in "${targets[@]}"; do
    out=$work/paths/$(target_file "$target" "${spec%.orthos}")
    extra_flags=()
    if [ "$target" = "ts" ] || [ "$target" = "rust" ] || [ "$target" = "ocaml" ]; then
      extra_flags=(--validate)
    fi
    if ! log=$("$orthos" gen "$path_specs/$spec" --target "$target" "${extra_flags[@]}" -o "$out" 2>&1)
    then
      echo "$log" >&2
      fail "orthos gen --target $target $spec"
    fi
  done
  replayable+=("$path_specs/$spec:paths/$spec")
done

# Each spec gets two drivers, for Int as bigint and as number. A driver creates
# the initial state from the harness's field values, runs the property tests
# from it and prints one simulated ITF trace on stdout.
cat >"$work/number/as_number.ts" <<'EOF'
// The harness writes field values and functions for the default mode, where an
// Int is a bigint. These give them to a core generated with --ts-number.
export function asNumber(value: unknown): any {
  if (typeof value === "bigint") return Number(value);
  if (Array.isArray(value)) return value.map(asNumber);
  if (value === null || typeof value !== "object") return value;
  return Object.fromEntries(Object.entries(value).map(([key, item]) => [key, asNumber(item)]));
}

export function fnsOnNumbers(fns: object): any {
  const onNumbers = (fn: Function) => (...args: unknown[]) =>
    asNumber(fn(...args.map((arg) => (typeof arg === "number" ? BigInt(arg) : arg))));
  return Object.fromEntries(Object.entries(fns).map(([name, fn]) => [name, onNumbers(fn)]));
}
EOF

write_driver() { # DIR BASE IMPORTS INIT FNS
  cat >"$1/$2.run.ts" <<EOF
import { create } from "./$2.ts";
import { runCorePropertyTests } from "./$2.prop.test.ts";
import { runSimulation } from "./$2.sim.ts";
$3

const created = create($4$5);
if (!created.ok) {
  throw new Error(\`create rejects the initial field values: \${created.errors.map((e) => JSON.stringify(e)).join(", ")}\`);
}
const { totalTransitions } = runCorePropertyTests(created.state$5);
console.error(\`property tests: \${totalTransitions} transitions\`);
console.log(JSON.stringify(runSimulation(created.state$5, 1, 500)));
EOF
}

runnable=()
for spec in "${specs[@]}"; do
  dir=$(dirname "$spec")
  base=$(basename "$spec" .orthos)
  init=$inits/${spec%.orthos}.init.ts
  if [ ! -f "$init" ]; then
    fail "no initial field values for $spec: add test/compile/inits/${spec%.orthos}.init.ts"
    continue
  fi
  cp "$init" "$work/$dir/"
  names=init fns= number_fns= converters=asNumber
  if grep -q '^export const fns' "$init"; then
    names="init, fns" fns=", fns" number_fns=", fnsOnNumbers(fns)" converters="asNumber, fnsOnNumbers"
  fi
  write_driver "$work/$dir" "$base" "import { $names } from \"./$base.init.ts\";" init "$fns"
  write_driver "$work/number/$dir" "$base" \
    "import { $names } from \"$work/$dir/$base.init.ts\";
import { $converters } from \"$work/number/as_number.ts\";" \
    "asNumber(init)" "$number_fns"
  runnable+=("$spec")
done

# Create, restore, and seam checks sit next to the generated code they call.
mapfile -t create_files < <(cd "$create_checks" && find . \( -name '*_create.*' -o -name '*_restore.*' -o -name '*_seam.*' \) | sed 's|^\./||' | sort)
for check in "${create_files[@]}"; do
  cp "$create_checks/$check" "$work/$check"
done
checks_with() { printf '%s\n' "${create_files[@]}" | grep "\.$1\$"; }

# --- TypeScript -------------------------------------------------------------

# Node and tsc treat the generated .ts files as ES modules.
echo '{ "type": "module" }' >"$work/package.json"

if have tsc; then
  # Relative paths keep tsc's messages short: escrow/escrow.ts(3,1): ...
  mapfile -t ts_files < <(cd "$work" && find . -name '*.ts' | sed 's|^\./||' | sort)
  if ! (cd "$work" && tsc --strict --noUnusedLocals --noUnusedParameters --noEmit \
    --target es2022 --module nodenext --moduleResolution nodenext \
    --allowImportingTsExtensions "${ts_files[@]}" >&2)
  then
    fail "tsc --strict (errors above)"
  fi
else
  skip "tsc not found; TypeScript is not type-checked"
fi

# Node 23.6+ runs .ts directly by stripping types; otherwise use bun.
ts_runner=()
if have node && node -e 'process.exit(process.features.typescript ? 0 : 1)' 2>/dev/null
then
  ts_runner=(node)
elif have bun; then
  ts_runner=(bun run)
fi

if [ ${#ts_runner[@]} -eq 0 ]; then
  skip "no TypeScript runtime (node with type stripping, or bun); generated TS is not run"
else
  for spec in "${runnable[@]}"; do
    for mode in "" number/; do
      stem=$work/$mode${spec%.orthos}
      if ! log=$("${ts_runner[@]}" "$stem.run.ts" 2>&1 >"$stem.itf.json"); then
        echo "$log" >&2
        fail "property tests / simulation for $mode$spec"
        continue
      fi
      if ! log=$("$orthos" verify "$examples/$spec" --trace "$stem.itf.json" 2>&1); then
        echo "$log" >&2
        fail "orthos verify of the simulated trace for $mode$spec"
      fi
    done
  done
  for check in $(checks_with ts); do
    if ! "${ts_runner[@]}" "$work/$check" >&2; then
      fail "check $check"
    fi
  done
  replayed=0
  for entry in "${replayable[@]}"; do
    src=${entry%%:*}
    rel=${entry#*:}
    core=$work/${rel%.orthos}.ts
    report=$work/${rel%.orthos}.lint.json
    # Lint exits 1 on errors; the report is what matters here
    "$orthos" lint "$src" --format json >"$report" 2>/dev/null
    if ! steps=$("${ts_runner[@]}" "$replay_paths" "$core" "$report"); then
      fail "replaying the lint paths of $rel through the generated step"
    else
      replayed=$((replayed + steps))
    fi
  done
  echo "lint paths: $replayed steps replayed through the generated TS step" >&2
fi

# --- Rust -------------------------------------------------------------------

if have rustc; then
  for spec in "${specs[@]}"; do
    dir=$work/$(dirname "$spec")
    base=$(basename "$spec" .orthos)
    if ! rustc --crate-type lib --edition 2021 -D warnings \
      --crate-name "${base//[^a-zA-Z0-9_]/_}" --out-dir "$dir/rust-out" \
      "$dir/$base.rs" >&2
    then
      fail "rustc $spec"
    fi
  done
  for core in "${extra_cores[@]}"; do
    if ! rustc --crate-type lib --edition 2021 -D warnings \
      --crate-name "$(basename "$core")" --out-dir "$work/$core.rust-out" \
      "$work/$core.rs" >&2
    then
      fail "rustc $core"
    fi
  done
  for check in $(checks_with rs); do
    exe=$work/${check%.rs}
    if ! rustc --edition 2021 -D warnings -o "$exe" "$work/$check" >&2; then
      fail "rustc $check"
    elif ! "$exe" >&2; then
      fail "check $check"
    fi
  done
else
  skip "rustc not found; Rust is not compiled"
fi

# --- OCaml ------------------------------------------------------------------

# Every warning is an error, except for the missing .mli (70): orthos
# generates a single module (GEN-02).
ocaml_flags=(-w +a-70 -warn-error +a -strict-sequence)

if have ocamlfind; then
  mapfile -t ml_dirs < <(find "$work" -name '*.ml' -exec dirname {} \; | sort -u)
  for dir in "${ml_dirs[@]}"; do
    # Compile in dependency order in case one core refers to another.
    mapfile -t sorted < <(cd "$dir" && ocamlfind ocamldep -sort ./*.ml | tr ' ' '\n' | grep .)
    for ml in "${sorted[@]}"; do
      mli="${ml%.ml}.mli"
      if [ -f "$dir/$mli" ]; then
        if ! (cd "$dir" && ocamlfind ocamlopt "${ocaml_flags[@]}" -c "$mli" >&2)
        then
          fail "ocamlopt ${dir#"$work"/}/${mli#./}"
          continue
        fi
      fi
      if ! (cd "$dir" && ocamlfind ocamlopt "${ocaml_flags[@]}" -c "$ml" >&2)
      then
        fail "ocamlopt ${dir#"$work"/}/${ml#./}"
      fi
    done
  done
  # A check links against the core it is named after.
  for check in $(checks_with ml); do
    dir=$work/$(dirname "$check")
    name=$(basename "$check" .ml)
    core=${name%_create}
    core=${core%_restore}
    core=${core%_seam}
    exe=$dir/$name.exe
    if ! (cd "$dir" && ocamlfind ocamlopt "${ocaml_flags[@]}" -o "$exe" \
      "$core.cmx" "$name.cmx" >&2)
    then
      fail "ocamlopt link $check"
    elif ! "$exe" >&2; then
      fail "check $check"
    fi
  done
else
  skip "ocamlfind not found; OCaml is not compiled"
fi

# --- Summary ----------------------------------------------------------------

if [ ${#failures[@]} -gt 0 ]; then
  echo "compile harness: ${#failures[@]} failure(s) across ${#specs[@]} specs:" >&2
  printf '  - %s\n' "${failures[@]}" >&2
  exit 1
fi
if [ "$skips" -gt 0 ]; then
  echo "compile harness: OK (${#specs[@]} specs, $skips check(s) skipped, see SKIP above)" >&2
else
  echo "compile harness: OK (${#specs[@]} specs)" >&2
fi
