#!/usr/bin/env bash
# Compile and run migration-enabled generated cores (TS, Rust, OCaml).
#
#   run_migrate.sh ORTHOS MIGRATE_DIR SHIPMENT_DIR

set -uo pipefail

if [ $# -ne 3 ]; then
  echo "usage: $0 ORTHOS MIGRATE_DIR SHIPMENT_DIR" >&2
  exit 2
fi

orthos=$(realpath "$1")
mig_dir=$(realpath "$2")
shipment_dir=$(realpath "$3")

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

failures=()
fail() {
  failures+=("$1")
  echo "FAIL: $1" >&2
}
have() { command -v "$1" >/dev/null 2>&1; }

gen_case() {
  local name=$1 spec=$2 mig=$3
  local dir=$work/$name
  mkdir -p "$dir"
  for target in ts rust ocaml; do
    local ext
    case $target in
      ts) ext=ts ;;
      rust) ext=rs ;;
      ocaml) ext=ml ;;
    esac
    if ! log=$("$orthos" gen "$spec" --migration "$mig" --target "$target" -o "$dir/$name.$ext" 2>&1); then
      echo "$log" >&2
      fail "orthos gen --migration $name ($target)"
    fi
    cp "$mig_dir/${name}_migrate.$ext" "$dir/${name}_migrate.$ext"
  done
}

# A case with no hand-written driver: its generated core must only compile
gen_only() {
  local name=$1 spec=$2 mig=$3
  local dir=$work/$name
  mkdir -p "$dir"
  for target in ts rust ocaml; do
    local ext
    case $target in
      ts) ext=ts ;;
      rust) ext=rs ;;
      ocaml) ext=ml ;;
    esac
    if ! log=$("$orthos" gen "$spec" --migration "$mig" --target "$target" -o "$dir/$name.$ext" 2>&1); then
      echo "$log" >&2
      fail "orthos gen --migration $name ($target)"
    fi
  done
  # The modular TS layout too: the migrations live in codec.ts, apart from the core
  if ! log=$("$orthos" gen "$spec" --migration "$mig" --target ts --out-dir "$dir/ts-modular" 2>&1); then
    echo "$log" >&2
    fail "orthos gen --migration $name (ts --out-dir)"
  fi
}

gen_case shipment "$shipment_dir/shipment.orthos" "$shipment_dir/split.migrate"
gen_case risk "$mig_dir/risk/risk.orthos" "$mig_dir/risk/risk.migrate"
gen_case ticket "$mig_dir/ticket/ticket.orthos" "$mig_dir/ticket/ticket.migrate"
# Only the migration divides: the Int helpers must be emitted anyway
gen_only risk_arith "$mig_dir/risk/risk.orthos" "$mig_dir/risk/arith.migrate"

# --- TypeScript ---
echo '{ "type": "module" }' >"$work/package.json"
if have tsc; then
  mapfile -t ts_files < <(cd "$work" && find . -name '*.ts' | sed 's|^\./||' | sort)
  if ! (cd "$work" && tsc --strict --noUnusedLocals --noUnusedParameters --noEmit --target es2022 --module nodenext \
    --moduleResolution nodenext --allowImportingTsExtensions "${ts_files[@]}" >&2); then
    fail "tsc --strict (migration cores)"
  fi
fi

ts_runner=()
if have node && node -e 'process.exit(process.features.typescript ? 0 : 1)' 2>/dev/null; then
  ts_runner=(node)
elif have bun; then
  ts_runner=(bun run)
fi
if [ ${#ts_runner[@]} -gt 0 ]; then
  for name in shipment risk ticket; do
    if ! "${ts_runner[@]}" "$work/$name/${name}_migrate.ts" >&2; then
      fail "TS migration test $name"
    fi
  done
fi

# --- Rust ---
if have rustc; then
  if ! rustc --crate-type lib --edition 2021 -D warnings --crate-name risk_arith \
    --out-dir "$work/risk_arith/rust-out" "$work/risk_arith/risk_arith.rs" >&2; then
    fail "rustc lib risk_arith"
  fi
  for name in shipment risk ticket; do
    if ! rustc --crate-type lib --edition 2021 -D warnings \
      --crate-name "$name" --out-dir "$work/$name/rust-out" "$work/$name/$name.rs" >&2; then
      fail "rustc lib $name"
    fi
    if ! rustc --edition 2021 -D warnings -o "$work/$name/${name}_migrate" \
      "$work/$name/${name}_migrate.rs" >&2; then
      fail "rustc test $name"
    elif ! "$work/$name/${name}_migrate" >&2; then
      fail "Rust migration test $name"
    fi
  done
fi

# --- OCaml ---
ocaml_flags=(-w +a-70 -warn-error +a -strict-sequence)
if have ocamlfind; then
  if ! (cd "$work/risk_arith" && ocamlfind ocamlopt "${ocaml_flags[@]}" -c risk_arith.mli \
    && ocamlfind ocamlopt "${ocaml_flags[@]}" -c risk_arith.ml >&2); then
    fail "ocamlopt risk_arith"
  fi
  for name in shipment risk ticket; do
    dir=$work/$name
    if ! (cd "$dir" && ocamlfind ocamlopt "${ocaml_flags[@]}" -c "$name.mli" >&2); then
      fail "ocamlopt $name.mli"
    elif ! (cd "$dir" && ocamlfind ocamlopt "${ocaml_flags[@]}" -c "$name.ml" >&2); then
      fail "ocamlopt $name.ml"
    elif ! (cd "$dir" && ocamlfind ocamlopt "${ocaml_flags[@]}" -c "${name}_migrate.ml" >&2); then
      fail "ocamlopt ${name}_migrate.ml"
    elif ! (cd "$dir" && ocamlfind ocamlopt "${ocaml_flags[@]}" -o "${name}_migrate.exe" \
      "$name.cmx" "${name}_migrate.cmx" >&2); then
      fail "ocamlopt link ${name}_migrate"
    elif ! "$dir/${name}_migrate.exe" >&2; then
      fail "OCaml migration test $name"
    fi
  done
fi

if [ ${#failures[@]} -gt 0 ]; then
  echo "migration compile harness: ${#failures[@]} failure(s):" >&2
  printf '  - %s\n' "${failures[@]}" >&2
  exit 1
fi
echo "migration compile harness: OK (shipment, risk, ticket, risk_arith across TS/Rust/OCaml)" >&2
