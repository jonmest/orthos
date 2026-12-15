#!/usr/bin/env bash
# Compile and run the code orthos generates for a system file.
#
#   run_system.sh ORTHOS SYSTEM DRIVER_DIR
#
# Generates the system module and the core of each member spec (the specs
# its `one` and `many` components name) for TypeScript and Rust, then:
#   - type-checks DRIVER_DIR/drive.ts with the generated code, tsc --strict;
#   - runs it (node with type stripping), which steps the system and checks
#     each outcome;
#   - compiles DRIVER_DIR/main.rs with the generated modules, warnings
#     denied, and runs it;
#   - when DRIVER_DIR/probes exists (invariants that do not hold), lints the
#     system with them appended and replays every path it reports through
#     the generated TypeScript system step (replay_system_paths.mts): system
#     lint and the generated code must agree on each step's outcome, rule
#     and next world; then the same through the generated Rust system step
#     (replay_system_paths_rust.mts writes the program). Every probe must
#     yield a path. Then random walks from the probes' starts, through the
#     TS step (walk_system.mts), are replayed through the Rust step: the
#     two targets must agree on every step. The same walks, written as
#     system traces, must pass `orthos verify`.
#
# A missing toolchain skips its checks with a message; any failure exits 1.

set -uo pipefail

if [ $# -ne 3 ]; then
  echo "usage: $0 ORTHOS SYSTEM DRIVER_DIR" >&2
  exit 2
fi
orthos=$(realpath "$1")
system=$(realpath "$2")
drivers=$(realpath "$3")
spec_dir=$(dirname "$system")
name=$(basename "$system" .system)
replay=$(realpath "$(dirname "$0")/replay_system_paths.mts")
replay_rust=$(realpath "$(dirname "$0")/replay_system_paths_rust.mts")
walk=$(realpath "$(dirname "$0")/walk_system.mts")

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
failures=0
fail() {
  failures=$((failures + 1))
  echo "FAIL: $1" >&2
}
have() { command -v "$1" >/dev/null 2>&1; }

# The member specs: the import paths of the aliases components are declared
# with; and each component with the generated core of its spec
import_of() {
  sed -nE "s/^import \"([^\"]+)\"[[:space:]]+as[[:space:]]+$1[[:space:]]*$/\1/p" "$system"
}
members=()
for alias in $(sed -nE 's/^(one|many)[[:space:]]+[a-z_]+:[[:space:]]+([A-Za-z_]+).*/\2/p' "$system" | sort -u); do
  path=$(import_of "$alias")
  if [ -z "$path" ]; then
    fail "no import for the component spec $alias"
  else
    members+=("$spec_dir/$path")
  fi
done
cores=()
while read -r component alias; do
  cores+=("$component=$(basename "$(import_of "$alias")" .orthos).ts")
done < <(sed -nE 's/^(one|many)[[:space:]]+([a-z_]+):[[:space:]]+([A-Za-z_]+).*/\2 \3/p' "$system")

gen() { # SOURCE TARGET OUT
  "$orthos" gen "$1" --target "$2" -o "$3" >/dev/null || fail "orthos gen $1 --target $2"
}

mkdir -p "$work/ts" "$work/rust"
for spec in "${members[@]}"; do
  base=$(basename "$spec" .orthos)
  gen "$spec" ts "$work/ts/$base.ts"
  gen "$spec" rust "$work/rust/$base.rs"
done
gen "$system" ts "$work/ts/$name.ts"
gen "$system" rust "$work/rust/$name.rs"
cp "$drivers/drive.ts" "$work/ts/"
cp "$drivers/main.rs" "$work/rust/"

if have tsc; then
  if ! (cd "$work/ts" && tsc --strict --noUnusedLocals --noUnusedParameters --noEmit --target es2022 --module nodenext \
    --allowImportingTsExtensions --skipLibCheck ./*.ts); then
    fail "tsc --strict on the $name system (errors above)"
  fi
else
  echo "SKIP: tsc not found; the $name system's TypeScript is not type-checked" >&2
fi

if have node && node -e 'process.exit(process.features.typescript ? 0 : 1)' 2>/dev/null; then
  (cd "$work/ts" && node --no-warnings drive.ts) || fail "the $name system's TypeScript driver"
else
  echo "SKIP: no node with type stripping; the $name system's TypeScript is not run" >&2
fi

if have rustc; then
  if rustc --edition 2021 -D warnings -o "$work/rust/drive" "$work/rust/main.rs" >&2; then
    "$work/rust/drive" || fail "the $name system's Rust driver"
  else
    fail "rustc on the $name system (errors above)"
  fi
else
  echo "SKIP: rustc not found; the $name system's Rust is not compiled" >&2
fi

if [ -f "$drivers/probes" ]; then
  if have node && node -e 'process.exit(process.features.typescript ? 0 : 1)' 2>/dev/null; then
    # The probed system sits next to copies of the member specs, whose
    # imports it shares
    mkdir -p "$work/probes"
    cp "$spec_dir"/*.orthos "$work/probes/"
    cat "$system" "$drivers/probes" >"$work/probes/$name.system"
    report="$work/$name.probes.json"
    # Lint exits 1 on the probes' violations; the report is what matters
    "$orthos" lint "$work/probes/$name.system" --format json >"$report" 2>/dev/null
    expected=$(grep -cE '^\[[A-Z0-9-]+\]' "$drivers/probes")
    replayed() { # TARGET COUNTS
      read -r paths steps <<<"$2"
      if [ "$paths" -ne "$expected" ]; then
        fail "$expected probes of the $name system, but lint reports $paths paths"
      fi
      echo "$name system: $paths lint paths, $steps steps replayed through the generated $1 step" >&2
    }
    if counts=$(cd "$work/ts" && node --no-warnings "$replay" "$name.ts" "$report" "${cores[@]}"); then
      replayed TS "$counts"
    else
      fail "replaying the $name system's lint paths through the generated TS step"
    fi
    if have rustc; then
      if ! node --no-warnings "$replay_rust" "$report" "$work/rust" "${cores[@]/%.ts/}" >/dev/null; then
        fail "writing the Rust replay of the $name system's lint paths"
      elif ! rustc --edition 2021 -o "$work/rust/replay" "$work/rust/replay.rs" >&2; then
        fail "rustc on the Rust replay of the $name system's lint paths (errors above)"
      elif counts=$("$work/rust/replay"); then
        replayed Rust "$counts"
      else
        fail "replaying the $name system's lint paths through the generated Rust step"
      fi
      # Random walks from the probes' starts through the TS step, replayed
      # through the Rust one: the two targets must agree on every step
      walks="$work/$name.walks.json"
      if ! (cd "$work/ts" && node --no-warnings "$walk" "$name.ts" "$report" "$walks" 1 100 12 "${cores[@]}" >/dev/null); then
        fail "walking the $name system through the generated TS step"
      elif ! counts=$(node --no-warnings "$replay_rust" "$walks" "$work/rust" "${cores[@]/%.ts/}"); then
        fail "writing the Rust replay of the $name system's random walks"
      elif ! rustc --edition 2021 -o "$work/rust/walks" "$work/rust/replay.rs" >&2; then
        fail "rustc on the Rust replay of the $name system's random walks (errors above)"
      elif ! "$work/rust/walks" >/dev/null; then
        fail "the generated TS and Rust steps of the $name system disagree on a random walk (above)"
      else
        read -r paths steps <<<"$counts"
        echo "$name system: $paths random walks, $steps steps agree in the generated TS and Rust steps" >&2
      fi
    else
      echo "SKIP: rustc not found; the $name system's lint paths are not replayed in Rust" >&2
    fi
    # The same random walks as system traces: orthos verify replays each,
    # so trace replay and the generated TS step agree on every step
    mkdir -p "$work/traces"
    if ! (cd "$work/ts" && node --no-warnings "$walk" "$name.ts" "$report" "$work/walks.json" 1 100 12 --traces="$work/traces" "${cores[@]}" >/dev/null); then
      fail "walking the $name system through the generated TS step"
    else
      verified=0
      for trace in "$work"/traces/walk-*.json; do
        if "$orthos" verify "$system" --trace "$trace" >/dev/null 2>"$work/verify.err"; then
          verified=$((verified + 1))
        else
          cat "$work/verify.err" >&2
          fail "orthos verify disagrees with the generated TS step of the $name system on $(basename "$trace")"
          break
        fi
      done
      echo "$name system: orthos verify replays $verified random walks of the generated TS step" >&2
    fi
  else
    echo "SKIP: no node with type stripping; the $name system's lint paths are not replayed" >&2
  fi
fi

[ "$failures" -eq 0 ]
