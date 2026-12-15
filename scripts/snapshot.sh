#!/usr/bin/env bash
# Behaviour snapshot for refactors: the full
# set, every command and codegen target. test/golden/ commits a subset that
# dune test checks.
# Runs the built CLI over every tracked spec and system file, for every
# command that produces output and every codegen target, and writes one file
# per (input, command) holding stdout, stderr and the exit code.
#
#   scripts/snapshot.sh OUT_DIR          take a snapshot of the current tree
#   scripts/snapshot.sh --compare A B    diff B's outputs against A's (exit 1 if any differ)
#
# Honours DUNE_BUILD_DIR, and SNAPSHOT_ONLY (a glob over output keys, e.g.
# '*_gen_--target_rust*') to take a partial snapshot. Commands whose output depends on solver timing are
# listed in scripts/snapshot.unstable and skipped.
set -euo pipefail

root="$(cd "$(dirname "$0")/.." && pwd)"

if [[ "${1:-}" == "--compare" ]]; then
  # Compares every output in B with the same output in A, so B may be partial
  base="$2" new="$3" differ=0
  for f in "$new"/*; do
    key="$(basename "$f")"
    if ! cmp -s "$base/$key" "$f"; then
      { diff -u "$base/$key" "$f" || true; } | head -60 || true
      differ=$((differ + 1))
    fi
  done
  total="$(ls "$new" | wc -l)"
  if ((differ == 0)); then echo "snapshots identical ($total outputs)"; exit 0; fi
  echo "snapshots differ: $differ of $total outputs"
  exit 1
fi

out="$(realpath -m "${1:?usage: snapshot.sh OUT_DIR}")"
cd "$root"
# --root: a worktree nested in another checkout must build itself, not its parent
if ! build_log="$(dune build --root "$root" bin/main.exe 2>&1)"; then
  echo "$build_log" >&2
  exit 1
fi
bin="$(realpath "${DUNE_BUILD_DIR:-$root/_build}/default/bin/main.exe")"
rm -rf "$out" && mkdir -p "$out"

spec_commands=(
  "lint" "lint --format json" "doc" "doc --as diagram" "harden --only questions" "doc --as review"
  "doc --as assurance" "export --to openapi" "export --to asyncapi" "harden --only mutants" "harden --only simplify"
  "gen --target ts" "gen --target ts --ts-camel-case --ts-number"
  "gen --target ts-sim" "gen --target ts-test" "gen --target ocaml"
  "gen --target ocaml-test" "gen --target rust" "gen --target rust-test"
)
system_commands=(
  "lint" "gen --target ts" "gen --target ts --ts-camel-case --ts-number"
  "gen --target rust"
)

unstable=()
[[ -f scripts/snapshot.unstable ]] && mapfile -t unstable < <(grep -v '^#' scripts/snapshot.unstable | grep .)

jobs() {
  local file cmd
  while read -r file; do
    if [[ "$file" == *.system ]]; then
      for cmd in "${system_commands[@]}"; do printf '%s\t%s\n' "$file" "$cmd"; done
    else
      for cmd in "${spec_commands[@]}"; do printf '%s\t%s\n' "$file" "$cmd"; done
    fi
  done < <(git ls-files '*.orthos' '*.system')
}

run_one() {
  local file="$1" cmd="$2" key
  key="$(printf '%s__%s' "$file" "$cmd" | tr '/ ' '__' | tr -s '_')"
  # SNAPSHOT_ONLY: a glob that keys must match, for a quick partial snapshot
  [[ -n "${SNAPSHOT_ONLY:-}" && "$key" != $SNAPSHOT_ONLY ]] && return 0
  for pattern in "${unstable[@]}"; do
    [[ "$key" == $pattern ]] && return 0
  done
  # shellcheck disable=SC2086 # cmd is a word list by design
  {
    "$bin" $cmd "$file" 2>&1 && echo "[exit 0]" || echo "[exit $?]"
  } >"$out/$key"
}
export -f run_one
export bin out SNAPSHOT_ONLY
export unstable_list="${unstable[*]:-}"

jobs | while IFS=$'\t' read -r file cmd; do
  printf '%s\0%s\0' "$file" "$cmd"
done | xargs -0 -n2 -P "$(nproc)" bash -c 'unstable=($unstable_list); run_one "$0" "$1"'

echo "snapshot: $(ls "$out" | wc -l) outputs in $out"
