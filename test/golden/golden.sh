#!/usr/bin/env bash
# Behaviour snapshot as golden files. Prints the output and
# exit code of one CLI command over every spec or system file below, in a fixed
# order; dune diffs it against the committed COMMAND.expected, and
# `dune promote` accepts an intended change.
#
#   golden.sh BIN COMMAND...      run from the project root
#
# Keys matching scripts/snapshot.unstable (outputs that depend on solver
# timing) are skipped, as in scripts/snapshot.sh.
set -euo pipefail

# Plain output: cmdliner styles its messages for a terminal that supports it
export TERM=dumb
bin="$(realpath "$1")"
shift
cmd="$*"

inputs() {
  # Tracked inputs only: globs one level deep, so nothing under an untracked src/ is picked up
  printf '%s\n' examples/*/*.orthos examples/*/*.system \
    test/compile/paths/*.orthos \
    test/fixtures/exp01/*.orthos | grep -v '\*' | LC_ALL=C sort
}

# Which inputs a command applies to: system-only and spec-only commands
applies() {
  local file="$1"
  case "$cmd" in
  lint) true ;;
  *) [[ "$file" == *.orthos ]] ;;
  esac
}

# Proof timeouts are wall-clock, and every golden command runs all its inputs
# at once: give lint's proofs headroom, so a loaded machine keeps the output
extra=""
case "$cmd" in
lint*) extra="--proof-timeout 30 --proof-budget 120" ;;
esac

unstable=()
mapfile -t unstable < <(grep -v '^#' scripts/snapshot.unstable | grep .)

stable() {
  local key pattern
  key="$(printf '%s__%s' "$1" "$cmd" | tr '/ ' '__' | tr -s '_')"
  for pattern in "${unstable[@]}"; do
    # shellcheck disable=SC2053 # the pattern is a glob by design
    [[ "$key" == $pattern ]] && return 1
  done
  return 0
}

work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT

selected=()
while read -r file; do
  if applies "$file" && stable "$file"; then selected+=("$file"); fi
done < <(inputs)

run_one() {
  local i="$1" file="$2"
  # shellcheck disable=SC2086 # cmd and extra are word lists by design
  { "$bin" $cmd $extra "$file" 2>&1 && echo "[exit 0]" || echo "[exit $?]"; } >"$work/$i"
}
export -f run_one
export bin cmd extra work

for i in "${!selected[@]}"; do printf '%s\0%s\0' "$i" "${selected[$i]}"; done |
  xargs -0 -n2 -P "$(nproc)" bash -c 'run_one "$0" "$1"'

for i in "${!selected[@]}"; do
  printf '=== %s\n' "${selected[$i]}"
  cat "$work/$i"
done
