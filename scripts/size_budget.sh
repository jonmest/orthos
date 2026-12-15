#!/usr/bin/env bash
# Enforces the size budgets from docs/STYLE.md: files under MAX_FILE lines,
# top-level functions under MAX_FN lines. Existing offenders are listed in
# scripts/size_budget.allow with their current size; they may shrink, never grow.
#
#   scripts/size_budget.sh            check (exit 1 on violations)
#   scripts/size_budget.sh --update   rewrite the allowlist from today's sizes
#                                     (only for shrinking; review the diff)
set -euo pipefail

MAX_FILE=1000
MAX_FN=100
root="$(cd "$(dirname "$0")/.." && pwd)"
allow="$root/scripts/size_budget.allow"
cd "$root"

# Prints "<key> <lines>" for every file and top-level function over budget.
# A function runs from its column-0 `let`/`and` to the next column-0 item.
measure() {
  git ls-files 'lib/*.ml' 'bin/*.ml' 'test/*.ml' | while read -r f; do
    awk -v f="$f" -v max_file="$MAX_FILE" -v max_fn="$MAX_FN" '
      function close_fn(end_line) {
        if (name != "" && end_line - start > max_fn) {
          key = f ":" name
          if (key in seen) key = key "#" (++seen[key]); else seen[key] = 1
          print key, end_line - start
        }
        name = ""
      }
      /^(let|and|type|module|open|exception|include|external|\(\*)/ {
        close_fn(last_code)
        if (match($0, /^(let|and)( rec)? [a-z_][A-Za-z0-9_'\'']*/)) {
          n = split(substr($0, RSTART, RLENGTH), parts, " ")
          name = parts[n]; start = NR
        }
      }
      NF { last_code = NR }
      END {
        close_fn(last_code)
        if (NR > max_file) print f, NR
      }' "$f"
  done | sort
}

if [[ "${1:-}" == "--update" ]]; then
  measure > "$allow"
  echo "Wrote $(wc -l < "$allow") entries to scripts/size_budget.allow"
  exit 0
fi

status=0
while read -r key size; do
  budget="$(awk -v k="$key" '$1 == k { print $2 }' "$allow" 2>/dev/null)"
  if [[ -z "$budget" ]]; then
    echo "over budget: $key is $size lines (file max $MAX_FILE, function max $MAX_FN)"
    status=1
  elif (( size > budget )); then
    echo "grew: $key is $size lines, allowlisted at $budget; split it instead"
    status=1
  fi
done < <(measure)
exit "$status"
