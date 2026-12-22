#!/usr/bin/env bash
set -euo pipefail

echo "Running Scala 3 style syntax gate..."

# Block common Scala 2 brace-style syntax forms so we do not drift back.
# This intentionally targets high-signal patterns used in this repo.
patterns=(
  '^[[:space:]]*(object|class|trait|enum)[[:space:]].*\{[[:space:]]*$'
  '^[[:space:]]*match[[:space:]]*\{[[:space:]]*$'
  '^[[:space:]]*(if|while|for)[[:space:]]*\(.*\)[[:space:]]*\{[[:space:]]*$'
  '^[[:space:]]*try[[:space:]]*\{[[:space:]]*$'
)

# BSD grep reports a missing path as "no match" when --include is set, so check first.
src_dirs=(modules/*/src)
if [[ ! -d "${src_dirs[0]}" ]]; then
  echo "$0: no modules/*/src directories found; run from the repo root" >&2
  exit 1
fi

status=0

for pattern in "${patterns[@]}"; do
  rc=0
  matches="$(grep -rnE --include='*.scala' "$pattern" "${src_dirs[@]}")" || rc=$?
  if [[ "$rc" -eq 0 ]]; then
    echo "Found Scala 2 brace-style syntax matching pattern: $pattern"
    echo "$matches"
    status=1
  elif [[ "$rc" -ne 1 ]]; then
    # grep exits 1 for "no match"; anything else means the check did not run.
    echo "$0: grep failed with exit code $rc" >&2
    exit "$rc"
  fi
done

if [[ "$status" -ne 0 ]]; then
  echo
  echo "Scala 3 style gate failed. Use significant indentation / optional braces style."
  exit 1
fi

echo "Scala 3 style syntax gate passed."
