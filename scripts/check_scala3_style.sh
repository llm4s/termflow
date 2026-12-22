#!/usr/bin/env bash
set -euo pipefail

echo "Running Scala 3 style syntax gate..."

# Block common Scala 2 brace-style syntax forms so we do not drift back.
# This intentionally targets high-signal patterns used in this repo.
# Only a brace at the end of a line counts, and never a block passed to a method
# (`xs.map {`, `Try {`, `) {`, `arg = {`), which is also Scala 3 style.
mods='(@[[:alnum:]_.]+[[:space:]]+|[a-z]+(\[[^]]*\])?[[:space:]]+)*' # annotations, `final`, `case`, `private[tui]`...
code='([^[:space:]*/|].*[^[:alnum:]_])?'                                # code before a keyword; not a comment line
open='[[:space:]]*\{[[:space:]]*$'
patterns=(
  "^[[:space:]]*${mods}(object|class|trait|enum|package)[[:space:]].*\{[[:space:]]*$"
  "^[[:space:]]*(\)[[:space:]]*)?(extends|with|derives)[[:space:]].*\{[[:space:]]*$"
  "^[[:space:]]*${mods}given[[:space:]].*[[:space:]]with${open}"
  "^[[:space:]]*extension[[:space:]]*[[(].*\)${open}"
  "^[[:space:]]*${mods}(def|val|var|given)[[:space:]].*[^=<>!]=${open}"
  "^[[:space:]]*\)[[:space:]]*(:.*)?=${open}"
  "^[[:space:]]*${code}(match|then|else|do|yield|try|catch|finally|for)${open}"
  "^[[:space:]]*([^\"*/|]*[^[:alnum:]_\"*/|])?(if|while|for)[[:space:]]*\(.*\)${open}"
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
