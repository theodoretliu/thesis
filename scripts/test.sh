#!/usr/bin/env bash
# Every check but the build, at once: the core's tests, each class of the
# frontend's tests, and ruff. They don't depend on each other. TEST_JOBS is how
# many run at a time (8). Only failures print their output.
set -uo pipefail
cd "$(git rev-parse --show-toplevel)"
primary=$(dirname "$(cd "$(git rev-parse --git-common-dir)" && pwd)")
eval "$(opam env --switch="$primary/checker" --set-switch)"
log=$(mktemp -d); export log; trap 'rm -rf "$log"' EXIT

one() { # one NAME: run a check, and keep its output
  local start=$SECONDS
  case $1 in
    core) cd checker && dune test --force ;;
    ruff-format) cd frontend && uvx -q ruff format --check . ;;
    ruff) cd frontend && uvx -q ruff check . ;;
    *) cd frontend && python3 -m unittest "$1" ;;
  esac > "$log/$1" 2>&1 || echo "$1" >> "$log/FAILED"
  echo "$((SECONDS - start))s $1" >> "$log/times"
}
export -f one

classes=$(cd frontend && python3 -m tests.classes) || exit 1
names="core ruff-format ruff $classes"
printf '%s\n' $names | xargs -P "${TEST_JOBS:-8}" -I{} bash -c 'one {}'
if [[ -e $log/FAILED ]]; then
  while read -r name; do
    echo "== $name failed"; grep -v '^ld: warning' "$log/$name" | tail -40
  done < "$log/FAILED"
  exit 1
fi
echo "slowest: $(sort -rn "$log/times" | head -4 | paste -sd, - | sed 's/,/, /g')"
cat "$log"/tests.* | awk '/^Ran /{n += $2} END {print "all checks pass: " n " frontend tests, core tests, ruff"}'
