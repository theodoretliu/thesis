#!/usr/bin/env bash
# Land the current branch on main as one commit. Several sessions and
# worktrees land on main, so this is the only way to do it:
#
#     scripts/land.sh [--dry-run] "Title" "Body"
#
# Holding a lock that all worktrees of this clone share, it merges origin/main
# into the branch, runs every check on the result, and pushes it as a single
# commit on top of origin/main. The push can't overwrite anyone's commit: if
# main moved anyway, it's refused. It never stages files: commit what you mean
# to land first. Afterwards the branch is at the new commit, ready for more.
set -euo pipefail

die() { echo "land: $*. Nothing was landed." >&2; exit 1; }

dry=
if [[ "${1:-}" == --dry-run ]]; then dry=1; shift; fi
[[ $# -ge 1 && -n "$1" ]] || { echo 'usage: scripts/land.sh [--dry-run] "Title" ["Body"]' >&2; exit 2; }
title=$1 body=${2:-}
trailer=${LAND_TRAILER-"Co-Authored-By: Claude Opus 5.6 <noreply@anthropic.com>"}

cd "$(git rev-parse --show-toplevel)"
common=$(cd "$(git rev-parse --git-common-dir)" && pwd)
primary=$(dirname "$common")
branch=$(git symbolic-ref --quiet --short HEAD) || die "not on a branch"
[[ $branch != main ]] || die "on main; work on a branch"
[[ -z "$(git status --porcelain)" ]] || { git status --short >&2; die "there are uncommitted files"; }

# one landing at a time. mkdir is atomic, and macOS has no flock
lock=$common/land.lock
waited=0
until mkdir "$lock" 2>/dev/null; do
  holder=$(cat "$lock/pid" 2>/dev/null || true)
  if [[ -n $holder ]] && ! kill -0 "$holder" 2>/dev/null; then
    die "$lock is left from process $holder, which is gone; remove it if no landing is running"
  fi
  (( waited < ${LAND_WAIT:-1800} )) || die "waited ${waited}s for $(cat "$lock/who" 2>/dev/null || echo another landing)"
  (( waited % 60 )) || echo "land: waiting for $(cat "$lock/who" 2>/dev/null || echo another landing)"
  sleep 5; waited=$((waited + 5))
done
log=$(mktemp -d)
trap 'rm -rf "$lock" "$log"' EXIT
echo $$ > "$lock/pid"; echo "$branch ($PWD)" > "$lock/who"

git fetch --quiet origin main
base=$(git rev-parse origin/main)
if ! git merge --quiet --no-edit origin/main > "$log/merge" 2>&1; then
  git diff --name-only --diff-filter=U >&2 || true
  git merge --abort || true
  die "these files conflict with main; run git merge origin/main, resolve them, and land again"
fi
! git diff --quiet "$base" HEAD || die "there's nothing to land"
! git ls-tree -r HEAD | grep -q '^160000' || die "a git repository is committed inside this one"

run() { # run NAME COMMAND...: quiet, unless it fails
  local name=$1; shift
  if ! "$@" > "$log/$name" 2>&1; then grep -v '^ld: warning' "$log/$name" | tail -40 >&2; die "$name failed"; fi
}

# prose can't break the checks, so only other changes run them
if git diff --name-only "$base" HEAD | grep -qvE '^(docs|writeup|spec)/|\.md$'; then
  eval "$(opam env --switch="$primary/checker" --set-switch)"
  (cd checker && run build dune build)
  scripts/test.sh || die "a check failed"
fi
[[ -z "$(git status --porcelain)" ]] || { git status --short >&2; die "the checks left files behind"; }

message=$title
[[ -z $body ]] || message+=$'\n\n'$body
[[ -z $trailer ]] || message+=$'\n\n'$trailer
commit=$(git commit-tree 'HEAD^{tree}' -p "$base" -m "$message")
if [[ -n $dry ]]; then echo "land: would push $commit: $title"; git diff --stat "$base" "$commit"; exit 0; fi
git push --quiet origin "$commit:refs/heads/main" || die "the push was refused"
# the same files, so this only moves the branch
git reset --quiet --soft "$commit"
git fetch --quiet origin main
echo "landed $(git log --oneline -1 "$commit")"

# keep the primary checkout current, if it's on main. this never overwrites
# local changes: git refuses, and then it's only a warning
if [[ $(git -C "$primary" symbolic-ref --quiet --short HEAD || true) == main ]]; then
  git -C "$primary" merge --quiet --ff-only origin/main ||
    echo "land: $primary is on main but wasn't updated; run git merge --ff-only there" >&2
fi
