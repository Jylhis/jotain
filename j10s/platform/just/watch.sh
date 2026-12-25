#!/usr/bin/env bash
# watch.sh REPO REL CMD...: run CMD now and again each time a file of the project
# REL (repo-root-relative) or of its project.nix `uses` paths changes. The
# `watch` recipes of project.just and the stack fragments call it.
#
# Environment:
#   WATCH_EXTS   comma-separated extensions that trigger a run (default: all files)
#   WATCH_PRINT  when set, print the watchexec command and exit (the tests use it)
#
# CMD finds the changed paths in $WATCHEXEC_EVENTS_FILE, one "kind:path" per
# line. The file is empty on the first run.
set -euo pipefail
repo=$(cd "${1:?usage: watch.sh REPO REL CMD...}" && pwd)
rel=${2:?usage: watch.sh REPO REL CMD...}
shift 2
[ $# -gt 0 ] || {
  echo "usage: watch.sh REPO REL CMD..." >&2
  exit 2
}

paths=("$repo/$rel")
if [ -f "$repo/$rel/project.nix" ] && command -v nix >/dev/null; then
  # project.nix is pure data, so this reads no other file.
  while IFS= read -r use; do
    [ -n "$use" ] && paths+=("$repo/$use")
  done < <(nix eval --json --file "$repo/$rel/project.nix" --apply 'p: p.uses or [ ]' | jq -r '.[]')
fi

args=(--clear --restart --debounce 300ms --emit-events-to=file --project-origin "$repo")
args+=(--ignore 'result' --ignore 'result-*')
for path in "${paths[@]}"; do
  args+=(--watch "$path")
done
[ -n "${WATCH_EXTS:-}" ] && args+=(--exts "$WATCH_EXTS")

if [ -n "${WATCH_PRINT:-}" ]; then
  printf '%s\n' watchexec "${args[@]}" -- "$@"
  exit 0
fi
if ! command -v watchexec >/dev/null; then
  echo "watch: no watchexec on PATH: enter the project shell (direnv allow)" >&2
  exit 1
fi
exec watchexec "${args[@]}" -- "$@"
