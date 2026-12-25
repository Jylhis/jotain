#!/usr/bin/env bash
# check-nix-palette.sh: nix/palette.nix and the JS token reader agree on every role hex in all
# four contexts (light, dark, light-contrast, dark-contrast).
# Usage: scripts/check-nix-palette.sh [--nix-json <file>] [-h | --help] [--version]
# Example: bash scripts/check-nix-palette.sh
set -euo pipefail

nix_json=""
case "${1:-}" in
-h | --help)
  sed -n '2,5p' "$0" | sed 's/^# \{0,1\}//'
  exit 0
  ;;
--version)
  jq -r .version "$(dirname "$0")/../package.json"
  exit 0
  ;;
--nix-json)
  nix_json=${2:?check-nix-palette.sh: --nix-json needs a file}
  ;;
"") ;;
*)
  echo "check-nix-palette.sh: unknown argument: $1" >&2
  exit 2
  ;;
esac

root=$(cd "$(dirname "$0")/.." && pwd)
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT

# Both readers give { "<context>/<role>": "#hex" } with the role keys of the generator.
ROOT="$root" bun --eval '
  const { load } = await import(process.env.ROOT + "/scripts/lib/source.mjs");
  const { roleMap } = await import(process.env.ROOT + "/scripts/lib/emit.mjs");
  const { theme } = load();
  const out = {};
  const modes = ["light", "dark", "light-contrast", "dark-contrast"];
  for (const [role, v] of Object.entries(roleMap(theme)))
    for (const m of modes) out[`${m}/${role}`] = v[m];
  for (const a of theme.ansi) for (const m of modes) out[`${m}/ansi.${a.name}`] = a[m];
  console.log(JSON.stringify(out));
' >"$tmp/js.json"

# A Nix build passes the Nix side as a file; it cannot run nix eval.
if [ -n "$nix_json" ]; then
  cp "$nix_json" "$tmp/nix.json"
else
  nix eval --impure --json \
    --expr "import $root/nix/palette-flat.nix { lib = import <nixpkgs/lib>; }" >"$tmp/nix.json"
fi

# Every key must exist on both sides.
jq -S . "$tmp/js.json" >"$tmp/js.sorted"
jq -S . "$tmp/nix.json" >"$tmp/nix.sorted"
if diff -u "$tmp/js.sorted" "$tmp/nix.sorted" >"$tmp/diff"; then
  echo "ok: nix/palette.nix matches the JS reader ($(jq length "$tmp/js.json") values)"
else
  cat "$tmp/diff" >&2
  exit 1
fi
