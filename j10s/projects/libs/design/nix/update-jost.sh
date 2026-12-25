#!/usr/bin/env bash
# Move the Jost webfont pin of nix/webfonts.nix to the newest @fontsource-variable/jost on
# the npm registry, then rebuild fonts/ and fonts.css with `just fonts` (the latin and
# latin-ext slices and the fallback metrics; the fonts check diffs fonts/ against the build).
# Run from the repository root.
set -euo pipefail

dir=projects/libs/design
nix_file=$dir/nix/webfonts.nix
registry=https://registry.npmjs.org/@fontsource-variable/jost/latest

meta=$(curl -fsS "$registry")
version=$(jq -er .version <<<"$meta")
tarball=$(jq -er .dist.tarball <<<"$meta")
integrity=$(jq -er .dist.integrity <<<"$meta")

old=$(sed -n 's/^  jostVersion = "\(.*\)";$/\1/p' "$nix_file")
[ -n "$old" ] || { echo "update-jost: no jostVersion in $nix_file" >&2; exit 1; }
if [ "$old" = "$version" ]; then
	echo "update-jost: jost $old is current"
	exit 0
fi

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
curl -fsS -o "$work/jost.tgz" "$tarball"
actual=$(nix hash file --type sha512 --sri "$work/jost.tgz")
if [ "$actual" != "$integrity" ]; then
	echo "update-jost: integrity mismatch: registry $integrity, download $actual" >&2
	exit 1
fi

sed -i \
	-e "s|^  jostVersion = \".*\";\$|  jostVersion = \"$version\";|" \
	-e "/^  jostVariableTgz = /,/^  };/ s|^    hash = \"sha512-.*\";\$|    hash = \"$integrity\";|" \
	"$nix_file"
# The build owns the trimmed and latin-ext files, the fallback metrics and the licence
# text: rebuild fonts/ the way `just fonts` does, then regenerate the tracked fonts.css.
(cd "$dir" && just fonts && just generate)
echo "update-jost: $old -> $version"
