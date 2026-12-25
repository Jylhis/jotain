#!/usr/bin/env bash
# Move eca-server to the latest GitHub release of editor-code-assistant/eca and copy the
# checksums of its two release assets from their .sha256 sidecars. Run from the repository
# root.
set -euo pipefail

file=projects/distros/emacs/nix/eca-server.nix
repo=editor-code-assistant/eca

version=$(curl -fsS "https://api.github.com/repos/$repo/releases/latest" | jq -er .tag_name)
version=${version#v}
old=$(sed -n 's/^  version = "\(.*\)";$/\1/p' "$file")
[ -n "$old" ] || { echo "update-eca-server: no version in $file" >&2; exit 1; }
if [ "$old" = "$version" ]; then
	echo "update-eca-server: eca $old is current"
	exit 0
fi

declare -A sums=()
for pair in x86_64-linux:eca-native-static-linux-amd64.zip aarch64-linux:eca-native-linux-aarch64.zip; do
	asset=${pair#*:}
	sidecar=$(curl -fsSL "https://github.com/$repo/releases/download/$version/$asset.sha256")
	sum=${sidecar%% *}
	[[ $sum =~ ^[0-9a-f]{64}$ ]] || { echo "update-eca-server: bad checksum for $asset: $sidecar" >&2; exit 1; }
	sums[${pair%%:*}]=$sum
done

sed -i "s|^  version = \".*\";\$|  version = \"$version\";|" "$file"
for system in "${!sums[@]}"; do
	sed -i "/^    $system = {\$/,/^    };\$/ s|^      sha256 = \".*\";\$|      sha256 = \"${sums[$system]}\";|" "$file"
done
echo "update-eca-server: $old -> $version"
