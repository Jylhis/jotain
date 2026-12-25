# Remote-builder switch, shared by the root justfile and platform/just/project.just.
#
# The default, `remote=false`, builds every Nix build on this machine.
# `just remote=true <recipe>` or `J10S_REMOTE=true` uses the configured builders
# (nixpkgs-extra nixosModules.nixbuild):
#   just remote=true update-hashes jylhis-com
#   J10S_REMOTE=true just test
# Any other value is an error.
#
# The switch travels as NIX_CONFIG rather than a per-command flag, so every
# nix-family tool a recipe runs (nix, nom, nix-build, nixos-rebuild,
# nix-update) obeys it, including those in bash recipes, and nested `just` or
# `nix develop` calls inherit it. J10S_REMOTE carries the choice into nested
# `just` calls. An inherited `builders =` line is replaced, so an explicit
# `remote=true` also overrides a local default inherited from an outer call.
remote := env("J10S_REMOTE", "false")
export J10S_REMOTE := remote
_nix_config := replace_regex(env("NIX_CONFIG", ""), '(?m)^builders =[^\n]*\n?', "")
export NIX_CONFIG := if remote == "true" {
	_nix_config
} else if remote == "false" {
	_nix_config + "\nbuilders ="
} else {
	error("remote must be true or false, got: " + remote)
}
