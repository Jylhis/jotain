# The nixtamal pins of the j10s tree (nix/tamal) that nix/outputs.nix takes as
# inputs, as store paths, for the entry points that do not go through the
# root nix/inputs.nix (default.nix, overlay.nix, emacs.nix, cache-parity.nix). An export
# carries the pins as j10s/nix/tamal (publish.vendor), next to the other vendored files.
let
  world = import ./world.nix { };
  sources = import (if world.inMonorepo then ../../../../nix/tamal else ../j10s/nix/tamal) { };
in
{
  inherit (sources) nixpkgs emacs-overlay treefmt-nix;
}
