# The nixtamal pins (nix/tamal of the surrounding source tree) that nix/outputs.nix
# takes as inputs, as store paths, for the standalone entry points (default.nix,
# overlay.nix, emacs.nix, cache-parity.nix). A standalone checkout carries the pins
# as vendor/nix/tamal, next to the other vendored files.
let
  world = import ./world.nix { };
  sources = import (if world.inSourceTree then ../../../../nix/tamal else ../vendor/nix/tamal) { };
in
{
  inherit (sources) nixpkgs emacs-overlay treefmt-nix;
}
