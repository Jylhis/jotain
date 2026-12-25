# The outputs of nix/outputs.nix for the entry points that do not use the
# root nix/inputs.nix: the nixtamal pins of the tree stand in for the inputs.
let
  s = import ./locked.nix;
  world = import ./world.nix { };
in
import ./outputs.nix {
  nixpkgs = {
    outPath = s.nixpkgs;
    lib = import "${s.nixpkgs}/lib";
  };
  emacs-overlay.overlays.default = import s.emacs-overlay;
  treefmt-nix.lib = import s.treefmt-nix;
  inherit (world) kit design libs;
}
