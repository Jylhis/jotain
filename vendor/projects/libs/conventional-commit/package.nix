# The conventional-commit Emacs package (platform/kit/elisp-lib.nix). The Emacs distribution
# calls this file inside its package scope; the kernel calls it for the tests.
{
  lib,
  emacsPackages,
  kitScope ? null,
}:
import ../../../platform/kit/elisp-lib.nix { inherit lib emacsPackages kitScope; } {
  pname = "conventional-commit";
  src = ./.;
  project = import ./project.nix;
  packageRequires = epkgs: [ epkgs.magit ];
}
