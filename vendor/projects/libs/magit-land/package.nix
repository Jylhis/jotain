# The magit-land Emacs package (platform/kit/elisp-lib.nix). The Emacs distribution
# calls this file inside its package scope; the kernel calls it for the tests.
{
  lib,
  emacsPackages,
  kitScope ? null,
  git ? null,
}:
import ../../../platform/kit/elisp-lib.nix { inherit lib emacsPackages kitScope; } {
  pname = "magit-land";
  src = ./.;
  project = import ./project.nix;
  packageRequires = epkgs: [
    epkgs.magit-section
    epkgs.transient
  ];
  testDeps = lib.optional (git != null) git;
}
