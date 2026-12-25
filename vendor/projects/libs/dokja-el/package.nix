# The dokja Emacs package (platform/kit/elisp-lib.nix). The Emacs distribution
# calls this file inside its package scope; the kernel calls it for the tests.
{
  lib,
  emacsPackages,
  kitScope ? null,
  git ? null,
}:
let
  # dokja is linux-only; the Emacs distribution's package scope has no kit scope, so no
  # dokja either.
  dokja = lib.optional (kitScope != null && (kitScope.dokja.meta.available or false)) kitScope.dokja;
in
import ../../../platform/kit/elisp-lib.nix { inherit lib emacsPackages kitScope; } {
  pname = "dokja";
  src = ./.;
  project = import ./project.nix;
  # dokja-explore requires consult when it runs.
  packageRequires = epkgs: [ epkgs.consult ];
  # dokja-real-index runs the dokja binary against a git repository and skips without them.
  testDeps = dokja ++ lib.optional (git != null) git;
}
