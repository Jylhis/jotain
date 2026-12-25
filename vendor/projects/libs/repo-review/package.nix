# The repo-review Emacs package (platform/kit/elisp-lib.nix). The Emacs distribution
# calls this file inside its package scope; the kernel calls it for the tests.
{
  lib,
  emacsPackages,
  kitScope ? null,
  git ? null,
}:
import ../../../platform/kit/elisp-lib.nix { inherit lib emacsPackages kitScope; } {
  pname = "repo-review";
  src = ./.;
  project = import ./project.nix;
  # The tests build throwaway git repositories.
  testDeps = lib.optional (git != null) git;
}
