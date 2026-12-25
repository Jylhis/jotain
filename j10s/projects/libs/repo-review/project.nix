# project.nix contract (docs/man5/project.nix.5). Pure data: build logic lives in package.nix.
{
  meta = {
    description = "Whole-repository code review queue for Emacs, with Forge pull request posting";
    stack = "elisp";
    version = "0.1.0";
    status = "stable";
    license = "GPL-3.0-or-later";
  };

  package = ./package.nix;

  tests.test.hermetic = "sandbox";
}
