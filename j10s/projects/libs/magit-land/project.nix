# project.nix contract (docs/man5/project.nix.5). Pure data: build logic lives in package.nix.
{
  meta = {
    description = "Emacs summary buffer and land queue section for landing task branches";
    stack = "elisp";
    version = "0.1.0";
    status = "stable";
    license = "GPL-3.0-or-later";
  };

  package = ./package.nix;

  tests.test.hermetic = "sandbox";
}
