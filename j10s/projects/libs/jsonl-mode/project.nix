# project.nix contract (docs/man5/project.nix.5). Pure data: build logic lives in package.nix.
{
  meta = {
    description = "Emacs major mode for JSON Lines files with a drawn pretty view";
    stack = "elisp";
    version = "0.1.0";
    status = "stable";
    license = "GPL-3.0-or-later";
  };

  package = ./package.nix;

  tests.test.hermetic = "sandbox";
}
