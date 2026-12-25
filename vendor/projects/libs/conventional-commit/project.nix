# project.nix contract (docs/man5/project.nix.5). Pure data: build logic lives in package.nix.
{
  meta = {
    description = "Conventional Commits prefix picker for the magit commit buffer";
    stack = "elisp";
    version = "0.1.0";
    status = "stable";
    license = "GPL-3.0-or-later";
  };

  package = ./package.nix;

  tests.test.hermetic = "sandbox";
}
