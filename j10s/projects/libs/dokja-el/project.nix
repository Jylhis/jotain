# project.nix contract (docs/man5/project.nix.5). Pure data: build logic lives in package.nix.
{
  meta = {
    description = "Emacs client for the dokja code graph: xref backend, symbol search and the pages that document code";
    stack = "elisp";
    version = "0.1.0";
    status = "experimental";
    license = "GPL-3.0-or-later";
  };

  package = ./package.nix;

  # The test shell holds the dokja binary (shell.nix); the package builds the real index.
  uses = [ "projects/apps/dokja" ];

  tests.test.hermetic = "sandbox";
}
