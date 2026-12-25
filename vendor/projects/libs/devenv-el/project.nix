# project.nix contract (docs/man5/project.nix.5). Pure data: build logic lives in package.nix.
{
  meta = {
    description = "Emacs integration for devenv.sh: tasks, processes, environment, LSP and MCP";
    stack = "elisp";
    version = "0.2.0";
    status = "stable";
    license = "GPL-3.0-or-later";
  };

  package = ./package.nix;

  tests.test.hermetic = "sandbox";
}
