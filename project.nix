let
  libs = [
    "conventional-commit"
    "devenv-el"
    "dokja-el"
    "jsonl-mode"
    "magit-land"
    "mdx-ts-mode"
    "repo-review"
  ];
in
{
  meta = {
    description = "GNU Emacs 31 configuration with a Nix build layer";
    stack = "nix";
    status = "stable";
    license = "GPL-3.0-or-later";
    platforms = [
      "x86_64-linux"
    ];
  };

  # No package.nix: the distribution builds through nix/outputs.nix, which
  # default.nix and the root nix/inputs.nix both call.
  deploy = {
    type = "none";
  };

  # The public repository Jylhis/jotain (emacs-release-plan(7), EM1) already has a history,
  # so the export appends onto its main and never overwrites it. The kit helpers and the
  # in-tree Emacs Lisp packages go in beside the distribution, under j10s/, where
  # nix/world.nix looks for them in an export.
  publish = {
    outward = true;
    repo = "Jylhis/jotain";
    mode = "append";
    release = "source";
    vendor = {
      "j10s/nix/tamal" = "nix/tamal";
      "j10s/platform/kit/elisp-lib.nix" = "platform/kit/elisp-lib.nix";
      "j10s/platform/kit/source.nix" = "platform/kit/source.nix";
      "j10s/platform/kit/texi-fragment.nix" = "platform/kit/texi-fragment.nix";
      "j10s/platform/kit/testers/test-assertions" = "platform/kit/testers/test-assertions";
      "j10s/platform/kit/testers/test-equal-files" = "platform/kit/testers/test-equal-files";
      "j10s/platform/kit/testers/test-nixos-module-eval" = "platform/kit/testers/test-nixos-module-eval";
      "j10s/projects/libs/conventional-commit" = "projects/libs/conventional-commit";
      "j10s/projects/libs/design" = "projects/libs/design";
      "j10s/projects/libs/devenv-el" = "projects/libs/devenv-el";
      "j10s/projects/libs/dokja-el" = "projects/libs/dokja-el";
      "j10s/projects/libs/jsonl-mode" = "projects/libs/jsonl-mode";
      "j10s/projects/libs/magit-land" = "projects/libs/magit-land";
      "j10s/projects/libs/mdx-ts-mode" = "projects/libs/mdx-ts-mode";
      "j10s/projects/libs/repo-review" = "projects/libs/repo-review";
    };
    # The vendored libraries keep their monorepo entry points (.envrc, default.nix, shell.nix)
    # out of the export: the kernel reads them, nothing in the distribution does.
    # The task files and the release plan stay in the monorepo too.
    exclude = [
      "j10s/projects/libs/design/.envrc"
      "j10s/projects/libs/design/.github"
      "j10s/projects/libs/design/default.nix"
      "j10s/projects/libs/design/nix/pkgs.nix"
      "j10s/projects/libs/design/scripts/lineage"
      "j10s/projects/libs/design/scripts/lineage.py"
      "j10s/projects/libs/design/design-lineage.7"
      "TODO.agents.jsonl"
      "TODO.md"
      "emacs-release-plan.7"
    ]
    ++ builtins.concatMap (
      lib:
      map (f: "j10s/projects/libs/${lib}/${f}") [
        ".envrc"
        "default.nix"
        "shell.nix"
      ]
    ) libs;
  };

  # Read outside the project directory (project.nix(5) uses).
  uses = [
    "projects/libs"
    "projects/libs/dokja-el"
    "projects/libs/j10s-docs"
  ];
}
