# The mdx-ts-mode Emacs package (platform/kit/elisp-lib.nix). The Emacs distribution
# calls this file inside its package scope; the kernel calls it for the tests.
{
  lib,
  emacsPackages,
  kitScope ? null,
}:
import ../../../platform/kit/elisp-lib.nix { inherit lib emacsPackages kitScope; } {
  pname = "mdx-ts-mode";
  src = ./.;
  project = import ./project.nix;
  testRequires = epkgs: [
    (epkgs.treesit-grammars.with-grammars (grammars: [
      grammars.tree-sitter-markdown
      grammars.tree-sitter-markdown-inline
      grammars.tree-sitter-tsx
      grammars.tree-sitter-yaml
    ]))
  ];
}
