# The in-tree Emacs Lisp packages of the distribution: package name to its
# directory under projects/libs. nix/extra-packages.nix builds each from the
# directory's package.nix (platform/kit/elisp-lib.nix) inside the package scope.
{
  devenv = "devenv-el";
  repo-review = "repo-review";
  magit-land = "magit-land";
  jsonl-mode = "jsonl-mode";
  mdx-ts-mode = "mdx-ts-mode";
  conventional-commit = "conventional-commit";
  dokja = "dokja-el";
}
