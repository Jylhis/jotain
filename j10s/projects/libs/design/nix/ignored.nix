# True for a path that .gitignore keeps out of a checkout: dev state, build
# outputs, caches, local secrets. Valid in both worlds, like pkgs.nix: in the
# monorepo it is platform/kit/source.nix's list; in the public projection, where
# `../../../..` does not exist, it is nixpkgs' cleanSourceFilter plus the
# common names below.
{ lib }:
let
  inMonorepo =
    builtins.stringLength (toString ../../../..) > builtins.stringLength builtins.storeDir
    && builtins.pathExists ../../../../platform/kit/source.nix;
  fallback =
    path: type:
    !(lib.cleanSourceFilter path type)
    || builtins.elem (baseNameOf path) [
      ".direnv"
      ".env"
      ".venv"
      "node_modules"
      "__pycache__"
    ]
    || lib.hasPrefix ".devenv" (baseNameOf path);
in
if inMonorepo then (import ../../../../platform/kit/source.nix).ignored else fallback
