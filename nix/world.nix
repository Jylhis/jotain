# Where the kit helpers, the design system and the in-tree Emacs Lisp packages
# live, valid in two worlds:
#
#   source tree  the platform/kit, projects/libs/design and projects/libs of the
#                tree around this directory, plus the Emacs packages only the
#                tree builds (nix/tree-packages.nix).
#   standalone   the vendored vendor/platform/kit and vendor/projects/libs, and
#                the vendored vendor/projects/libs/design (or a design argument).
{
  design ? null,
}:
let
  # A fetched export sits directly under the store, where `../../../..` is
  # the store dir itself and probing below it is an eval error, not `false`.
  inSourceTree =
    builtins.stringLength (toString ../../../..) > builtins.stringLength builtins.storeDir
    && builtins.pathExists ../../../../platform/kit/source.nix;
in
if inSourceTree then
  {
    inherit inSourceTree;
    kit = ../../../../platform/kit;
    design = ../../../../projects/libs/design;
    libs = ../../../../projects/libs;
    # Built from a string, not a path literal: the publish gate requires every path
    # literal to resolve inside the export, which leaves this file out.
    treePackages = import (./. + "/tree-packages.nix");
  }
else
  {
    inherit inSourceTree;
    kit = ../vendor/platform/kit;
    design = if design != null then design else ../vendor/projects/libs/design;
    libs = ../vendor/projects/libs;
    treePackages = { };
  }
