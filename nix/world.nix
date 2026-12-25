# Where the kit helpers, the design system and the in-tree Emacs Lisp packages
# live, valid in two worlds:
#
#   monorepo  the in-tree platform/kit, projects/libs/design, projects/libs,
#             and projects/libs/j10s-docs.
#   exported  the vendored j10s/platform/kit and j10s/projects/libs next to the
#             flake, and the vendored j10s/projects/libs/design (or a design argument).
{
  design ? null,
}:
let
  # A fetched export sits directly under the store, where `../../../..` is
  # the store dir itself and probing below it is an eval error, not `false`.
  inMonorepo =
    builtins.stringLength (toString ../../../..) > builtins.stringLength builtins.storeDir
    && builtins.pathExists ../../../../platform/kit/source.nix;
in
if inMonorepo then
  {
    inherit inMonorepo;
    kit = ../../../../platform/kit;
    design = ../../../../projects/libs/design;
    libs = ../../../../projects/libs;
    j10sDocs = ../../../../projects/libs/j10s-docs;
  }
else
  {
    inherit inMonorepo;
    kit = ../j10s/platform/kit;
    design = if design != null then design else ../j10s/projects/libs/design;
    libs = ../j10s/projects/libs;
    # Not part of the export: the distribution then builds without j10s-docs.
    j10sDocs = null;
  }
