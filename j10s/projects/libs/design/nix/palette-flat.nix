# Every role and ANSI hex of nix/palette.nix as { "<context>/<role>": "#hex" }, the shape
# scripts/check-nix-palette.sh compares with the JS token reader.
{ lib }:
let
  t = (import ./palette.nix { inherit lib; }).theme;
  modes = [
    "light"
    "dark"
    "light-contrast"
    "dark-contrast"
  ];
  roles = t.palette // t.syntax // t.status // t.chart;
  ansi = lib.listToAttrs (map (e: lib.nameValuePair "ansi.${e.name}" e) t.ansi);
  all = roles // ansi;
in
lib.listToAttrs (
  lib.concatMap (m: lib.mapAttrsToList (k: v: lib.nameValuePair "${m}/${k}" v.${m}) all) modes
)
