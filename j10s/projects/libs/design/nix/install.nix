# Jylhis design system: the shared install step of nix/themes.nix and
# nix/themes-per-target.nix.
#
# Generated content is copied from the `generated` derivation (nix/generated.nix),
# never from the source tree: generated outputs are untracked, so a source-tree read
# would break in a clean checkout. The source tree supplies only the hand-authored
# entries of the install map, as a lib.fileset, so an edit to any other file leaves
# the package alone.
{ lib, pkgs }:
let
  generatedFiles = import ./generated-files.nix;
  root = ./..;
  generated = pkgs.callPackage ./generated.nix { };

  isGenerated = f: builtins.elem f.src generatedFiles;
in
files:
let
  src = lib.fileset.toSource {
    inherit root;
    fileset = lib.fileset.unions (map (f: root + "/${f.src}") (lib.filter (f: !isGenerated f) files));
  };

  installLine =
    f:
    let
      mode = f.mode or "0644";
      from = if isGenerated f then "${generated}" else src;
    in
    "install -D -m ${mode} ${from}/${f.src} $out/${f.dest}";
in
{
  inherit src;

  installPhase = ''
    runHook preInstall
    ${lib.concatMapStringsSep "\n" installLine files}
    for f in $out/share/plymouth/themes/*/*.plymouth; do
      [ -e "$f" ] || continue
      substituteInPlace "$f" --replace-fail "=/usr/share/" "=$out/share/"
    done
    runHook postInstall
  '';
}
