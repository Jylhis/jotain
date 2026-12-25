# Jylhis design system — the generator's outputs as one derivation.
#
# Runs scripts/generate.mjs + scripts/make-bundle.mjs against a fileset holding
# only the files they read (so stale local generated copies cannot poison the
# build) and installs the results preserving repo-relative paths. Consumers:
#   - nix/themes.nix, nix/themes-per-target.nix — copy their generated
#     install-map entries from here (see nix/generated-files.nix)
#   - nix/npm-package.nix — unions this tree over the npm fileset
#   - nix/ghostty.nix, nix/emacs.nix — pull their generated files from here
{
  lib,
  stdenvNoCC,
  bun,
}:

let
  root = ./..;

  # Only what generate.mjs and make-bundle.mjs read: an edit to anything else
  # under the design tree (docs, CSS, icons, other platforms) leaves the hash alone.
  src = lib.fileset.toSource {
    inherit root;
    fileset = lib.fileset.unions [
      (root + "/package.json")
      (root + "/tokens")
      (root + "/fonts/manifest.json")
      (root + "/platforms/_reference")
      (root + "/runtime/mode.js")
      (root + "/scripts/generate.mjs")
      (root + "/scripts/make-bundle.mjs")
      (root + "/scripts/lib")
      (lib.fileset.fileFilter (file: file.hasExt "jsx" || file.hasExt "js") (root + "/components"))
    ];
  };
in
stdenvNoCC.mkDerivation {
  pname = "jylhis-generated";
  inherit ((lib.importJSON ../package.json)) version;

  inherit src;

  nativeBuildInputs = [ bun ];

  dontConfigure = true;

  buildPhase = ''
    runHook preBuild
    export HOME=$TMPDIR
    bun scripts/generate.mjs --out gen
    bun scripts/make-bundle.mjs --out gen/_ds_bundle.js
    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall
    mkdir -p "$out"
    cp -R gen/. "$out"/
    runHook postInstall
  '';

  meta = {
    description = "Jylhis design system — generated token + platform outputs";
    homepage = "https://github.com/jylhis/design";
    license = lib.licenses.mit;
  };
}
