{
  pkgs,
  lib,
  ...
}:
let
  project = import ./project.nix;

  # Generated outputs excluded: they live in derivations (nix/generated.nix),
  # and tests.generated asserts none of them are committed.
  generatedFiles = import ./nix/generated-files.nix;

  src = lib.cleanSourceWith {
    src = ./.;
    filter =
      path: type:
      let
        rel = lib.removePrefix ((toString ./.) + "/") (toString path);
        first = builtins.head (lib.splitString "/" rel);
      in
      !(import ./nix/ignored.nix { inherit lib; } path type)
      && first != ".git"
      && first != "result"
      && first != ".artifact"
      && !lib.hasPrefix ".devenv" first
      && !lib.hasPrefix "result-" first
      && first != "node_modules"
      && first != "tokens.css"
      && first != "tokens-data.js"
      && first != "density.css"
      && first != "_ds_bundle.js"
      && !builtins.elem rel generatedFiles;
  };

  webfonts = pkgs.callPackage ./nix/webfonts.nix { };

  runBun =
    name: script:
    pkgs.stdenvNoCC.mkDerivation {
      pname = "${project.meta.name}-${name}";
      inherit ((pkgs.lib.importJSON ./package.json)) version;
      inherit src;
      nativeBuildInputs = [
        pkgs.bun
        pkgs.git
        pkgs.jq
        pkgs.mandoc
      ];
      dontBuild = true;
      doCheck = true;
      checkPhase = ''
        export HOME=$TMPDIR
        ${script}
      '';
      installPhase = "touch $out";
    };
in
(pkgs.callPackage ./nix/themes.nix { }).overrideAttrs (old: {
  passthru = (old.passthru or { }) // {
    # woff2 subsets built from nixpkgs; `just fonts` copies them into fonts/.
    inherit webfonts;
    inherit (webfonts) pins;

    tests = {
      # Determinism gate: two runs from the token sources must agree
      # byte-for-byte, and no generated output may be committed (generated
      # files live in derivations now — see nix/generated.nix).
      generated = runBun "generated" ''
        bun scripts/generate.mjs --out "$TMP/a" > /dev/null
        bun scripts/generate.mjs --out "$TMP/b" > /dev/null
        diff -r "$TMP/a" "$TMP/b"
        test ! -e tokens.css && test ! -e platforms/ghostty/jylhis-light || {
          echo "generated files must not be committed"
          exit 1
        }
      '';
      # The whole committed fonts/ directory must equal the build.
      fonts = pkgs.j10s.testers.testEqualFiles {
        assertion = "${project.meta.name}-fonts";
        actual = ./fonts;
        expected = webfonts;
        postFailureMessage = "projects/libs/design/fonts differs from the webfonts build; run 'just fonts'.";
      };
      # Hyprland 0.57 reads only Lua. The pinned binary loads each file alone and
      # all of them together through require, as a user config does.
      hyprland =
        let
          themes = pkgs.callPackage ./nix/themes.nix { };
        in
        pkgs.runCommand "${project.meta.name}-hyprland" { nativeBuildInputs = [ pkgs.hyprland ]; } ''
          export HOME=$TMPDIR XDG_RUNTIME_DIR=$TMPDIR
          mkdir config
          cp ${themes}/share/jylhis/hyprland/*.lua config/
          verify() {
            Hyprland --verify-config --config "$1" 2>&1 | tee "$TMPDIR/out"
            grep -q "config ok" "$TMPDIR/out"
          }
          for f in config/*.lua; do verify "$PWD/$f"; done
          for v in ${toString (import ./nix/variants.nix)}; do
            { echo 'require("jylhis")'; echo "require(\"jylhis-$v\")"; echo 'require("jylhis-keys")'; } \
              > config/hyprland.lua
            verify "$PWD/config/hyprland.lua"
          done
          touch $out
        '';
      # The Go module compiles, and its styles keep the contrast floors in every mode.
      charm = pkgs.buildGoModule {
        pname = "${project.meta.name}-charm";
        inherit ((pkgs.lib.importJSON ./package.json)) version;
        src = ./platforms/charm;
        vendorHash = "sha256-g76/mjDSwQG0p9GXnLASNKzaYnlPOLR3rpqsDJFJ3c8=";
      };
      # The tools that read the theme files parse them. Each one prints its complaint and
      # exits 0, so the output has to be empty.
      parsers =
        let
          themes = pkgs.callPackage ./nix/themes.nix { };
        in
        pkgs.runCommand "${project.meta.name}-parsers"
          {
            nativeBuildInputs = [
              pkgs.coreutils
              pkgs.rofi
              pkgs.starship
            ];
          }
          ''
            export HOME=$TMPDIR TERM=xterm-256color
            share=${themes}/share
            quiet() { if [ -s "$1" ]; then cat "$1"; exit 1; fi; }
            for v in ${toString (import ./nix/variants.nix)}; do
              rofi -theme "$share/jylhis/rofi/jylhis-$v.rasi" -dump-theme > "$TMPDIR/theme" 2> "$TMPDIR/err"
              quiet "$TMPDIR/err"
              grep -q "640px" "$TMPDIR/theme"
              plymouth=$share/plymouth/themes/jylhis-$v/jylhis-$v.plymouth
              test -f "$(sed -n 's/^ScriptFile=//p' "$plymouth")"
              test -d "$(sed -n 's/^ImageDir=//p' "$plymouth")"
            done
            dircolors -b "$share/jylhis/shell/dircolors" > /dev/null 2> "$TMPDIR/err"
            quiet "$TMPDIR/err"
            STARSHIP_CONFIG=$share/jylhis/shell/starship.toml \
              starship prompt --status 1 > "$TMPDIR/prompt" 2> "$TMPDIR/err"
            quiet "$TMPDIR/err"
            grep -q "✗ 1" "$TMPDIR/prompt"
            touch $out
          '';
      # nix/palette.nix (what Nix consumers read) gives the same hexes as the JS reader.
      palette =
        let
          nixJson = builtins.toFile "palette-flat.json" (
            builtins.toJSON (import ./nix/palette-flat.nix { inherit lib; })
          );
        in
        runBun "palette" ''
          bash scripts/check-nix-palette.sh --nix-json ${nixJson}
        '';
      # One runner owns generation determinism and all validators; the script unit
      # tests are the same suites as `just test-guard`.
      validate = runBun "validate" ''
        bun scripts/validate.mjs
        bun test scripts/*.test.ts
      '';
    };
  };
})
