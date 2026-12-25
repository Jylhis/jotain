# Jylhis design system — Ghostty wrapped with Jylhis themes.
#
# Creates a wrapped Ghostty binary whose resources directory holds the Jylhis
# themes next to the built-in ones. Use `theme = jylhis-light` or
# `theme = jylhis-dark` in your Ghostty config.
#
# Usage:
#   nix-build -E 'with import <nixpkgs> {}; callPackage ./nix/ghostty.nix {}'
#
# Or in a NixOS/home-manager config:
#   environment.systemPackages = [
#     (pkgs.callPackage /path/to/design/nix/ghostty.nix {})
#   ];

{
  lib,
  callPackage,
  runCommand,
  ghostty,
  symlinkJoin,
  makeWrapper,
}:

let
  # The theme files are generated outputs (untracked) — read them from the
  # `generated` derivation, never from the source tree.
  generated = callPackage ./generated.nix { };

  themeFiles = runCommand "jylhis-ghostty-themes" { } ''
    mkdir -p "$out/share/ghostty/themes"
    install -m 0644 "${generated}/platforms/ghostty/jylhis-light" \
      "$out/share/ghostty/themes/jylhis-light"
    install -m 0644 "${generated}/platforms/ghostty/jylhis-dark" \
      "$out/share/ghostty/themes/jylhis-dark"
    install -m 0644 "${generated}/platforms/ghostty/jylhis-light-contrast" \
      "$out/share/ghostty/themes/jylhis-light-contrast"
    install -m 0644 "${generated}/platforms/ghostty/jylhis-dark-contrast" \
      "$out/share/ghostty/themes/jylhis-dark-contrast"
  '';
in
symlinkJoin {
  name = "ghostty-jylhis-${ghostty.version or "unknown"}";
  paths = [
    ghostty
    themeFiles
  ];
  nativeBuildInputs = [ makeWrapper ];
  postBuild = ''
    # Ghostty reads themes from $XDG_CONFIG_HOME/ghostty/themes and then from
    # <resources dir>/themes, never from XDG_DATA_DIRS. The joined share/ghostty
    # holds both theme sets.
    wrapProgram $out/bin/ghostty \
      --set GHOSTTY_RESOURCES_DIR "$out/share/ghostty"

    # The D-Bus and systemd files name the unwrapped binary by store path, and the
    # desktop entry runs `ghostty` from PATH. Copy them with the wrapper's path in
    # place so every entry point runs the wrapper.
    for f in \
      share/dbus-1/services/com.mitchellh.ghostty.service \
      share/systemd/user/app-com.mitchellh.ghostty.service \
      share/applications/com.mitchellh.ghostty.desktop \
      share/kio/servicemenus/com.mitchellh.ghostty.desktop; do
      if [ -e "$out/$f" ]; then
        orig="$(readlink -f "$out/$f")"
        rm "$out/$f"
        substitute "$orig" "$out/$f" \
          --replace-quiet "${ghostty}" "$out" \
          --replace-quiet "Exec=ghostty" "Exec=$out/bin/ghostty"
      fi
    done
    status=0
    grep -RlF "${ghostty}" "$out/share" || status=$?
    if [ "$status" -ne 1 ]; then
      echo "a file under share still names the unwrapped ghostty, or grep failed" >&2
      exit 1
    fi
    if grep -REq '^(Try)?Exec=ghostty' "$out/share/applications" "$out/share/kio"; then
      echo "a desktop entry still runs ghostty from PATH" >&2
      exit 1
    fi
  '';

  meta = {
    description = "Ghostty terminal with Jylhis themes (light + dark)";
    homepage = "https://github.com/jylhis/design";
    license = lib.licenses.mit;
    mainProgram = "ghostty";
  };
}
