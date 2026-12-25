# The design-system files a static site serves: the stylesheets and the
# self-hosted fonts, taken from the npm package derivation (tracked sources +
# generated tokens.css/density.css). With components = true it adds styles.css
# and the component sheet it imports. A site that deploys without Nix
# keeps a tracked copy of this output and a check that diffs the two.
# Never import projects/libs/design/default.nix here: it cycles through nix/inputs.nix.
{
  pkgs,
  components ? false,
  shadcn ? false,
}:
let
  design = pkgs.callPackage ./npm-package.nix { };
  sheets = [
    "tokens.css"
    "density.css"
    "colors_and_type.css"
    "elements.css"
    "motion.css"
    "fonts.css"
  ]
  ++ pkgs.lib.optionals components [
    "styles.css"
    "components/components.css"
  ]
  ++ pkgs.lib.optional shadcn "platforms/shadcn/tokens.css";
in
pkgs.runCommandLocal "jylhis-web-assets" { inherit design; } ''
  mkdir -p "$out/fonts"
  for f in ${pkgs.lib.escapeShellArgs sheets}; do
    mkdir -p "$out/$(dirname "$f")"
    cp "$design/$f" "$out/$f"
  done
  # The self-hosted woff2 slices, plus the OFL texts fonts.css points at.
  cp "$design"/fonts/*.woff2 "$design"/fonts/LICENSE-*.txt "$out/fonts/"
  chmod -R u+w "$out"
''
