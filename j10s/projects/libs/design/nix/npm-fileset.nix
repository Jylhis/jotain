# The @jylhis/design npm package's file set — the single definition of the
# package's shipped files, mirroring package.json "files". Used by
# nix/npm-package.nix and by consumer node_modules FODs
# (platform/kit/node-modules.nix localDepFilesets), so consumer output hashes
# churn only when shipped files change, not on docs/scripts edits.
#
# Generated outputs (tokens.css, tokens-data.js, density.css — consumers
# import tokens.css via colors_and_type.css) are covered by passing
# nix/generated.nix's `generated` derivation alongside this fileset (see
# nix/npm-package.nix); this fileset carries the tracked sources only.
#
# Untracked generated files under these directories (nix/generated-files.nix,
# e.g. platforms/shadcn/tokens-*.css) are subtracted: a local `just generate`
# would otherwise put them in the set and make consumer FOD hashes differ
# between a dev checkout and a clean CI one.
{ lib }:
let
  generated = lib.fileset.unions (
    map (rel: lib.fileset.maybeMissing (../. + "/${rel}")) (import ./generated-files.nix)
  );
in
lib.fileset.difference (lib.fileset.unions [
  ../package.json
  ../styles.css
  ../tokens
  ../colors_and_type.css
  ../elements.css
  ../motion.css
  ../fonts.css
  ../fonts
  ../components
  ../icons
  # The shadcn/ui token theme (generated and tracked) and the Tailwind preset.
  ../platforms/shadcn
  # Starlight theme and head script for docs sites.
  ../platforms/starlight
]) generated
