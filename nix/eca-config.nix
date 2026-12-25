# nix/eca-config.nix — generator for the eca server config file
# (~/.config/eca/config.json, consumed by the eca-emacs client in
# lisp/init-ai.el).
#
# Home Manager only: the server reads the per-user
# $XDG_CONFIG_HOME/eca/config.json. config/eca/config.json supplies the
# OpenRouter provider (also what `eca-models-in-sync' diffs against gptel)
# and the Mistral provider, each opt-in; the user's freeform `settings'
# deep-merge over them.
{ lib, pkgs }:
let
  jsonFormat = pkgs.formats.json { };

  # Only `providers' is taken; the top-level `_comment' is dropped.
  inherit (builtins.fromJSON (builtins.readFile ../config/eca/config.json)) providers;
in
{
  # `services.emacsConfig.eca.settings': a freeform JSON tree.
  settingsType = jsonFormat.type;

  # `settings' wins over the shipped providers, so users can extend the
  # catalogue or override it.
  mkConfigFile =
    {
      includeOpenRouter ? true,
      includeMistral ? false,
      settings ? { },
    }:
    let
      selected = lib.optional includeOpenRouter "openrouter" ++ lib.optional includeMistral "mistral";
      shipped = lib.optionalAttrs (selected != [ ]) {
        providers = lib.getAttrs selected providers;
      };
    in
    jsonFormat.generate "eca-config.json" (lib.recursiveUpdate shipped settings);
}
