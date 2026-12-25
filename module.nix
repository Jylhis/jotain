# module.nix: Home Manager module for the configured Emacs. The daemon is
# home-manager's services.emacs (unit emacs.service) running the wrapped Emacs;
# this module adds the config deployment, the wrapper PATH tools and the daemon
# environment. Set socketActivation, client and extraOptions under services.emacs.
#
#   imports = [ /path/to/projects/distros/emacs/module.nix ];
#
#   services.emacsConfig = {
#     enable = true;
#     eca.openrouter.enable = true;   # eca OpenRouter provider (config.json)
#     eca.mistral.enable = true;      # eca Mistral provider (config.json)
#     environmentFile = "/run/secrets/emacs-config-env";  # OPENROUTER_API_KEY=… etc.
#   };
args@{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.services.emacsConfig;
  emacsConfigOverlay = args.emacsConfigOverlay or (import ./overlay.nix);
  # A host whose pkgs already carry the overlay (the j10s hosts) skips a
  # second nixpkgs fixpoint.
  pkgsWithOverlay = if pkgs ? emacsConfigPackages then pkgs else pkgs.extend emacsConfigOverlay;
  # With services.emacsConfig.users.<user> on in NixOS (module-system.nix) the system
  # builds the programs and installs them; this module takes them from there.
  osConfig = args.osConfig or { };
  system = osConfig.services.emacsConfig.users.${config.home.username} or { enable = false; };
  selectedPackage =
    if system.enable then
      system.built.package
    else if cfg.package != null then
      cfg.package
    else
      pkgsWithOverlay.emacsConfigPackages;
  inherit (pkgs.stdenv.hostPlatform) isLinux;

  # Where xdg.configFile installs the config. --init-directory is pinned
  # here so a stray ~/.emacs.d/ is never picked up.
  initDirectory = "${config.xdg.configHome}/emacs";

  # Generator for ~/.config/eca/config.json (see nix/eca-config.nix).
  ecaConfig = import ./nix/eca-config.nix { inherit lib pkgs; };
  sharedOptions = import ./nix/module-options.nix { inherit lib; };

  # Colour-emoji fallback for the `emoji' / `symbol' fontsets
  # (lisp/init-ui.el).
  emojiFontPackages = lib.optional isLinux pkgs.noto-fonts-color-emoji;

  # Nerd Font glyphs for the icon stack. BlexMono is the first entry in
  # `my-font-preferences' (lisp/init-ui.el); keep the two in step.
  # Fira Sans is the variable-pitch (body) face of the design system; Jost and
  # IBM Plex Mono are its display and mono faces.
  iconFontPackages = [
    pkgs.nerd-fonts.blex-mono
    pkgs.jost
    pkgs.fira-sans
    pkgs.ibm-plex
  ];

  built =
    if system.enable then
      system.built
    else
      import ./nix/user-programs.nix {
        inherit pkgs pkgsWithOverlay initDirectory;
        package = selectedPackage;
        nativeCompile = cfg.nativeCompile.enable;
        spellDictionaries = cfg.spell.dictionaries;
        tools = {
          devenv = cfg.devenv.enable;
          sonarlint = cfg.sonarlint.enable;
          dockerfileLsp = cfg.dockerfileLsp.enable;
          onePassword = cfg.onePassword.enable;
          sops = cfg.sops.enable;
          claudeCode = cfg.claudeCode.enable;
        };
      };
  inherit (built)
    compiledConfig
    emacsWrapper
    daemonPackage
    editorScript
    visualScript
    emacsctlScript
    ;

  # Aliases after https://rahuljuliato.com/posts/launching-emacs-terminal :
  # `emd` foreground daemon, `em` terminal client, `emg` GUI client.
  shellAliasMap = {
    "${cfg.shellAliases.prefix}emd" = "${emacsWrapper}/bin/emacs --fg-daemon";
    "${cfg.shellAliases.prefix}em" = "${lib.getBin editorScript}/bin/emacs-config-editor";
    "${cfg.shellAliases.prefix}emg" = "${lib.getBin visualScript}/bin/emacs-config-visual";
  };
in
{
  imports =
    let
      rename =
        option:
        lib.mkRenamedOptionModule
          (
            [
              "services"
              "emacsConfig"
            ]
            ++ option
          )
          (
            [
              "services"
              "emacs"
            ]
            ++ option
          );
    in
    map rename [
      [
        "socketActivation"
        "enable"
      ]
      [ "startWithUserSession" ]
      [ "extraOptions" ]
      [
        "client"
        "enable"
      ]
      [
        "client"
        "arguments"
      ]
    ];

  options.services.emacsConfig = {
    enable = lib.mkEnableOption "the Emacs daemon";

    inherit (sharedOptions)
      package
      nativeCompile
      defaultEditor
      sonarlint
      devenv
      dockerfileLsp
      onePassword
      sops
      claudeCode
      spell
      ;

    environmentFile = lib.mkOption {
      type = lib.types.nullOr lib.types.path;
      default = null;
      example = "/run/secrets/emacs-config-env";
      description = ''
        Path to a {manpage}`systemd.exec(5)`-style environment file
        (`VAR=value` lines) loaded into the daemon's environment
        and inherited by every subprocess Emacs spawns. Use it for
        credentials read from the environment, such as gptel's
        {env}`MISTRAL_API_KEY` / {env}`OPENROUTER_API_KEY` /
        {env}`ANTHROPIC_API_KEY` / {env}`GEMINI_API_KEY` (lisp/init-ai.el) and the {command}`eca`
        server's provider keys. Point it at a runtime secret path
        (sops-nix, agenix, …); it is read at daemon start and never
        copied into the Nix store. It becomes the service's
        {var}`EnvironmentFile`. For auth-source alternatives see
        {option}`services.emacsConfig.onePassword.enable` and
        {option}`services.emacsConfig.authSources`.
      '';
    };

    authSources = lib.mkOption {
      type = with lib.types; listOf str;
      default = [ ];
      example = [ "/run/secrets/authinfo" ];
      description = ''
        Extra authinfo/netrc file paths prepended to Emacs's
        {var}`auth-sources`, ahead of {file}`~/.authinfo(.gpg)`. Point them
        at runtime secret files (sops-nix, agenix, …); only the *paths*
        reach the daemon, via the {env}`EMACS_CONFIG_AUTH_SOURCES` variable read
        by lisp/init-systems.el. auth-source consumers (gptel,
        {command}`forge`, smtpmail, circe) then resolve credentials from
        them; the {command}`eca` server, which reads only its environment,
        gets its provider keys exported from auth-source before each
        session (see {file}`lisp/init-ai.el`).
      '';
    };

    eca = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = cfg.eca.openrouter.enable || cfg.eca.mistral.enable || cfg.eca.settings != { };
        defaultText = lib.literalExpression "eca.openrouter.enable || eca.mistral.enable || eca.settings != { }";
        example = true;
        description = ''
          Whether to install {file}`~/.config/eca/config.json` for the
          {command}`eca` server (the AI pair-programming backend in
          lisp/init-ai.el). Enabled automatically when
          {option}`services.emacsConfig.eca.openrouter.enable` or
          {option}`services.emacsConfig.eca.mistral.enable` is set, or
          {option}`services.emacsConfig.eca.settings` is non-empty.
        '';
      };

      openrouter.enable = lib.mkEnableOption ''
        the default OpenRouter provider in the generated {command}`eca`
        config. The provider and model catalogue come from
        {file}`config/eca/config.json` (kept in sync with gptel's models in
        lisp/init-ai.el); the API key is read at runtime from
        {env}`OPENROUTER_API_KEY` via eca's `''${env:…}` interpolation, so
        no secret reaches the Nix store. Supply it through
        {option}`services.emacsConfig.environmentFile`. gptel defaults to
        Mistral regardless of this option
      '';

      mistral.enable = lib.mkEnableOption ''
        the Mistral provider in the generated {command}`eca` config, from
        {file}`config/eca/config.json`; the API key is read at runtime from
        {env}`MISTRAL_API_KEY`. It does not set eca's default model
      '';

      settings = lib.mkOption {
        type = ecaConfig.settingsType;
        default = { };
        example = lib.literalExpression ''
          {
            providers.anthropic = {
              api = "anthropic";
              key = "''${env:ANTHROPIC_API_KEY}";
              models."claude-sonnet-4.6" = { };
            };
          }
        '';
        description = ''
          Freeform {command}`eca` configuration, rendered to
          {file}`~/.config/eca/config.json` and deep-merged over the enabled
          shipped providers (these values win). Any eca key is expressible
          (`providers`, `models`, `rules`, `mcpServers`, `behavior`, …). Use
          eca's `''${env:VAR}` syntax for secrets, supplied through
          {option}`services.emacsConfig.environmentFile`, so none reach the Nix
          store.
        '';
      };
    };

    shellAliases = {
      enable = lib.mkEnableOption "shell aliases for the daemon and clients";

      prefix = lib.mkOption {
        type = lib.types.str;
        default = "";
        example = "j";
        description = ''
          Optional prefix to namespace the {command}`emd` / {command}`em` /
          {command}`emg` aliases (e.g. set to `"j"` to get {command}`jemd`,
          {command}`jem`, {command}`jemg`).
        '';
      };
    };

  };

  config = lib.mkIf cfg.enable {
    assertions = [
      {
        assertion = !((osConfig.marchyo or { }).emacs.enable or false);
        message = ''
          services.emacsConfig.enable and marchyo.emacs.enable both configure
          home-manager's services.emacs. One emacs.service would run this
          configuration without marchyo's elisp (marchyo-windmove and
          marchyo-hypr-events). Enable only one of them.
        '';
      }
    ];

    services.emacs = {
      enable = true;
      package = lib.mkDefault daemonPackage;
    };

    home.sessionVariables = lib.mkIf cfg.defaultEditor {
      EDITOR = "${lib.getBin editorScript}/bin/emacs-config-editor";
      VISUAL = "${lib.getBin visualScript}/bin/emacs-config-visual";
    };

    programs = {

      bash.shellAliases = lib.mkIf cfg.shellAliases.enable shellAliasMap;
      zsh.shellAliases = lib.mkIf cfg.shellAliases.enable shellAliasMap;
      fish.shellAliases = lib.mkIf cfg.shellAliases.enable shellAliasMap;
    };
    fonts.fontconfig.enable = lib.mkIf isLinux true;

    # The programs come from the system where services.emacsConfig.users.<user> is on.
    home.packages =
      lib.optionals (!system.enable) (
        [
          selectedPackage
          editorScript
          visualScript
          emacsctlScript
          # hiPrio so the wrapped `emacs` shadows the unwrapped binary
          # that ships inside the selected package.
          (lib.hiPrio emacsWrapper)
        ]
        ++ cfg.spell.dictionaries
      )
      ++ emojiFontPackages
      ++ iconFontPackages;

    # Entry files and lisp/ come from compiledConfig: an .eln is named
    # after a hash of its source path, so sources from any other store path
    # (e.g. ./init.el) would always miss. templates/ is for `tempel-path'
    # (lisp/init-snippets.el).
    xdg.configFile = {
      "emacs/early-init.el".source = "${compiledConfig}/early-init.el";
      "emacs/early-init.elc".source = "${compiledConfig}/early-init.elc";
      "emacs/init.el".source = "${compiledConfig}/init.el";
      "emacs/init.elc".source = "${compiledConfig}/init.elc";
      "emacs/lisp".source = "${compiledConfig}/lisp";
      "emacs/templates".source = ./templates;
    }
    // lib.optionalAttrs cfg.eca.enable {
      # ${env:…} references resolve at runtime from the daemon environment
      # (environmentFile), so no secret is written to the store.
      "eca/config.json".source = ecaConfig.mkConfigFile {
        includeOpenRouter = cfg.eca.openrouter.enable;
        includeMistral = cfg.eca.mistral.enable;
        inherit (cfg.eca) settings;
      };
    };

    # The unit is home-manager's services.emacs; this module adds its environment.
    systemd.user.services.emacs.Service =
      lib.optionalAttrs (cfg.environmentFile != null) {
        EnvironmentFile = cfg.environmentFile;
      }
      // lib.optionalAttrs (cfg.authSources != [ ]) {
        Environment = [ "EMACS_CONFIG_AUTH_SOURCES=${lib.concatStringsSep ":" cfg.authSources}" ];
      };
  };
}
