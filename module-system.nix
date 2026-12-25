# module-system.nix — NixOS module for the configured Emacs.
#
# Applies the overlay and adds the configured Emacs to environment.systemPackages.
# For a per-user daemon, use the Home Manager module (module.nix).
#
# Usage in NixOS:
#
#   imports = [ emacs-config.nixosModules.default ];
#   services.emacsConfig.enable = true;
#
# services.emacsConfig.users.<user> builds the programs of one user (the wrapped
# `emacs`, EDITOR and VISUAL, `emacsctl`, the dictionaries) and installs them in
# that user's profile. The Home Manager module (module.nix) of the user then writes the
# config files and the daemon unit, and takes the programs from here
# (osConfig.services.emacsConfig.users.<user>.built).
args@{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.services.emacsConfig;
  system = config;
  emacsConfigOverlay = args.emacsConfigOverlay or (import ./overlay.nix);
  # A host whose pkgs already carry the overlay (the j10s hosts) skips a
  # second nixpkgs fixpoint.
  pkgsWithOverlay = if pkgs ? emacsConfigPackages then pkgs else pkgs.extend emacsConfigOverlay;
  sharedOptions = import ./nix/module-options.nix { inherit lib; };
  selectedPackage = if cfg.package != null then cfg.package else pkgsWithOverlay.emacsConfigPackages;

  # Shared runtime binaries plus the opt-in tools (mirrors module.nix).
  runtimeDeps =
    import ./nix/runtime-deps.nix { inherit pkgs pkgsWithOverlay; }
    ++ lib.optional cfg.devenv.enable pkgs.devenv
    ++ lib.optional cfg.sonarlint.enable pkgs.sonarlint-ls
    ++ lib.optional cfg.dockerfileLsp.enable pkgs.dockerfile-language-server
    ++ lib.optional cfg.onePassword.enable pkgs._1password-cli
    ++ lib.optional cfg.sops.enable pkgs.sops
    ++ lib.optional cfg.claudeCode.enable pkgs.claude-code;

  wrappedPackage = import ./nix/wrap-runtime-deps.nix {
    inherit pkgs runtimeDeps;
    package = selectedPackage;
    spellDictionaries = cfg.spell.dictionaries;
  };

  userModule =
    { name, config, ... }:
    let
      home = system.users.users.${name}.home;
    in
    {
      options = {
        enable = lib.mkEnableOption "the Emacs programs of this user in their profile";

        package = sharedOptions.package // {
          defaultText = lib.literalExpression "config.services.emacsConfig.package or the full distribution";
          description = "Custom Emacs package for this user.";
        };

        inherit (sharedOptions)
          nativeCompile
          sonarlint
          dockerfileLsp
          onePassword
          sops
          claudeCode
          spell
          ;

        devenv.enable = lib.mkEnableOption "the devenv CLI on the wrapper PATH, for the native environment loader of this user's Emacs (projects/libs/devenv-el)";

        initDirectory = lib.mkOption {
          type = lib.types.str;
          default = "${home}/.config/emacs";
          defaultText = lib.literalExpression ''"<home>/.config/emacs"'';
          description = "Where Home Manager deploys the config; the wrapped emacs pins --init-directory here.";
        };

        built = lib.mkOption {
          type = lib.types.raw;
          readOnly = true;
          internal = true;
          description = "The programs (nix/user-programs.nix), read by the Home Manager module.";
          default = import ./nix/user-programs.nix {
            inherit pkgs pkgsWithOverlay;
            inherit (config) initDirectory;
            package = if config.package != null then config.package else selectedPackage;
            nativeCompile = config.nativeCompile.enable;
            spellDictionaries = config.spell.dictionaries;
            tools = {
              devenv = config.devenv.enable;
              sonarlint = config.sonarlint.enable;
              dockerfileLsp = config.dockerfileLsp.enable;
              onePassword = config.onePassword.enable;
              sops = config.sops.enable;
              claudeCode = config.claudeCode.enable;
            };
          };
        };
      };
    };

  enabledUsers = lib.filterAttrs (_: u: u.enable) cfg.users;

  # EDITOR: terminal emacsclient.
  editorScript = import ./nix/editor-script.nix {
    inherit pkgs;
    package = wrappedPackage;
  };

  # VISUAL: GUI emacsclient frame.
  visualScript = pkgs.writeShellScriptBin "emacs-config-visual" ''
    exec ${lib.getBin wrappedPackage}/bin/emacsclient \
      --create-frame \
      --alternate-editor=${lib.getBin wrappedPackage}/bin/emacs \
      -- \
      "$@"
  '';
in
{
  options.services.emacsConfig = {
    enable = lib.mkEnableOption "the Emacs configuration";

    users = lib.mkOption {
      type = lib.types.attrsOf (lib.types.submodule userModule);
      default = { };
      # Out of the generated reference: the Info manual is part of the Emacs
      # package, so documenting the options here would change its store path.
      visible = false;
      description = ''
        The Emacs programs by user, installed in the user's profile
        (`users.users.<user>.packages`). Independent of `services.emacsConfig.enable`,
        which installs one Emacs for every user.
      '';
    };

    defaultEditor = sharedOptions.defaultEditor // {
      description = ''
        Whether to set {env}`EDITOR` and {env}`VISUAL` system-wide to the
        {command}`emacs-config-editor` and {command}`emacs-config-visual`
        scripts of the system Emacs. They run {command}`emacsclient`, and
        fall back to a standalone Emacs when no daemon runs.
      '';
    };

    devenv.enable = lib.mkEnableOption ''
      the {command}`devenv` CLI on the wrapper PATH of the system Emacs, for
      the native environment loader (`devenv-env-global-mode`,
      projects/libs/devenv-el). Opt-in because exec-path-from-shell normally finds
      the user's own devenv, and `pkgs.devenv` bundles its own nix, which
      can version-skew against per-project devenv installs
    '';

    inherit (sharedOptions)
      package
      sonarlint
      dockerfileLsp
      onePassword
      sops
      claudeCode
      spell
      ;
  };

  config = lib.mkMerge [
    {
      users.users = lib.mapAttrs (_: u: {
        packages = [
          u.built.package
          u.built.editorScript
          u.built.visualScript
          u.built.emacsctlScript
          # hiPrio so the wrapped `emacs` shadows the unwrapped binary that ships
          # inside the package.
          (lib.hiPrio u.built.emacsWrapper)
        ]
        ++ u.spell.dictionaries;
      }) enabledUsers;
    }
    (lib.mkIf cfg.enable {
      nixpkgs.overlays = [ emacsConfigOverlay ];
      environment.systemPackages = [
        wrappedPackage
        editorScript
        visualScript
        pkgsWithOverlay.eca
      ]
      # jinx dictionaries; the wrapper's ASPELL_CONF is what jinx reads.
      ++ cfg.spell.dictionaries;
      # Colour-emoji fallback for lisp/init-ui.el's fontsets, BlexMono (the
      # default face and nerd-icons font, as in module.nix), and the design
      # system's families (Fira Sans is the variable-pitch face).
      fonts.packages = [
        pkgs.noto-fonts-color-emoji
        pkgs.nerd-fonts.blex-mono
        pkgs.jost
        pkgs.fira-sans
        pkgs.ibm-plex
      ];
      environment.variables = lib.mkIf cfg.defaultEditor {
        EDITOR = lib.mkOverride 900 "${lib.getBin editorScript}/bin/emacs-config-editor";
        VISUAL = lib.mkOverride 900 "${lib.getBin visualScript}/bin/emacs-config-visual";
      };
    })
  ];
}
