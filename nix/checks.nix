# nix/checks.nix — Flake check derivations for the configuration.
#
# Application and configuration checks.
{
  pkgs,
  src,
  kit ? (import ./world.nix { }).kit,
  design ? (import ./world.nix { }).design,
  libs ? (import ./world.nix { }).libs,
  treefmtCheck,
  testEqualFiles,
}:
let
  inherit (pkgs) lib;
  inherit (lib) fileset;
  inherit (pkgs) git;

  # Narrowed check sources
  #
  # lib.fileset needs a real path, not the string-like flake `src', so
  # these are built from ../. (the same tree; inside a flake it is the
  # store copy, without .git or ignored files).
  #
  # `src' stays a parameter for options-doc.nix, whose `srcPrefix' strip
  # turns declaration paths into GitHub URLs; a fileset source would
  # break it.
  repoRoot = ../.;
  elIn = dir: fileset.fileFilter (f: lib.hasSuffix ".el" f.name) (repoRoot + dir);

  configFiles = fileset.unions [
    (repoRoot + "/early-init.el")
    (repoRoot + "/init.el")
    (elIn "/lisp")
  ];
  # elisp-lint and elisp-test also walk test/; elisp-compile does not.
  elispSrc = fileset.toSource {
    root = repoRoot;
    fileset = fileset.union configFiles (elIn "/test");
  };
  # elisp-test also needs etc/lang-eval/ and templates/ (read by
  # test/lang-eval-test.el). The checks that never load tests keep the
  # narrower elispSrc and its cache key.
  elispTestSrc = fileset.toSource {
    root = repoRoot;
    fileset = fileset.unions [
      configFiles
      (elIn "/test")
      # The allowlist of test/init-files-test.el.
      (fileset.maybeMissing (repoRoot + "/test/init-files-allow.eld"))
      (elIn "/etc/lang-eval")
      (repoRoot + "/templates")
    ];
  };
  nixSrc = fileset.toSource {
    root = repoRoot;
    # Not devenv's generated .devenv.flake.nix (platform/kit/source.nix).
    fileset =
      fileset.difference
        (fileset.intersection ((import (kit + "/source.nix")).cleanFileset lib repoRoot) (
          fileset.fileFilter (f: lib.hasSuffix ".nix" f.name) repoRoot
        ))
        (fileset.maybeMissing (repoRoot + "/vendor"));
  };

  # The inner emacsWithPackages result (`passthru.core'), not the outer
  # wrapper: the wrapper's INFOPATH pulls in emacsConfigInfo, so docs/@doc
  # edits would invalidate these checks. `core' moves only when the
  # package set does (the lisp/ scan reads package names only).
  elispEmacs = pkgs.emacsConfigPackages.core;

  testNixOSModuleEval = pkgs.callPackage (kit + "/testers/test-nixos-module-eval") {
    testAssertions = pkgs.callPackage (kit + "/testers/test-assertions") { };
  };

  evalHomeModuleWith =
    extra: name: emacsConfigConfig: assertions:
    testNixOSModuleEval (
      {
        name = "module-eval-${name}";
        class = "homeManager";
        specialArgs = { inherit pkgs; };
        modules = [
          ../module.nix
          # Home Manager's services.emacs, reduced to the options the module sets or renames.
          {
            options.services.emacs = {
              enable = lib.mkEnableOption "the Emacs daemon";
              package = lib.mkOption { type = lib.types.package; };
              socketActivation.enable = lib.mkEnableOption "socket activation";
              startWithUserSession = lib.mkOption { type = lib.types.anything; };
              extraOptions = lib.mkOption { type = lib.types.listOf lib.types.str; };
              client = {
                enable = lib.mkEnableOption "the client desktop file";
                arguments = lib.mkOption { type = lib.types.listOf lib.types.str; };
              };
            };
          }
          {
            services.emacsConfig = {
              enable = true;
            }
            // emacsConfigConfig;
          }
        ];
        inherit assertions;
      }
      // extra
    );

  evalHomeModule = evalHomeModuleWith { };

  # The text of the wrapped `emacs' script (nix/user-programs.nix), or null.
  emacsWrapperText =
    config:
    let
      scripts = lib.filter (p: lib.hasInfix "--init-directory" (p.text or "")) config.home.packages;
    in
    if scripts == [ ] then null else (lib.head scripts).text;
in
{
  packages-default = pkgs.emacsConfigPackages;
  packages-emacs = pkgs.emacsConfig;
  packages-info = pkgs.emacsConfigInfo;

  options-doc = import ./options-doc.nix { inherit pkgs src; };

  packages-doc = import ./packages-doc.nix { inherit pkgs src; };

  # Build-only (the output is not checked in). Heavy, so deploy-path
  # only: no other check builds it.
  emacs-api-doc = import ./emacs-api-doc.nix { inherit pkgs src; };

  # docs/configuration/package-reference.mdx is checked in so Mintlify
  # can serve it without Nix; it must match nix/packages-doc.nix byte
  # for byte.
  packages-doc-in-sync =
    let
      generated = import ./packages-doc.nix { inherit pkgs src; };
    in
    testEqualFiles {
      assertion = "packages-doc-in-sync";
      actual = repoRoot + "/docs/configuration/package-reference.mdx";
      expected = "${generated}/package-reference.mdx";
      postFailureMessage = ''
        docs/configuration/package-reference.mdx is out of sync with the ;;; @doc markers in lisp/init-*.el.
        Refresh it with: just docs-refresh-packages
      '';
    };

  # docs/reference/language-support.mdx must match a fresh render of
  # etc/lang-eval/my-lang-registry.el. Cheap: registry only.
  inherit ((import ./lang-eval.nix { inherit pkgs testEqualFiles; }))
    lang-eval-doc-in-sync
    lang-eval-matrix
    ;

  # config/eca/config.json and gptel's OpenRouter :models
  # (lisp/init-ai.el) are hand-kept copies of one list. The elisp side is
  # read with Emacs' reader, anchored on the OpenRouter form (not the
  # Claude or Ollama :models).
  eca-models-in-sync =
    let
      jsonModels =
        pkgs.runCommandLocal "eca-json-models"
          {
            nativeBuildInputs = [ pkgs.jq ];
            ecaConfig = repoRoot + "/config/eca/config.json";
          }
          ''
            jq -r '.providers.openrouter.models | keys[]' "$ecaConfig" | sort > $out
          '';
      elispModels =
        pkgs.runCommandLocal "eca-elisp-models"
          {
            nativeBuildInputs = [ elispEmacs ];
            initAi = repoRoot + "/lisp/init-ai.el";
          }
          ''
            cat > extract.el <<'EOF'
            ;;; extract.el --- read gptel :models -*- lexical-binding: t; -*-
            (with-temp-buffer
              (insert-file-contents (getenv "INIT_AI"))
              (goto-char (point-min))
              (re-search-forward "gptel-make-openai \"OpenRouter\"")
              (re-search-forward ":models[[:space:]]*'")
              (dolist (m (read (current-buffer)))
                (princ (format "%s\n" m))))
            EOF
            INIT_AI="$initAi" emacs -Q --batch -l extract.el | sort > $out
          '';
    in
    testEqualFiles {
      assertion = "eca-models-in-sync";
      actual = elispModels;
      expected = jsonModels;
      postFailureMessage = ''
        config/eca/config.json and lisp/init-ai.el disagree on the OpenRouter model list.
        They are hand-kept copies of one catalogue. Reconcile both.
        Actual is the gptel list in init-ai.el, expected is the eca config.json list.
      '';
    };

  module-eval = pkgs.linkFarm "check-module-eval" {
    default = evalHomeModule "default" { } (
      config: lib.optional (!(config.home.sessionVariables ? EDITOR)) "EDITOR is not set"
    );
    # The daemon is Home Manager's services.emacs; the module owns no unit of its own.
    daemon = evalHomeModule "daemon" { } (
      config:
      lib.optional (!config.services.emacs.enable) "services.emacs is not enabled"
      ++ lib.optional (
        config.systemd.user.services ? emacs-config
      ) "the module defines an emacs-config unit"
      ++ lib.optional (
        config.systemd.user.services.emacs.Service != { }
      ) "the default sets daemon environment"
    );
    daemon-environment =
      evalHomeModule "daemon-environment"
        {
          environmentFile = "/run/secrets/emacs-env";
          authSources = [ "/run/secrets/authinfo" ];
        }
        (
          config:
          let
            service = config.systemd.user.services.emacs.Service;
          in
          lib.optional (
            (service.EnvironmentFile or null) != "/run/secrets/emacs-env"
          ) "EnvironmentFile is not on the emacs unit"
          ++ lib.optional (
            !lib.elem "EMACS_CONFIG_AUTH_SOURCES=/run/secrets/authinfo" (service.Environment or [ ])
          ) "EMACS_CONFIG_AUTH_SOURCES is not on the emacs unit"
        );
    eca-mistral = evalHomeModule "eca-mistral" { eca.mistral.enable = true; } (
      config: lib.optional (!(config.xdg.configFile ? "eca/config.json")) "eca config.json is not written"
    );
    # marchyo.emacs and this module both configure services.emacs.
    marchyo-conflict = evalHomeModuleWith {
      specialArgs = {
        inherit pkgs;
        osConfig.marchyo.emacs.enable = true;
      };
      expectAssertion = "both configure";
    } "marchyo-conflict" { } (_: [ ]);
    # A pre-rename setting still works and lands on services.emacs.
    renamed-start = evalHomeModule "renamed-start" { startWithUserSession = "graphical"; } (
      config:
      lib.optional (
        config.services.emacs.startWithUserSession != "graphical"
      ) "startWithUserSession is not renamed to services.emacs"
    );
    # The wrapped emacs sets ASPELL_CONF only when the option is non-empty.
    spell-default = evalHomeModule "spell-default" { } (
      config:
      let
        text = emacsWrapperText config;
      in
      lib.optional (text == null) "no emacs wrapper script found"
      ++ lib.optional (text != null && lib.hasInfix "ASPELL_CONF" text) "the default sets ASPELL_CONF"
    );
    spell-dictionaries =
      evalHomeModule "spell-dictionaries" { spell.dictionaries = [ pkgs.aspellDicts.fi ]; }
        (
          config:
          let
            text = emacsWrapperText config;
          in
          lib.optional (
            text == null || !lib.hasInfix "ASPELL_CONF='dict-dir " text
          ) "spell.dictionaries does not reach ASPELL_CONF in the wrapper"
        );
  };

  # The dev shell has no Emacs, so emacsConfig is checked here: expected
  # binaries exist and run without touching paths outside the store.
  emacs-binaries =
    pkgs.runCommandLocal "check-emacs-binaries"
      {
        emacs = pkgs.emacsConfig;
      }
      ''
        set -euo pipefail
        for bin in emacs emacsclient etags; do
          test -x "$emacs/bin/$bin" || { echo "missing $bin"; exit 1; }
        done
        "$emacs/bin/emacs" --batch --version | grep -q "GNU Emacs"

        isolated_home="$(mktemp -d)"
        HOME="$isolated_home" "$emacs/bin/emacs" --batch \
          --no-init-file --no-site-file \
          --eval '(princ (format "user-init-file=%S\n" user-init-file))' \
          --eval '(princ (format "user-emacs-directory=%S\n" user-emacs-directory))' \
          > "$isolated_home/out" 2> "$isolated_home/err"
        host_leaks=$(grep -E "/home/|/Users/" \
          "$isolated_home/out" "$isolated_home/err" \
          | grep -v "$isolated_home" || true)
        if [ -n "$host_leaks" ]; then
          echo "FAIL: emacs touched a path outside the store:"
          echo "$host_leaks"
          exit 1
        fi
        if [ -e "$isolated_home/.emacs.d" ] || [ -e "$isolated_home/.emacs" ]; then
          echo "FAIL: emacs created config under HOME=$isolated_home"
          exit 1
        fi

        touch $out
      '';

  formatting = treefmtCheck;

  statix =
    pkgs.runCommandLocal "check-statix"
      {
        nativeBuildInputs = [ pkgs.statix ];
        src = nixSrc;
      }
      ''
        cd $src
        statix check .
        touch $out
      '';

  deadnix =
    pkgs.runCommandLocal "check-deadnix"
      {
        nativeBuildInputs = [ pkgs.deadnix ];
        src = nixSrc;
      }
      ''
        cd $src
        deadnix --fail .
        touch $out
      '';

  # Elisp syntax (balanced parens)
  #
  # The Emacs-based checks use `runCommand', not `runCommandLocal' (which
  # sets allowSubstitutes = false): substituting the cached result from
  # jylhis cachix beats rebuilding against a multi-hundred-MB Emacs
  # closure, so a PR touching neither lisp/ nor test/ never pulls Emacs.
  # They read no /proc, HOME, PATH or network, so remote builders are fine.
  elisp-lint =
    pkgs.runCommand "check-elisp-lint"
      {
        nativeBuildInputs = [ pkgs.emacsConfig ];
        src = elispSrc;
      }
      ''
        cd $src
        emacs -Q --batch --eval '
          (let ((files (append (list "early-init.el" "init.el")
                               (directory-files "lisp" t "\\.el$")
                               (directory-files "test" t "\\.el$")))
                (failed nil))
            ;; Guard against a narrowed fileset that silently lost
            ;; lisp/ or test/ and would pass over nothing.
            (when (< (length files) 30)
              (message "FAIL: only %d files found — narrowed source is wrong"
                       (length files))
              (kill-emacs 1))
            (dolist (f files)
              (condition-case err
                  (with-temp-buffer
                    (insert-file-contents f)
                    (emacs-lisp-mode)
                    (check-parens)
                    (message "OK: %s" (file-name-nondirectory f)))
                (error
                 (message "FAIL %s: %S" (file-name-nondirectory f) err)
                 (setq failed t))))
            (when failed (kill-emacs 1)))'
        touch $out
      '';

  # Regex scanner fidelity vs the Emacs reader
  #
  # nix/use-package.nix finds `(use-package NAME' by regex, so a
  # commented-out, quoted or string-embedded occurrence could be
  # miscounted (or a real form missed). Diff its output against the
  # use-package heads Emacs' reader finds in lisp/.
  scanner-fidelity =
    let
      usePackage = import ./use-package.nix { inherit lib; };
      scannerNames = lib.sort (a: b: a < b) (
        lib.unique (lib.concatMap (f: map (e: e.name) f.entries) (usePackage.scanDirectoryWithDoc ../lisp))
      );
      scannerList = pkgs.writeText "scanner-use-package-names" (
        lib.concatStringsSep "\n" scannerNames + "\n"
      );
      readerList =
        pkgs.runCommand "scanner-reader-names"
          {
            nativeBuildInputs = [ elispEmacs ];
            src = elispSrc;
            inherit scannerList;
          }
          ''
            # Stay in the writable build dir; $src is a read-only store path.
            cat > collect.el <<'EOF'
            ;;; collect.el --- reader-truth use-package heads -*- lexical-binding: t; -*-
            (require 'cl-lib)
            (let ((names '())
                  (dir (expand-file-name "lisp" (getenv "SRC"))))
              (cl-labels ((walk (form)
                            (when (consp form)
                              (when (and (eq (car form) 'use-package)
                                         (symbolp (car-safe (cdr form)))
                                         (cadr form)
                                         (not (memq :disabled form)))
                                (push (symbol-name (cadr form)) names))
                              ;; cdr-walk (not dolist): forms contain dotted
                              ;; pairs (alist entries like ("k" . cmd)).
                              (let ((tail form))
                                (while (consp tail)
                                  (walk (car tail))
                                  (setq tail (cdr tail)))))))
                (dolist (file (directory-files-recursively dir "\\.el\\'"))
                  (with-temp-buffer
                    (insert-file-contents file)
                    (goto-char (point-min))
                    (condition-case nil
                        (while t (walk (read (current-buffer))))
                      (end-of-file nil)))))
              (dolist (n (sort (delete-dups names) #'string<))
                (princ (format "%s\n" n))))
            EOF
            SRC="$src" emacs -Q --batch -l collect.el > $out
          '';
    in
    testEqualFiles {
      assertion = "scanner-fidelity";
      actual = scannerList;
      expected = readerList;
      postFailureMessage = ''
        nix/use-package.nix regex scanner disagrees with the Emacs reader on the use-package heads in lisp/.
        Actual is the scanner list, expected is the reader list.
        A commented-out, quoted, or string-embedded '(use-package X' is the usual cause.
        Reconcile the source or the scanner.
      '';
    };

  # legacyPackages.emacs-packages must cover every declared package with
  # a derivation. The expected set is recomputed from lisp/ +
  # nix-provided-packages.nix, so a broken resolver or dropped name
  # fails. Eval-only: never builds packages.
  emacs-packages-eval =
    let
      set = import ./emacs-package-set.nix { inherit pkgs design libs; };
      up = import ./use-package.nix { inherit lib; };
      scanned = up.scanDirectoryWithDoc ../lisp;
      docEntries = lib.filter (e: !e.ensureNil) (lib.concatMap (s: s.entries) scanned);
      expected = lib.unique ((map (e: e.name) docEntries) ++ (import ./nix-provided-packages.nix)) ++ [
        "treesit-grammars"
      ];
      missing = lib.filter (n: !(set.byName ? ${n})) expected;
      nonDrv = lib.filter (n: !lib.isDerivation set.byName.${n}) (
        lib.filter (n: set.byName ? ${n}) expected
      );
    in
    pkgs.runCommandLocal "check-emacs-packages-eval"
      {
        inherit missing nonDrv;
        count = toString (
          builtins.length (lib.filter (n: n != "recurseForDerivations") (builtins.attrNames set.byName))
        );
      }
      ''
        test -z "$missing" || { echo "missing from legacyPackages.emacs-packages:"; echo "$missing"; exit 1; }
        test -z "$nonDrv" || { echo "not derivations:"; echo "$nonDrv"; exit 1; }
        # Floor against scanner rot (mirrors elisp-lint's file-count guard).
        test "$count" -ge 100 || { echo "only $count packages — the scan or resolver is broken"; exit 1; }
        touch $out
      '';

  # Elisp byte-compilation (warnings as errors). Same derivation as
  # module.nix' `compiledConfig' (see nix/config-compiled.nix); a
  # non-empty check output is fine.
  elisp-compile = import ./config-compiled.nix {
    inherit pkgs;
    emacs = elispEmacs;
  };

  # ERT suite. Sandbox-safe: no devenv binary or network. git is on
  # PATH for the tests that build throwaway VC projects (repo-review),
  # mergiraf for the solving test of vc-mergiraf-test.el.
  elisp-test =
    let
      report =
        pkgs.runCommand "check-elisp-test-report"
          {
            nativeBuildInputs = [
              elispEmacs
              git
              pkgs.mergiraf
            ];
            src = elispTestSrc;
            ertJunit = pkgs.emacsPackages.ert-junit;
          }
          ''
            mkdir -p $out
            cd $src
            status=0
            emacs --batch -L lisp -L test \
              -L "$(echo $ertJunit/share/emacs/site-lisp/elpa/ert-junit-*)" \
              --eval '(dolist (f (directory-files "test" t "\\.el$")) (load f nil t))' \
              -l ert -l ert-junit -f ert-junit-run-tests-batch-and-exit "$out/junit.xml" \
              >$out/output.log 2>&1 || status=$?
            cat $out/output.log
            echo $status > $out/exit-code
          '';
    in
    pkgs.runCommand "check-elisp-test"
      {
        inherit report;
        nativeBuildInputs = [ pkgs.gnugrep ];
        passthru = { inherit report; };
      }
      ''
        cat $report/output.log
        [ "$(cat $report/exit-code)" = 0 ] || { echo "ERT failed" >&2; exit 1; }
        if grep -lE '<(failure|error)[ />]' $report/*.xml; then
          echo "a JUnit file records a failure" >&2
          exit 1
        fi
        touch $out
      '';

  # Full-startup smoke test
  #
  # The only gate that evaluates every use-package :config block (e.g. a
  # stale ELPA package shadowing a built-in), against elisp-compile's
  # closure:
  #   • `emacs --batch' loads no init, so load early-init.el and init.el
  #     explicitly (no -q: site activation puts packages on load-path),
  #     and run `package-activate-all' between them as the daemon does;
  #   • user-emacs-directory and HOME point at a writable copy, since
  #     the config writes under var/;
  #   • `use-package-always-ensure nil' after early-init.el, so no
  #     :ensure triggers `package-install' (no network in the sandbox).
  # use-package demotes a failing :config to an "Error (use-package)"
  # warning, so a clean exit is not enough: fail on that marker and on
  # the autoload-failure signature. Benign `Warning (emacs)' lines are
  # not matched.
  config-startup =
    pkgs.runCommand "check-config-startup"
      {
        nativeBuildInputs = [ elispEmacs ];
        src = elispSrc;
      }
      ''
        set -euo pipefail
        workdir="$(mktemp -d)"
        cp -rL "$src"/. "$workdir"/
        chmod -R u+w "$workdir"
        export HOME="$workdir"

        emacs --batch \
          --eval "(setq user-emacs-directory (file-name-as-directory \"$workdir\"))" \
          -l "$workdir/early-init.el" \
          --eval '(package-activate-all)' \
          --eval '(setq use-package-always-ensure nil)' \
          -l "$workdir/init.el" \
          --eval '(message "emacs-config: config startup complete")' \
          > "$workdir/startup.log" 2>&1

        cat "$workdir/startup.log"

        if grep -qE "Error \(use-package\)|failed to define function" "$workdir/startup.log"; then
          echo "FAIL: a use-package :config block errored during startup" >&2
          echo "(commonly a stale ELPA package shadowing an Emacs built-in)" >&2
          exit 1
        fi
        if grep -qF "Error loading autoloads" "$workdir/startup.log"; then
          echo "FAIL: a package autoload file errored during activation" >&2
          exit 1
        fi
        if ! grep -qF "emacs-config: config startup complete" "$workdir/startup.log"; then
          echo "FAIL: startup aborted before loading the whole config" >&2
          exit 1
        fi
        touch $out
      '';

  # Each tree-sitter mode's font-lock rules must compile against the
  # bundled grammar. On a mismatch Emacs only warns
  # (`treesit-font-lock-rules-mismatch') and disables the feature, so
  # the check fails on any disabled setting or that warning.
  treesit-font-lock =
    let
      modes = {
        kotlin-ts-mode = {
          language = "kotlin";
          file = "Sample.kt";
          text = ''
            val NAME: String? = null
            fun f(x: Int) = "x=$x, y=''${x + 1}"
          '';
        };
      };
      fixtures = lib.mapAttrsToList (mode: m: {
        inherit mode;
        inherit (m) language;
        file = pkgs.writeText m.file m.text;
        name = m.file;
      }) modes;
      probe = f: ''
        cp ${f.file} "$workdir/${f.name}"
        emacs --batch \
          --eval '(require (quote treesit))' \
          --eval '(package-activate-all)' \
          --eval '(require (quote ${f.mode}))' \
          --eval '(unless (treesit-ready-p (quote ${f.language}))
                    (error "No ${f.language} grammar"))' \
          --eval "(find-file \"$workdir/${f.name}\")" \
          --eval '(${f.mode})' \
          --eval '(font-lock-ensure)' \
          --eval '(dolist (s treesit-font-lock-settings)
                    (unless (nth 1 s)
                      (message "DISABLED %s %s" major-mode (nth 2 s))))' \
          --eval '(with-current-buffer (get-buffer-create "*Warnings*")
                    (message "%s" (buffer-string)))' \
          --eval '(message "probe complete")' \
          > "$workdir/${f.mode}.log" 2>&1
        cat "$workdir/${f.mode}.log"
        if grep -qE "DISABLED|treesit-font-lock-rules-mismatch" "$workdir/${f.mode}.log"; then
          echo "FAIL: ${f.mode} font-lock rules do not match the bundled grammar" >&2
          exit 1
        fi
        grep -qF "probe complete" "$workdir/${f.mode}.log" || {
          echo "FAIL: the ${f.mode} probe aborted" >&2
          exit 1
        }
      '';
    in
    pkgs.runCommand "check-treesit-font-lock" { nativeBuildInputs = [ elispEmacs ]; } ''
      set -euo pipefail
      workdir="$(mktemp -d)"
      export HOME="$workdir"
      ${lib.concatMapStrings probe fixtures}
      touch $out
    '';
}
