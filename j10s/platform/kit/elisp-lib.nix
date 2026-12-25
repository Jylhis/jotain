# Builder for an in-tree Emacs Lisp package (projects/libs/<name>, stack "elisp").
#
#   { lib, emacsPackages, j10s ? null }:
#   import ../../../platform/kit/elisp-lib.nix { inherit lib emacsPackages j10s; } {
#     pname = "magit-land";
#     src = ./.;
#     project = import ./project.nix;
#     packageRequires = epkgs: [ epkgs.magit ];
#   }
#
# The same package.nix is called from two places. The kernel calls it with
# `pkgs.callPackage`, where `j10s` is present and the ERT suite becomes
# `passthru.tests.test`. The Emacs distribution calls it inside its package scope
# with `emacsPackages = efinal` and no `j10s`; an export of the distribution has
# no kit testers, so the tests are left out there.
#
# Layout the builder expects: `*.el` at the project root (the package) and
# `test/*-test.el` (ERT, loaded with `-L . -L test`).
{
  lib,
  emacsPackages,
  j10s ? null,
}:
{
  pname,
  project,
  src,
  packageRequires ? (_: [ ]),
  testRequires ? (_: [ ]),
  testDeps ? [ ],
}:
let
  elisp = lib.fileset.fileFilter (f: f.hasExt "el") src;
  testDir = src + "/test";
  devEmacs = emacsPackages.emacsWithPackages (
    epkgs:
    [
      epkgs.ert-junit
      epkgs.package-lint
    ]
    ++ packageRequires epkgs
    ++ testRequires epkgs
  );
in
emacsPackages.melpaBuild {
  inherit pname;
  inherit (project.meta) version;

  src = lib.fileset.toSource {
    root = src;
    fileset = if builtins.pathExists testDir then lib.fileset.difference elisp testDir else elisp;
  };

  packageRequires = packageRequires emacsPackages;

  passthru = {
    # `just test` and `just lint-elisp` run this Emacs (platform/just/elisp.just).
    inherit devEmacs;
  }
  // lib.optionalAttrs (j10s != null) {
    tests.test = j10s.testers.reportCheck {
      report = j10s.testers.commandReport {
        name = pname;
        src = j10s.projectSource src;
        deps = [ devEmacs ] ++ testDeps;
        script = ''
          emacs -Q --batch -L . --eval '(setq byte-compile-error-on-warn t)' \
            -f batch-byte-compile ./*.el
          rm -f ./*.elc
          emacs --batch -L . -L test -l ert-junit \
            --eval '(dolist (f (directory-files "test" t "-test\\.el\\'"'"'")) (load f nil t))' \
            -f ert-junit-run-tests-batch-and-exit "$out/junit.xml"
        '';
      };
    };
  };

  meta = {
    inherit (project.meta) description;
    license = lib.getLicenseFromSpdxId project.meta.license;
    maintainers = with lib.maintainers; [ jylhis ];
  };
}
