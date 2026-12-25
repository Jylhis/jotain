EMACS(7) - Miscellaneous Information Manual

# NAME

**emacs** - GNU Emacs 31 configuration with a Nix build layer

# SYNOPSIS

'`just run-built`'
[*args*]

'`just test | nix-check | fmt | build`'

# DESCRIPTION

This project is a GNU Emacs 31 configuration with a Nix build layer.
The floor is Emacs 31.1.
The configuration relies on Emacs 31 defaults, so the
'`mainline`'
variant (nixpkgs' Emacs 30) is not supported for it.
The configuration uses built-in Emacs conventions.
It includes completion with Consult, Git workflows with Magit and an
Org-backed repository review queue.
Nix builds the editor, and binary-cache parity is an invariant.
Modular Emacs Lisp configures it:
*early-init.el*,
*init.el*
and one
*lisp/init-*.el*
file for each concern.

The Nix expressions are
*emacs.nix*,
*overlay.nix*,
*default.nix*,
*module.nix*
and
*module-system.nix*.
Function
*nix/outputs.nix*
builds the
'`emacs-config`'
attribute set from them: the overlay, the modules, the checks, the packages and
the formatter.
The j10s tree and the entry points without it all call it.
It takes
'`nixpkgs`',
'`emacs-overlay`'
and
'`treefmt-nix`'
as inputs, and the nixtamal pins of the j10s tree supply them.
The project has no
*flake.nix*.

The project shell has tooling only: linters, language servers and the
documentation toolchain.
It has no Emacs.
Command
'`just run-built`'
builds the distribution and starts it with this configuration,
isolated from
*~/.emacs.d*.

To try the full configuration on
'`x86_64-linux`',
run the following from a j10s checkout with the
**dev**
helper set up:

	cd projects/distros/emacs
	direnv allow
	dev just run-built

The first build downloads the editor and its packages.
After the dashboard opens, open a file in a Git checkout and press
'`C-x g`'
for Git status or
'`C-x p R`'
for the review queue.
Open the bundled manual with
'`C-h i d m Emacs config RET`'.

# IMPLEMENTATION NOTES

## Startup

File
*early-init.el*
runs before
'`package.el`'
and the first frame.
It sets the startup GC threshold to
*most-positive-fixnum*;
*lisp/init-core.el*
restores a runtime value.
It turns off bidi reordering, the tool bar and the scroll bars.
It sets
*use-package-always-ensure*
to
'`t`',
so a built-in package needs
'`:ensure nil`'.
It moves the native-compilation cache to
*var/eln-cache/*
and aliases the terminal
'`xterm-ghostty`'
to
'`xterm-256color`'.

It also pins
*package-quickstart-file*
to
*var/package-quickstart.el*.
That file caches absolute store paths.
A hash of
`EMACSLOADPATH`
in
*var/package-quickstart.gen*
marks the Nix generation, and the file goes when the hash changes.

It sets
*custom-file*
to
*var/custom.el*,
which Emacs never loads, so git stays the single source of truth.
Because this happens in
*early-init.el*,
Customize never writes
*~/.emacs*,
even when
*init.el*
does not run.

File
*init.el*
adds MELPA and NonGNU as fallback archives and puts
*lisp/*
on the load path.
It never fetches the archives at startup.
Then it requires each module in order.
Emacs opens on the enlight dashboard unless a file is named on the command line,
and
'`C-c f`'
opens it again.

## A home-directory init file

Emacs tries
*~/.emacs*,
*~/.emacs.el*
and
*~/.emacs.elc*
before the
*init.el*
of the init directory, and the
**--init-directory**
option does not change that.
When one of them exists, Emacs loads it, stops looking, and
*init.el*
never runs.
The daemon then starts with
*early-init.el*
only: no modules, no error.
Customize creates such a file when
*custom-file*
is unset in a session that has no
*init.el*
to set it.

*early-init.el*
adds an error to the startup warnings that names the file.
Move the file away and restart Emacs.

## Conventions

A package that enhances a built-in lives in the file of that built-in.
There is no
*builtins.el*
and
*third-party.el*
split.
Use
'`setopt`'
for
'`defcustom`'
variables, because
'`setq`'
skips the
'`:set`'
function and the
'`:type`'
check.
A module has the
'`lexical-binding`'
cookie, ends with
'`(provide 'init-<concern>)`'
and has a
'`require`'
in
*init.el*.
Global symbols start with
'`my-`',
and internal ones with
'`my--`'.

The files
*projects/libs/devenv-el/devenv.el*,
*projects/libs/repo-review/repo-review.el*,
*projects/libs/magit-land/magit-land.el*
and
*projects/libs/conventional-commit/conventional-commit.el*
are standalone packages with their own prefixes.
*lisp/init-devenv.el*,
*lisp/init-review.el*
and
*lisp/init-vc.el*
wire them in.
Eglot hooks and Apheleia formatters live in
*lisp/init-prog.el*.
The
*lisp/init-lang-*.el*
files hold mode regexes and language tweaks.

## Overlay outputs

*nix/mk-overlay.nix*
defines these attributes:

'`emacsConfig, emacsConfigNoGui`'

	Bare Emacs from
	*emacs.nix*,
	with pgtk or terminal-only.

'`emacsConfigInfo`'

	The
	'`emacs-config.info`'
	manual.

'`emacsConfigPackages, emacsConfigPackagesNoGui`'

	The full distributions.
	They map each
	'`use-package`'
	form to a package and add every tree-sitter grammar.

'`eca`'

	The ECA server for
	*lisp/init-ai.el*.

'`likec4Lsp`'

	The LikeC4 language server for
	'`my-likec4-mode`'.

The wrapper of a full distribution appends the runtime tools of
*nix/runtime-deps.nix*
to
`PATH`
and the manual to
`INFOPATH`.
It sets a default
`ASPELL_CONF`
for the bundled dictionaries.
The appended
`INFOPATH`
entry has no trailing colon, because
'`makeBinaryWrapper`'
rejects an empty segment.
The
*site-start.el*
of nixpkgs adds the separator, so the built-in manuals stay visible.

## Home Manager module

*module.nix*
runs the configuration as a user daemon and installs the byte-compiled
configuration.
The options
*sonarlint*,
*devenv*,
*dockerfileLsp*,
*onePassword*,
*sops*
and
*claudeCode*
each have an
*enable*
switch that puts the tool on the wrapper path.
*spell.dictionaries*
lists the Aspell dictionaries.

Option
*environmentFile*
reaches the daemon through systemd
'`EnvironmentFile`',
so no secret enters the store.
Option
*authSources*
lists authinfo files and becomes
`EMACS_CONFIG_AUTH_SOURCES`,
which
*lisp/init-systems.el*
prepends to
*auth-sources*.
The module writes
*~/.config/eca/config.json*
when
*eca.openrouter.enable*
or
*eca.mistral.enable*
is set, or
*eca.settings*
is not empty.
The gptel client
uses Mistral by default; the Claude, OpenRouter, Gemini and Ollama backends stay
selectable in its menu.
Mistral reads
`MISTRAL_API_KEY`
or an auth-source entry for
'`api.mistral.ai`',
and without a key a request fails with a message and goes to no other provider.

## Development shell

*shell.nix*
provides tools only.
These are
treefmt(1),
meson, ninja, buildifier, SonarLint, rass, the ECA server, tagref, the
Dockerfile language server, nil, pandoc and texinfo.
It adds the fonts that
*lisp/init-ui.el*
probes, and xvfb-run on Linux.

## Checks

*nix/checks.nix*
defines the checks.
Each appears as
'`emacs-<name>`'
in the checks of the tree.

'`packages-default, packages-emacs, packages-info`'

	The package builds.

'`options-doc, packages-doc, packages-doc-in-sync, emacs-api-doc`'

	The generated documentation.

'`eca-models-in-sync, lang-eval-doc-in-sync`'

	Generated and hand-kept files that must agree.

'`lang-eval-matrix`'

	The live language matrix from the configuration.

'`module-eval`'

	The modules, evaluated without the host frameworks.

'`formatting, statix, deadnix`'

	Nix style.

'`elisp-lint, elisp-compile, elisp-test`'

	Parentheses, byte compilation and the ERT suite.

'`config-startup`'

	Loads
	*early-init.el*
	and
	*init.el*
	against the real package closure.
	It is the only check that evaluates the
	'`:config`'
	blocks.

'`scanner-fidelity, emacs-packages-eval`'

	The package scanner and the package set.

'`emacs-binaries`'

	Runs the built Emacs with an isolated home.

Check
'`elisp-compile`'
is the derivation that the Home Manager module installs.

## Info manual

*docs/emacs-config.texi*
is the master file.
*nix/info-manual.nix*
converts each page of
*docs/*
into a Texinfo chapter with pandoc and includes it.
The options and package references come from
*nix/options-doc.nix*
and
*nix/packages-doc.nix*.
Then
makeinfo(1)
and
install-info(1)
build the manual.
In a source checkout,
*lisp/init-docs.el*
adds the first existing directory among
`EMACS_CONFIG_INFO_DIR`
and
*result-info/share/info*
to
*Info-additional-directory-list*.

# ENVIRONMENT

`EMACS_CONFIG_AUTH_SOURCES`

	Colon-separated authinfo files, set by the Home Manager module.

`EMACS_CONFIG_INFO_DIR`

	A directory that holds a built manual.

`EMACS_CONFIG_PROFILE_STARTUP`

	When set, use-package records timings for
	'`use-package-report`'.

`EMACS_CONFIG_ELN_PATH`

	A store directory of ahead-of-time compiled files, appended to the
	native-compilation load path.

# INSTALLATION

The attribute set
'`emacs-config`'
of the j10s tree exposes the full distribution
(Emacs and the tree-sitter grammars),
a bare
'`emacs`',
a terminal-only
'`emacs-nox`',
a Home Manager module with the
'`services.emacsConfig`'
options that runs the daemon through
'`services.emacs`'
(the unit
'`emacs.service`'),
and a NixOS module.
The installation page of the website describes each way.
The Home Manager module and
'`marchyo.emacs.enable`'
both set up
'`services.emacs`',
so a configuration that enables both fails an assertion; enable one of them.

# FILES

*init.el*, *early-init.el*

	The entry points.

*lisp/*

	The feature modules, loaded from
	*init.el*
	in order.

*test/*

	The ERT suite.
	See
	emacs-testing(7).

*docs/*

	The sources of the Info manual and of the chapters that the website of the Jylhis/jotain repository includes.

*emacs.7*

	This page.

*etc/*

	The debug harness, the vendored elisp-doc and the language-evaluation registry.

*journal/*

	Working notes.
	They can be stale; the code wins.

*AGENTS.md*

	The contributor guide: structure, commands, style and architecture notes.

# SEE ALSO

emacs-release-plan(7),
emacs-review-tools(7),
emacs-testing(7)

[https://emacs.j10s.io](https://emacs.j10s.io)

# LICENSE

GPL-3.0-or-later.
See the file
*LICENSE*.

Nixpkgs - November 24, 2026
