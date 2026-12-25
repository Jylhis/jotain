# Shared sub-project justfile fragment. Import from <root>/<x>/:
#
#   import '../../platform/just/project.just'     # <root>/<x>/ (two levels deep)
#   import '../../../platform/just/project.just'  # projects/<kind>/<name>/ (three levels)
#
# Carries the canonical recipe set from docs/man7/j10s-just-interface.7:
# build, lint, fmt, check, nix-build, nix-check, clean, info, deploy, publish,
# with real implementations that evaluate this project alone through
# platform/kernel/project-entry.nix (project.nix(5) 4.8). A project overrides any
# recipe by redefining it locally (that silent win over the import IS the
# extension mechanism; synclude (j10s-attic) carried a local `_with_nix`).
#
# Stack fragments (android.just, ...) import this file themselves. A project
# that uses one imports ONLY the fragment; precedence is then local > fragment >
# this file. See "Stack fragments" in j10s-just-interface(7).
#
# Two things are deliberately NOT defaulted:
#   `test`    - every enabled project resolves it from a local definition or from
#               a stack fragment that runs real tests (a stub default would make
#               an untested project look conformant); a project with no tests
#               prints a line starting `SKIP: ` and exits 0, which the root
#               `just test` reports as skipped (j10s-just-interface(7) 3.2).
#   `default` - must be the importing justfile's first recipe: `just` picks the
#               default target from the root justfile only, ignoring imports.
#
# The `just-interface` check asserts every enabled project resolves the
# set. The publish gate copies this file and the fragments a published justfile
# imports into its projection under j10s/platform/just/ and points the import
# there (j10s-publish(7)); in a projection the monorepo-only recipes refuse with a
# message (_monorepo), and the project's own recipes keep working.

# Modern `just` lets a shallower definition override a deeper one, so the
# importing justfile wins over this file. Stated explicitly because older
# `just` (< 1.22) makes the same redefinition a hard parse error, and every
# project here overrides at least one default.
set allow-duplicate-recipes

# Lets a justfile assign a fragment's knob variable (go_flags and similar). The
# importing justfile's assignment wins. A `set` may appear only once in the whole
# import graph, so this is the one place for it.
set allow-duplicate-variables

# The project's own directory name is its projectsMeta key. The repo root is two
# levels above this file (platform/just/), wherever the importing justfile sits.
# In a published projection this file sits at j10s/platform/just/, so `repo` is the
# projection's j10s/ directory, which holds the vendored files and no entry point.
project := file_name(justfile_directory())
# A regex, not file_name(): a projection checked out two levels below / has no grandparent name.
nested := if justfile_directory() =~ '/projects/[^/]+/[^/]+$' { "yes" } else { "no" }
repo := source_directory() / ".." / ".."
monorepo := path_exists(repo / "platform/kernel/project-entry.nix")

# `nix` arguments that select this project in the single-project entry point:
# `nix build {{ entry }} package`. `rel` is the repo-root-relative project dir.
role := if parent_directory(justfile_directory()) == "/" { "" } else { file_name(parent_directory(justfile_directory())) }
rel := if nested == "yes" { "projects" / role / project } else { role / project }
entry := "-f " + repo / "platform/kernel/project-entry.nix" + " --argstr dir " + rel

# A nested call of this justfile: the running just (it need not be on PATH), in the working
# directory of the calling recipe (-f alone would go back to the justfile's directory).
just_self := quote(just_executable()) + " -f " + quote(justfile()) + ' -d "$PWD"'

import 'remote.just'

# Guard: fail unless this justfile runs inside the j10s monorepo (not a published projection)
[private]
_monorepo:
    @if [ "{{ monorepo }}" != "true" ]; then \
        echo "{{ project }}: this recipe needs the j10s monorepo (platform/kernel); it does not run in the published repository" >&2; \
        exit 1; \
    fi

# Guard: fail unless inside a nix shell (the project shell, through direnv or `nix develop`)
[private]
_require-shell:
    @if [ "${IN_NIX_SHELL:-false}" = "false" ]; then \
        echo "Run this inside the project shell: direnv allow, or nix develop {{ entry }} projectShell" >&2; \
        exit 1; \
    fi

# Run a command inside the project's shell when not already in a nix shell: the
# entry point's projectShell (the lanes, the package's build inputs, the project
# formatter, just and shell.nix; project.nix(5) 4.6). A published projection has
# no entry point, so there the command runs with the tools on PATH.
[private]
[positional-arguments]
_with_nix cmd *args:
    #!/usr/bin/env -S sh -eu
    if [ "${IN_NIX_SHELL:-false}" != "false" ] || [ "{{ monorepo }}" != "true" ]; then
        "$@"
    else
        nix develop {{ entry }} projectShell -c "$@"
    fi

# Run a command in the project's shell even when already in a nix shell (for a tool the
# active shell lacks). The check runs inside the shell: a tool missing there too exits 1.
[private]
[positional-arguments]
_in_project_shell cmd *args:
    #!/usr/bin/env -S sh -eu
    if [ "{{ monorepo }}" != "true" ]; then
        command -v "$1" >/dev/null || { echo "{{ project }}: FAIL: no $1 on PATH" >&2; exit 1; }
        exec "$@"
    fi
    nix develop {{ entry }} projectShell -c sh -c '
        if ! command -v "$1" >/dev/null; then
            echo "{{ project }}: FAIL: no $1 in the project shell" >&2
            exit 1
        fi
        exec "$@"' sh "$@"

# Run a tool of a stack fragment: from PATH, else in the project's shell. A host with neither the
# tool nor nix prints a `MISSING-TOOL:` line and exits 69.
[private]
[positional-arguments]
_with_tool cmd *args:
    #!/usr/bin/env -S sh -eu
    if command -v "$1" >/dev/null; then exec "$@"; fi
    if ! command -v nix >/dev/null; then
        echo "{{ project }}: MISSING-TOOL: no $1 and no nix here (try: just nix-check)" >&2
        exit 69
    fi
    exec {{ just_self }} _in_project_shell "$@"

# Compile/assemble with the project's own toolchain (override me)
build: nix-build

# Static analysis. Default is treefmt in check mode over this project, with only
# the formatters that match its files: statix, deadnix, shellcheck, hlint, ruff,
# biome, and actionlint all run from there.
# Stack-specific linters (go vet, clippy, astro check) override this.
lint: _monorepo
    nix run {{ entry }} formatter -- --fail-on-change {{ quote(justfile_directory()) }}

# Format this project's sources (treefmt, repo-wide config, project subset)
fmt: _monorepo
    nix run {{ entry }} formatter -- {{ quote(justfile_directory()) }}

# The local pre-commit gate
check: lint test

# Run `just test` now and again on each change to this project or its `uses`
# paths (platform/just/watch.sh). A stack fragment or the project overrides it
# to run a smaller unit than the whole test recipe.
watch *args: _monorepo
    @just --justfile {{ quote(justfile()) }} _with_nix {{ quote(repo) }}/platform/just/watch.sh {{ quote(repo) }} {{ rel }} just --justfile {{ quote(justfile()) }} test {{ args }}

# Build every package attr this project declares
nix-build: _monorepo
    {{ repo }}/platform/kernel/build-lock.sh {{ repo }}/platform/kernel/project-nix-build.sh build {{ project }} {{ entry }}

# Build every check attr this project declares in project.nix
nix-check: _monorepo
    {{ repo }}/platform/kernel/build-lock.sh {{ repo }}/platform/kernel/project-nix-build.sh check {{ project }} {{ entry }}

# Remove build outputs
clean:
    rm -rf {{ quote(justfile_directory()) }}/result {{ quote(justfile_directory()) }}/result-* \
        {{ quote(justfile_directory()) }}/.direnv

# Show what the tree knows about this project
info: _monorepo
    nix eval --json {{ entry }} meta | jq .

# Deploy this project. The root recipe reads projectsMeta and enforces
# deploy-mode policy (service/pull short-circuit), so this is an alias, never a
# second implementation.
deploy: _monorepo
    cd {{ repo }} && just deploy {{ project }}

# Snapshot this project's gated export to its public repo (human-gated)
publish: _monorepo
    cd {{ repo }} && just publish {{ project }}
