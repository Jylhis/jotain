default:
    @just --list --justfile {{justfile()}}

# The shared recipe set of the source tree. The import is optional: a standalone
# checkout has no such file and keeps the recipes below.
import? '../../../platform/just/project.just'

# The source tree around this directory, if there is one. Without it the recipes
# below work on this checkout alone, through nix/off-flake.nix.
tree_root := justfile_directory() / ".." / ".." / ".."
in_tree := path_exists(tree_root / "platform/kernel/project-entry.nix")
libs_dir := if in_tree == "true" { "../../libs" } else { "vendor/projects/libs" }

# The ERT suite of test/*-test.el under the emacs on PATH, with no Nix build.
# The hermetic gates are `just nix-check`.
[group('test')]
test:
    #!/usr/bin/env bash
    set -euo pipefail
    if ! command -v emacs >/dev/null; then
        if [ "${IN_NIX_SHELL:-false}" != "false" ]; then
            echo "emacs: FAIL: no emacs in the active nix shell" >&2
            exit 1
        fi
        echo "emacs: MISSING-TOOL: no emacs on PATH (try: just nix-check)" >&2
        exit 69
    fi
    cd "{{ justfile_directory() }}"
    libs=()
    for d in {{ libs_dir }}/*/; do libs+=(-L "$d"); done
    emacs --batch -L lisp -L test "${libs[@]}" \
        --eval '(dolist (f (directory-files "test" t "\\.el$")) (load f nil t))' \
        -l ert -f ert-run-tests-batch-and-exit

# The elisp gates (elisp-lint, elisp-compile, scanner-fidelity,
# packages-doc-in-sync, config-startup, elisp-test) via the tree's checks, or
# via nix/off-flake.nix in a standalone checkout.
[group('test')]
nix-check:
    #!/usr/bin/env bash
    set -euo pipefail
    system=$(nix-instantiate --eval -E builtins.currentSystem | tr -d '"')
    if [ "{{ in_tree }}" != "true" ]; then
        exec nix-build --no-out-link "{{ justfile_directory() }}/nix/off-flake.nix" -A "checks.${system}"
    fi
    cd "{{ tree_root }}"
    refs=()
    while read -r n; do refs+=("checks.${system}.${n}"); done < <(
        nix eval --json -f . "checks.${system}" --apply builtins.attrNames \
        | jq -r '.[] | select(startswith("emacs-"))')
    [ "${#refs[@]}" -gt 0 ] || { echo "FAIL: no emacs-* checks registered yet"; exit 1; }
    platform/kernel/build-lock.sh nix build --no-link -f . "${refs[@]}"

# Regenerate docs/configuration/package-reference.mdx from the ;;; @doc
# blocks in lisp/ (the fix for a failing packages-doc-in-sync gate).
[group('docs')]
docs-refresh-packages:
    #!/usr/bin/env bash
    set -euo pipefail
    dest="{{ justfile_directory() }}/docs/configuration/package-reference.mdx"
    if [ "{{ in_tree }}" = "true" ]; then
        cd "{{ tree_root }}"
        out=$(nix build --no-link --print-out-paths --impure --expr '
          (import ./nix/inputs.nix { }).emacs-config.packages.${builtins.currentSystem}.packages-doc')
    else
        system=$(nix-instantiate --eval -E builtins.currentSystem | tr -d '"')
        out=$(nix-build --no-out-link "{{ justfile_directory() }}/nix/off-flake.nix" \
          -A "packages.${system}.packages-doc")
    fi
    cp "$out/package-reference.mdx" "$dest"
    chmod u+w "$dest"
    echo "Refreshed docs/configuration/package-reference.mdx"

# Regenerate docs/reference/language-support.mdx from
# etc/lang-eval/my-lang-registry.el (the fix for a failing
# lang-eval-doc-in-sync gate).
[group('docs')]
docs-refresh-lang-matrix:
    #!/usr/bin/env bash
    set -euo pipefail
    cd "{{ justfile_directory() }}"
    EMACS_CONFIG_LANG_DOC_OUT="$PWD/docs/reference/language-support.mdx" \
        emacs -Q --batch -L etc/lang-eval -l my-lang-doc.el
    echo "Refreshed docs/reference/language-support.mdx"

# Build the full distribution for this system (flakeless shim entry).
[group('build')]
build:
    nix-build {{ justfile_directory() }} --out-link result

# Launch the built Emacs with this configuration.
[group('build')]
run-built *ARGS:
    #!/usr/bin/env bash
    set -euo pipefail
    just build
    ./result/bin/emacs --init-directory="{{ justfile_directory() }}" {{ ARGS }}

# This directory formats through its own treefmt config (nix/treefmt.nix); `just fmt` runs it.
[group('lint')]
lint:
    @echo "skip: this configuration formats via its own treefmt (nix/treefmt.nix; just fmt)"

[group('fmt')]
fmt:
    #!/usr/bin/env bash
    set -euo pipefail
    if [ "{{ in_tree }}" = "true" ]; then
        exec just _with_nix treefmt .
    fi
    system=$(nix-instantiate --eval -E builtins.currentSystem | tr -d '"')
    cd "{{ justfile_directory() }}"
    exec "$(nix-build --no-out-link nix/off-flake.nix -A "formatter.${system}")/bin/treefmt"

# Assert the bare Emacs builds still equal their prebuilt cache siblings
# (every value must be true; see docs/architecture/nix-build.mdx).
[group('test')]
cache-parity:
    nix-instantiate --eval --strict {{ justfile_directory() }}/nix/cache-parity.nix

# Remove build artifacts (compiled elisp, results).
[group('clean')]
clean:
    #!/usr/bin/env bash
    set -euo pipefail
    find "{{ justfile_directory() }}" -name '*.elc' -type f -delete 2>/dev/null || true
    rm -rf "{{ justfile_directory() }}/var/eln-cache" 2>/dev/null || true
    rm -f  "{{ justfile_directory() }}/result" 2>/dev/null || true
    echo "Cleaned compiled artifacts."
