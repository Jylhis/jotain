# nix/info-manual.nix — Build the bundled Info manual for the configuration.
#
# Converts the Markdown/MDX sources under docs/ to a single emacs-config.info
# manual that Emacs discovers via the normal Info-directory-list search.
#
# Pipeline:
#   docs/*.mdx  --preprocess-->  plain GFM  --pandoc-->  .texi fragment
#                                                               |
#                    docs/emacs-config.texi (@include ...)  <---------+
#                                |
#                             makeinfo
#                                |
#                           emacs-config.info + install-info dir entry
#
# The options and package references come in as Texinfo fragments from
# nix/options-doc.nix and nix/packages-doc.nix.
#
# Usage:
#   nix build .#info
#   info --file=result/share/info/emacs-config.info
{
  pkgs,
  lib ? pkgs.lib,
  src ? ../.,
}:
let
  texi = import ((import ./world.nix { }).kit + "/texi-fragment.nix");

  # Only docs/ is read; narrowing also avoids files Nix refuses to copy
  # (e.g. sockets).
  docsSrc = lib.fileset.toSource {
    root = src;
    fileset = lib.fileset.intersection (lib.fileset.maybeMissing (src + "/docs")) (
      lib.fileset.fileFilter (
        f: lib.hasSuffix ".md" f.name || lib.hasSuffix ".mdx" f.name || f.name == "emacs-config.texi"
      ) src
    );
  };

  optionsDoc = import ./options-doc.nix { inherit pkgs src; };
  packagesDoc = import ./packages-doc.nix { inherit pkgs src; };

  # Chapters of emacs-config.texi: { src (relative to docs/), node (its
  # @node in emacs-config.texi), out (the @include name) }. Order mirrors
  # docs/docs.json.
  chapters = [
    {
      src = "introduction.mdx";
      node = "Introduction";
      out = "introduction.texi";
    }
    {
      src = "installation.mdx";
      node = "Installation";
      out = "installation.texi";
    }
    {
      src = "quickstart.mdx";
      node = "Quickstart";
      out = "quickstart.texi";
    }
    {
      src = "architecture/overview.mdx";
      node = "Architecture Overview";
      out = "architecture-overview.texi";
    }
    {
      src = "architecture/nix-build.mdx";
      node = "Nix Build Layer";
      out = "architecture-nix-build.texi";
    }
    {
      src = "architecture/modules.mdx";
      node = "Module Reference";
      out = "architecture-modules.texi";
    }
    {
      src = "configuration/init.mdx";
      node = "Init File";
      out = "configuration-init.texi";
    }
    {
      src = "configuration/early-init.mdx";
      node = "Early Init";
      out = "configuration-early-init.texi";
    }
    {
      src = "configuration/packages.mdx";
      node = "Packages";
      out = "configuration-packages.texi";
    }
    # configuration/package-reference.mdx is skipped: packages-doc.nix's
    # own texinfo fragment is copied in below.
    # reference/language-support.mdx is skipped: it is a generated wide
    # matrix (nix/lang-eval.nix) that reads badly in Info; the docs site
    # carries it.
    {
      src = "usage/launching.mdx";
      node = "Launching Emacs";
      out = "usage-launching.texi";
    }
    {
      src = "usage/devenv.mdx";
      node = "Devenv Integration";
      out = "usage-devenv.texi";
    }
    {
      src = "usage/review.mdx";
      node = "Review Queue";
      out = "usage-review.texi";
    }
    {
      src = "usage/notebooks.mdx";
      node = "Notebooks";
      out = "usage-notebooks.texi";
    }
    {
      src = "usage/ai-screenshot.mdx";
      node = "AI Screenshots";
      out = "usage-ai-screenshot.texi";
    }
    {
      src = "finding-information-in-emacs.mdx";
      node = "Finding Information in Emacs";
      out = "finding-information-in-emacs.texi";
    }
    {
      src = "compilation-mode.mdx";
      node = "Compilation Mode";
      out = "compilation-mode.texi";
    }
    {
      src = "keybindings.mdx";
      node = "Keybindings";
      out = "keybindings.texi";
    }
    {
      src = "setting-variables.mdx";
      node = "Setting Variables";
      out = "setting-variables.texi";
    }
    {
      src = "ergonomics.mdx";
      node = "Ergonomics";
      out = "ergonomics.texi";
    }
    {
      src = "inspiration.mdx";
      node = "Inspiration";
      out = "inspiration.texi";
    }
  ];

  # Links between pages use the docs site's routes ([x](/usage/launching)),
  # which pandoc keeps as @uref{/usage/launching,x}. Point each route at its
  # chapter node; package-reference is the packages-doc.nix fragment.
  packageReference = {
    src = "configuration/package-reference.mdx";
    node = "Package Reference";
  };
  routeRef =
    c: "s|@uref\\{/${lib.removeSuffix ".mdx" c.src}(#[^,}]*)?,([^}]*)\\}|@ref{${c.node},,\\2}|g; ";
  routeRefs = lib.concatMapStrings routeRef (chapters ++ [ packageReference ]);

  # One `convert "docs/foo.mdx" "foo.texi"` line per chapter, emitted
  # into the build script below.
  convertLines = lib.concatMapStringsSep "\n" (
    c: "  convert ${lib.escapeShellArg c.src} ${lib.escapeShellArg c.out}"
  ) chapters;
in
pkgs.runCommand "emacs-config-info"
  {
    nativeBuildInputs = [
      pkgs.pandoc
      pkgs.texinfo
    ];
    src = docsSrc;
    optionsFragment = "${optionsDoc}/emacs-config-options.texi";
    packagesFragment = "${packagesDoc}/emacs-config-packages.texi";
    meta = {
      description = "Emacs configuration Info manual (generated from docs/)";
    };
  }
  ''
        set -eu

        mkdir -p build
        cp -r "$src/docs" build/docs
        chmod -R u+w build
        cd build

        # Preprocess one Markdown/MDX file into plain GFM, then pandoc it
        # into a Texinfo fragment. The awk pass handles the MDX-isms used
        # under docs/:
        #
        #   1. YAML frontmatter is stripped.
        #   2. <Note>…</Note> (single- or multi-line) becomes a blockquote.
        #   3. The leading `# Title` is dropped: docs/emacs-config.texi's @chapter
        #      provides it, and the h2s then map to @section unshifted.
        convert() {
          local inpath="$1"
          local outname="$2"
          local tmpfile
          tmpfile="$(mktemp)"

          awk '
            BEGIN { in_fm = 0; fm_done = 0; stripped_title = 0 }
            # Strip a YAML frontmatter block at the very top of the file.
            NR == 1 && /^---$/ { in_fm = 1; next }
            in_fm && /^---$/   { in_fm = 0; fm_done = 1; next }
            in_fm              { next }
            # Strip the first-and-only leading `# Title` line (and the
            # optional blank line that follows it).
            !stripped_title && /^# / {
              stripped_title = 1
              getline nxt
              if (nxt !~ /^[[:space:]]*$/) print nxt
              next
            }
            !stripped_title && /^[[:space:]]*$/ { print; next }
            !stripped_title { stripped_title = 1 }
            # <Note>…</Note> -> blockquote.  Handles same-line and block forms.
            {
              line = $0
              # Same-line: <Note>text</Note>
              if (match(line, /<Note>[[:space:]]*([^<]*)[[:space:]]*<\/Note>/)) {
                gsub(/<Note>[[:space:]]*/, "> ", line)
                gsub(/[[:space:]]*<\/Note>/, "",  line)
                print line
                next
              }
              # Block-open: <Note>
              if (line ~ /^<Note>[[:space:]]*$/) { in_note = 1; next }
              if (line ~ /^<\/Note>[[:space:]]*$/) { in_note = 0; next }
              if (in_note) { print "> " line; next }
              print line
            }
          ' "$inpath" > "$tmpfile"

          # See platform/kit/texi-fragment.nix.
          pandoc "$tmpfile" \
            -f gfm \
            -t texinfo \
            --wrap=none \
          | awk '${texi.stripScaffolding}' \
          | sed -E '${texi.flattenRefs}' \
          | sed -E '${routeRefs}' \
            > "$outname"

          rm -f "$tmpfile"
        }

        cd docs
    ${convertLines}
        cd ..

        # Put the generated fragments on the include path.
        cp "$optionsFragment"  docs/emacs-config-options.texi
        sed -E '${routeRefs}' "$packagesFragment" > docs/emacs-config-packages.texi

        # A short manual: one unsplit .info file.
        mkdir -p "$out/share/info"
        makeinfo --no-split \
          -o "$out/share/info/emacs-config.info" \
          docs/emacs-config.texi

        # A `dir` file so Emacs's Info directory merge lists the manual.
        install-info \
          --dir-file="$out/share/info/dir" \
          "$out/share/info/emacs-config.info"

        # HTML, one page per chapter, for the site's /manual/. The relative
        # css-ref names the manual.css installed beside the pages;
        # a site build may write its own over it.
        # makeinfo only creates the last path component itself.
        mkdir -p "$out/share/doc/emacs-config"
        makeinfo --html \
          --split=chapter \
          --css-ref=manual.css \
          -o "$out/share/doc/emacs-config/html" \
          docs/emacs-config.texi
        install -m444 ${./manual.css} "$out/share/doc/emacs-config/html/manual.css"
  ''
