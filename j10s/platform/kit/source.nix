# Sources cut from the working tree (default.nix evaluates it in place, with
# no fetchGit copy). Nix sees every file on disk, so this filter drops what
# .gitignore ignores and a build must never read: dev state, build outputs,
# caches and local secrets. No tracked file matches these names, except below
# the directories in keepDirs, which the filter keeps (the source-filter check
# tests this against the tracked files).
#
# Builtins only, so the kernel can use it before nixpkgs is imported.
let
  # Ignored as files or directories.
  names = [
    ".git"
    ".direnv"
    ".env"
    ".venv"
    ".cache"
    "compile_commands.json"
    "local.properties"
    "node_modules"
    "dist"
    "dist-newstyle"
    "settings.local.json"
  ];
  # Ignored only as directories.
  dirNames = [
    ".android"
    ".astro"
    ".dokja"
    ".gradle"
    ".hermes"
    ".kotlin"
    ".my-plans"
    ".mypy_cache"
    ".opencode"
    ".pytest_cache"
    ".ruff_cache"
    ".stack-work"
    ".terraform"
    ".tofu"
    ".tox"
    ".zig-cache"
    "__pycache__"
    "build"
    "elpa"
    "target"
    "venv"
  ];
  # Ignored as directories only below a given parent ("parent/name" regexes):
  # Claude Code's agent worktrees (full checkouts) and memory.
  nestedDirs = [
    "\\.claude/(worktrees|agent-memory)"
  ];
  # Directories that dirNames would drop but that hold tracked files (path regexes).
  keepDirs = [
    "(.*/)?vendor/voicestudio/electron/build"
  ];
  prefixes = [
    ".devenv"
    ".#"
  ];
  suffixes = [
    "~"
    ".elc"
    ".log"
    ".pyc"
    ".tfstate"
    ".tfvars"
  ];
  # Read by evaluation or by people, never by a build: editing them must not
  # change a package's source.
  docNames = [
    ".changie.yaml"
    "AGENTS.md"
    "CHANGELOG.md"
    "TODO"
    "TODO.agents.jsonl"
    "TODO.md"
    "justfile"
    "project.nix"
  ];

  # One regex per kind, so a filter call costs one match, not list scans:
  # builtins.path calls it for every entry it visits.
  alt = l: "(" + builtins.concatStringsSep "|" (map escape l) + ")";
  escape = builtins.replaceStrings [ "." "+" ] [ "\\." "\\+" ];
  fileRe = "${alt names}|(${alt prefixes}.*)|(.*${alt suffixes})";
  dirRe = alt dirNames;
  nestedRe = "(" + builtins.concatStringsSep "|" nestedDirs + ")";
  keepRe = "(" + builtins.concatStringsSep "|" keepDirs + ")";
  docRe = alt docNames;
  # A manual page (name.N), but not a versioned library such as libfoo.so.8 or libfoo.so.1.2,
  # and not a test fixture: a test reads the pages under testdata.
  pageRe = ".+\\.[1-9]";
  libRe = ".*\\.(so|[0-9]+)\\.[1-9]";
  fixtureRe = ".*/testdata/.*";
  matches = re: s: builtins.match re s != null;

  ignored =
    path: type:
    let
      base = baseNameOf (toString path);
    in
    matches fileRe base
    || (type == "directory" && matches dirRe base && !matches keepRe (toString path))
    || (type == "directory" && matches nestedRe "${baseNameOf (dirOf (toString path))}/${base}")
    # nix-build's out links; a tracked file may be called result-*.
    || (type == "symlink" && matches "result(-.*)?" base)
    # Devices and sockets, such as the Claude Code sandbox's /dev/null placeholders.
    || type == "unknown";

  isDoc =
    path: type:
    let
      base = baseNameOf (toString path);
    in
    if type == "directory" then
      # Pending changelog entries (changie fragments).
      base == ".changes"
    else
      matches docRe base
      || (matches pageRe base && !matches libRe base && !matches fixtureRe (toString path));
in
rec {
  inherit ignored isDoc;

  # The filter for builtins.path / lib.cleanSourceWith: keep what git would.
  filter = path: type: !(ignored path type);

  # A directory without ignored files; docs stay. For checks that read the
  # whole directory (formatters, tests that copy it).
  cleanSource =
    dir:
    builtins.path {
      path = dir;
      name = baseNameOf (toString dir);
      inherit filter;
    };

  # The files under a root that the ignore filter keeps, as a lib.fileset.
  # It reads directories but hashes nothing until lib.fileset.toSource.
  cleanFileset =
    lib: root:
    lib.fileset.fromSource (
      lib.cleanSourceWith {
        src = root;
        inherit filter;
      }
    );

  # The git-tracked files under a checkout root, as a lib.fileset: exact
  # (lib.fileset.gitTracked), for checks and exports that must never see an
  # untracked file. It hashes the whole tree once per dirty state. A root
  # without .git (a store copy) falls back to the ignore filter.
  trackedFileset =
    lib: root:
    if builtins.pathExists (root + "/.git") then lib.fileset.gitTracked root else cleanFileset lib root;

  # trackedFileset without vendor/ (520 MB of upstream code) except vendor/MONITOR.md,
  # which TODO.md links to and treefmt formats. For whole-tree store copies that
  # never read vendored code.
  trackedFilesetNoVendor =
    lib: root:
    lib.fileset.difference (trackedFileset lib root) (
      lib.fileset.difference (lib.fileset.maybeMissing (root + "/vendor")) (
        lib.fileset.maybeMissing (root + "/vendor/MONITOR.md")
      )
    );

  # A package's `src`: its directory without ignored files and without the
  # files that only document or declare it. Takes a path, or
  # { path; filter ? keep all; name ? the directory's name; } to narrow it
  # further. The store name stays the directory's name, as `src = ./.` gave.
  projectSource =
    arg:
    let
      a = if builtins.isAttrs arg then arg else { path = arg; };
      extra = a.filter or (_: _: true);
    in
    builtins.path {
      inherit (a) path;
      name = a.name or (baseNameOf (toString a.path));
      filter = path: type: !(ignored path type || isDoc path type) && extra path type;
    };
}
