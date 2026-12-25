# Web fonts for fonts.css: latin woff2 subsets of the nixpkgs Fira Sans and IBM
# Plex Mono, cut by the unicode-range string the stylesheet declares, plus the
# variable Jost (wght 100-900) taken as-is from @fontsource-variable/jost,
# because nixpkgs' jost only ships static cuts, and the variable Newsreader (opsz 6-72,
# wght 200-800, normal and italic) from @fontsource-variable/newsreader, because nixpkgs
# has no Newsreader. Output is deterministic (pyftsubset keeps the source
# head timestamps; SOURCE_DATE_EPOCH is pinned anyway) and is committed to
# fonts/ by `just fonts`; checks.fonts diffs the two.
#
# $out/<family>-latin-<weight|wght>-<normal|italic>.woff2
# Jost and Newsreader also get a -latin-ext slice cut to the four Czech and Slovene
# letters of U+0160-0161 and U+017D-017E, since the fontsource latin file lacks them.
# Newsreader is limited to the weights (300-500) and optical sizes (12-40) the
# tokens use. manifest.json also lists a metric-matched fallback face per family
# (size-adjust and the ascent, descent and line-gap overrides, measured against
# Liberation, which is metric-compatible with Arial, Times New Roman and Courier New).
#
# $out/manifest.json, $out/LICENSE-{jost,fira-sans,ibm-plex,newsreader}.txt
{
  lib,
  runCommand,
  python3,
  jost,
  fira-sans,
  ibm-plex,
  liberation_ttf,
  fetchurl,
}:
let
  jostVersion = "5.3.1";

  # The tarball's latin wght file is already the latin subset, so it is copied unchanged.
  # passthru.updateScript moves the pin and refreshes fonts/ (local.updateTargets.jost).
  jostVariableTgz = fetchurl {
    url = "https://registry.npmjs.org/@fontsource-variable/jost/-/jost-${jostVersion}.tgz";
    hash = "sha512-G0jKj36J7k8vSCp+akdgGceSJBe8bRifYdB620zScwvh9YU1hdlFa3CSRVQ8LmMhdsCy+MRZWB3X8eyf+wvCaw==";
    passthru = {
      pname = "fontsource-variable-jost";
      version = jostVersion;
      updateScript = ./update-jost.sh;
    };
  };

  newsreaderVersion = "5.3.1";

  # The tarball's latin "standard" files carry both axes (opsz and wght) and are already the
  # latin subset, so they are copied unchanged.
  newsreaderVariableTgz = fetchurl {
    url = "https://registry.npmjs.org/@fontsource-variable/newsreader/-/newsreader-${newsreaderVersion}.tgz";
    hash = "sha512-4Q0C5ZKVhL2s6H89ZGsbqdSkA7mc4mcbjw1281TLggSU5ukNrCmF4Ut+4FQmirV/uXzqJ8bw68oe6xRs+tDf3A==";
    passthru = {
      pname = "fontsource-variable-newsreader";
      version = newsreaderVersion;
      updateScript = ./update-newsreader.sh;
    };
  };

  python = python3.withPackages (ps: [
    ps.fonttools
    ps.brotli
  ]);

  plexMono = ibm-plex.override { families = [ "mono" ]; };

  ranges = {
    latin = "U+0000-00FF, U+0131, U+0152-0153, U+02BB-02BC, U+02C6, U+02DA, U+02DC, U+0304, U+0308, U+0329, U+2000-206F, U+20AC, U+2122, U+2191, U+2193, U+2212, U+2215, U+FEFF, U+FFFD";
  };

  # Letters and marks the Fira Sans and Plex Mono sources carry beyond the fontsource latin set:
  # S and Z with caron, and the check and ballot x. A code point a font lacks is skipped.
  extraRange = ", U+0160-0161, U+017D-017E, U+2713, U+2717";
  latinExtRange = "U+0160-0161, U+017D-017E";

  # The mono latin slice also carries arrows and box drawing for terminal UI.
  rangeFor =
    slug: subset:
    ranges.${subset}
    + extraRange
    + lib.optionalString (slug == "ibm-plex-mono" && subset == "latin") ", U+2190-21FF, U+2500-257F";

  faces = [
    {
      family = "Fira Sans";
      slug = "fira-sans";
      dir = "${fira-sans}/share/fonts/truetype";
      cuts = [
        {
          weight = "400";
          style = "normal";
          file = "FiraSans-Regular.ttf";
        }
        {
          weight = "400";
          style = "italic";
          file = "FiraSans-Italic.ttf";
        }
        {
          weight = "500";
          style = "normal";
          file = "FiraSans-Medium.ttf";
        }
        {
          weight = "600";
          style = "normal";
          file = "FiraSans-SemiBold.ttf";
        }
      ];
    }
    {
      family = "IBM Plex Mono";
      slug = "ibm-plex-mono";
      dir = "${plexMono}/share/fonts/truetype";
      cuts = [
        {
          weight = "400";
          style = "normal";
          file = "IBMPlexMono-Regular.ttf";
        }
        {
          weight = "400";
          style = "italic";
          file = "IBMPlexMono-Italic.ttf";
        }
        {
          weight = "500";
          style = "normal";
          file = "IBMPlexMono-Medium.ttf";
        }
        {
          weight = "600";
          style = "normal";
          file = "IBMPlexMono-SemiBold.ttf";
        }
      ];
    }
  ];

  jostVariable = {
    family = "Jost";
    weight = "100 900";
    style = "normal";
    subset = "latin";
    file = "jost-latin-wght-normal.woff2";
    unicodeRange = ranges.latin;
  };

  newsreaderVariable = style: {
    family = "Newsreader";
    weight = "300 500";
    inherit style;
    subset = "latin";
    file = "newsreader-latin-wght-${style}.woff2";
    unicodeRange = ranges.latin;
  };

  extSlice = e: {
    inherit (e) family weight style;
    subset = "latin-ext";
    file = builtins.replaceStrings [ "-latin-" ] [ "-latin-ext-" ] e.file;
    unicodeRange = latinExtRange;
  };

  variableEntries = [
    jostVariable
    (newsreaderVariable "normal")
    (newsreaderVariable "italic")
  ];

  entries = lib.sort (a: b: a.file < b.file) (
    variableEntries
    ++ map extSlice variableEntries
    ++ lib.concatMap (
      face:
      lib.concatMap (
        cut:
        lib.mapAttrsToList (subset: _: {
          inherit (face) family;
          inherit (cut) weight style;
          inherit subset;
          source = "${face.dir}/${cut.file}";
          file = "${face.slug}-${subset}-${cut.weight}-${cut.style}.woff2";
          unicodeRange = rangeFor face.slug subset;
        }) ranges
      ) face.cuts
    ) faces
  );

  # Static Jost 500 for renderers that ignore variation axes (satori draws the variable
  # font's default instance). Kept out of the manifest, so fonts.css never declares it.
  staticCuts = [
    {
      source = "${jost}/share/fonts/truetype/Jost-500-Medium.ttf";
      file = "jost-latin-500-normal.woff2";
      unicodeRange = ranges.latin;
    }
  ];

  # Fallback faces: web font metrics against the system font the stack falls to. The build
  # fills size-adjust and the overrides in (fallbacks.json) and appends them to the manifest.
  fallbacks = [
    {
      family = "Jost";
      web = "jost-latin-wght-normal.woff2";
      local = [ "Arial" ];
      proxy = "${liberation_ttf}/share/fonts/truetype/LiberationSans-Regular.ttf";
    }
    {
      family = "Fira Sans";
      web = "${fira-sans}/share/fonts/truetype/FiraSans-Regular.ttf";
      local = [ "Arial" ];
      proxy = "${liberation_ttf}/share/fonts/truetype/LiberationSans-Regular.ttf";
    }
    {
      family = "Newsreader";
      web = "newsreader-latin-wght-normal.woff2";
      local = [
        "Georgia"
        "Times New Roman"
      ];
      proxy = "${liberation_ttf}/share/fonts/truetype/LiberationSerif-Regular.ttf";
    }
    {
      family = "IBM Plex Mono";
      web = "${plexMono}/share/fonts/truetype/IBMPlexMono-Regular.ttf";
      local = [ "Courier New" ];
      proxy = "${liberation_ttf}/share/fonts/truetype/LiberationMono-Regular.ttf";
    }
  ];

  manifest = builtins.toJSON (
    map (e: {
      inherit (e)
        family
        file
        weight
        style
        subset
        unicodeRange
        ;
    }) entries
  );

  fallbackSpec = builtins.toJSON fallbacks;

  # Newsreader and its latin-ext slice, cut to the weights and optical sizes the tokens use.
  newsreaderCommands =
    lib.concatMapStringsSep "\n"
      (style: ''
        python3 -I "$instancePath" "$TMPDIR/package/files/newsreader-latin-standard-${style}.woff2" \
          "$out/newsreader-latin-wght-${style}.woff2"
        python3 -I "$instancePath" "$TMPDIR/package/files/newsreader-latin-ext-standard-${style}.woff2" \
          "$out/newsreader-latin-ext-wght-${style}.woff2" ${lib.escapeShellArg latinExtRange}
      '')
      [
        "normal"
        "italic"
      ];

  # Newsreader: limit wght and opsz, then optionally keep only the given code points.
  instance = ''
    import sys
    from fontTools.ttLib import TTFont
    from fontTools.varLib import instancer
    from fontTools import subset

    src, dst = sys.argv[1], sys.argv[2]
    font = instancer.instantiateVariableFont(
        TTFont(src), {"wght": (300, 500), "opsz": (12, 40)}
    )
    if len(sys.argv) > 3:
        opts = subset.Options(layout_features=["*"], name_IDs=["*"], notdef_outline=True)
        opts.flavor = "woff2"
        sub = subset.Subsetter(opts)
        codes = []
        for part in sys.argv[3].replace(" ", "").split(","):
            lo, _, hi = part[2:].partition("-")
            codes += range(int(lo, 16), int(hi or lo, 16) + 1)
        sub.populate(unicodes=codes)
        sub.subset(font)
    font.flavor = "woff2"
    font.save(dst)
  '';

  # Fallback metrics. Average advance is weighted by English letter frequency.
  metrics = ''
    import json, sys
    from fontTools.ttLib import TTFont

    FREQ = "etaoinshrdlcumwfgypbvkjxqz"
    WEIGHTS = [12.7, 9.1, 8.2, 7.5, 7.0, 6.7, 6.3, 6.1, 6.0, 4.3, 4.0, 2.8, 2.8, 2.4, 2.4,
               2.2, 2.0, 2.0, 1.9, 1.5, 1.0, 0.8, 0.15, 0.15, 0.1, 0.07]
    SPACE = 18.0

    def measure(font):
        upm = font["head"].unitsPerEm
        cmap = font.getBestCmap()
        hmtx = font["hmtx"]
        total = SPACE * hmtx[cmap[32]][0]
        weight = SPACE
        for ch, w in zip(FREQ, WEIGHTS):
            total += w * hmtx[cmap[ord(ch)]][0]
            weight += w
        hhea = font["hhea"]
        return {
            "upm": upm,
            "avg": total / weight / upm,
            "ascent": hhea.ascent / upm,
            "descent": -hhea.descent / upm,
            "gap": hhea.lineGap / upm,
        }

    out = []
    for spec in json.load(open(sys.argv[1])):
        web = spec["web"] if spec["web"].startswith("/") else sys.argv[2] + "/" + spec["web"]
        w, f = measure(TTFont(web)), measure(TTFont(spec["proxy"]))
        adjust = w["avg"] / f["avg"]
        out.append({
            "family": spec["family"] + " Fallback",
            "local": spec["local"],
            "sizeAdjust": round(adjust * 100, 2),
            "ascentOverride": round(w["ascent"] / adjust * 100, 2),
            "descentOverride": round(w["descent"] / adjust * 100, 2),
            "lineGapOverride": round(w["gap"] / adjust * 100, 2),
        })
    json.dump(out, open(sys.argv[3], "w"), indent=1)
  '';

  subsetCommands = lib.concatMapStringsSep "\n" (e: ''
    pyftsubset ${lib.escapeShellArg e.source} \
      --unicodes=${lib.escapeShellArg (lib.replaceStrings [ " " ] [ "" ] e.unicodeRange)} \
      --flavor=woff2 --layout-features='*' --name-IDs='*' --notdef-outline \
      --output-file="$out/${e.file}"
  '') (lib.filter (e: e ? source) entries ++ staticCuts);

  # Shared by finalize and guard: expand and compress a unicode-range string.
  rangeLib = ''
    def expand(text):
        points = set()
        for part in text.replace(" ", "").split(","):
            lo, _, hi = part[2:].partition("-")
            points.update(range(int(lo, 16), int(hi or lo, 16) + 1))
        return points

    def compress(points):
        runs, start, prev = [], None, None
        for p in sorted(points):
            if start is None:
                start = prev = p
            elif p == prev + 1:
                prev = p
            else:
                runs.append((start, prev))
                start = prev = p
        if start is not None:
            runs.append((start, prev))
        return ", ".join(
            f"U+{a:04X}" if a == b else f"U+{a:04X}-{b:04X}" for a, b in runs
        )

    # The code points the extended subsets add. A face declares one only if its file holds it.
    CHECKED = {0x2713, 0x2717, 0x160, 0x161, 0x17D, 0x17E}
  '';

  # Joins the fallback faces to the manifest and trims each face's unicode-range of checked
  # code points the file does not hold.
  finalize = rangeLib + ''
    import json, sys
    from fontTools.ttLib import TTFont

    manifest = json.load(open(sys.argv[1]))
    fallbacks = json.load(open(sys.argv[2]))
    for entry in manifest:
        cmap = TTFont(sys.argv[4] + "/" + entry["file"]).getBestCmap()
        points = expand(entry["unicodeRange"])
        entry["unicodeRange"] = compress(points - {c for c in CHECKED if c not in cmap})
    manifest += [dict(f, subset="fallback", file=None) for f in fallbacks]
    json.dump(manifest, open(sys.argv[3], "w"), separators=(",", ":"))
  '';

  # Finnish needs these in every latin slice. Every face must also hold each checked code
  # point it declares, the latin-ext slices included.
  guard = rangeLib + ''
    import glob, json, sys
    from fontTools.ttLib import TTFont

    need = (0xE4, 0xF6, 0xE5)
    bad = []
    for path in sorted(glob.glob(sys.argv[1] + "/*-latin-*.woff2")):
        if "-latin-ext-" in path:
            continue
        cmap = TTFont(path).getBestCmap()
        bad += [f"{path}: U+{c:04X}" for c in need if c not in cmap]
    for entry in json.load(open(sys.argv[1] + "/manifest.json")):
        if entry["file"] is None:
            continue
        cmap = TTFont(sys.argv[1] + "/" + entry["file"]).getBestCmap()
        declared = expand(entry["unicodeRange"]) & CHECKED
        bad += [
            f"{entry['file']} declares U+{c:04X} but lacks it"
            for c in sorted(declared) if c not in cmap
        ]
    if bad:
        sys.exit("missing code points:\n" + "\n".join(bad))
  '';

in
runCommand "jylhis-design-webfonts"
  {
    passthru.pins = {
      jost = jostVariableTgz;
      newsreader = newsreaderVariableTgz;
    };
    nativeBuildInputs = [ python ];
    SOURCE_DATE_EPOCH = "315532800";
    passAsFile = [
      "manifest"
      "guard"
      "finalize"
      "instance"
      "metrics"
      "fallbackSpec"
    ];
    inherit
      manifest
      guard
      finalize
      instance
      metrics
      fallbackSpec
      ;
  }
  ''
    mkdir -p "$out"
    ${subsetCommands}

    tar -xzf ${jostVariableTgz} -C "$TMPDIR" \
      package/files/jost-latin-wght-normal.woff2 package/files/jost-latin-ext-wght-normal.woff2
    cp "$TMPDIR/package/files/jost-latin-wght-normal.woff2" "$out/${jostVariable.file}"
    pyftsubset "$TMPDIR/package/files/jost-latin-ext-wght-normal.woff2" \
      --unicodes=${lib.escapeShellArg (lib.replaceStrings [ " " ] [ "" ] latinExtRange)} \
      --flavor=woff2 --layout-features='*' --name-IDs='*' --notdef-outline \
      --output-file="$out/jost-latin-ext-wght-normal.woff2"

    tar -xzf ${newsreaderVariableTgz} -C "$TMPDIR" package/files package/LICENSE
    ${newsreaderCommands}

    python3 -I "$metricsPath" "$fallbackSpecPath" "$out" "$TMPDIR/fallbacks.json"
    python3 -I "$finalizePath" "$manifestPath" "$TMPDIR/fallbacks.json" "$TMPDIR/manifest.json" "$out"
    cp "$TMPDIR/manifest.json" "$out/manifest.json"
    python3 -I "$guardPath" "$out"

    # OFL text: Jost ships it in its sources, Plex ships its own with the IBM
    # notice, and Fira Sans' sources carry none, so it reuses the OFL text from
    # Jost under the copyright line from the font's name table.
    ofl=${jost.src}/LICENSE.md
    notice() {
      python3 -I -c '
    import sys
    from fontTools.ttLib import TTFont
    print(TTFont(sys.argv[1])["name"].getDebugName(0))
    ' "$1"
    }
    { notice ${jost}/share/fonts/truetype/Jost-400-Book.ttf; echo; cat "$ofl"; } > "$out/LICENSE-jost.txt"
    { notice ${fira-sans}/share/fonts/truetype/FiraSans-Regular.ttf; echo; cat "$ofl"; } \
      > "$out/LICENSE-fira-sans.txt"
    cp "$TMPDIR/package/LICENSE" "$out/LICENSE-newsreader.txt"
    cp ${ibm-plex.mono.src}/LICENSE.txt "$out/LICENSE-ibm-plex.txt"
  ''
