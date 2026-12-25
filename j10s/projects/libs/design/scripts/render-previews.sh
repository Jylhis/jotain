#!/usr/bin/env bash
# render-previews.sh: render components/*/preview.html to PNG with headless Chrome.
set -euo pipefail

name=render-previews.sh
design=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)

usage() {
  cat <<USAGE
$name: render component previews to PNGs cropped to the content height, desktop (1100px) and phone (360px)
side by side, one image per component and context.

Usage: $name [-h | --help] [--version] [-m CONTEXTS] [-O DIR] [Component...]

Options:
  -m, --mode CONTEXTS  comma list of light, dark, light-contrast, dark-contrast, or "all"
                       (default: light,dark). The contrast contexts set data-contrast="more".
  -O, --out DIR        image directory (default: \${TMPDIR:-/tmp}/design-previews)
  -h, --help           print this text
      --version        print the design system version

With no Component, every components/*/preview.html is rendered. Images are named
<Component>-<context>.png. CHROME overrides the browser command (default google-chrome).
USAGE
}

usage_error() {
  echo "$name: $1" >&2
  echo "Usage: $name [-h | --help] [--version] [-m CONTEXTS] [-O DIR] [Component...]" >&2
  exit 2
}

modes=light,dark
out=
names=()
while [ $# -gt 0 ]; do
  case $1 in
    -h | --help) usage; exit 0 ;;
    --version) sed -n 's/^  "version": "\(.*\)",$/\1/p' "$design/package.json"; exit 0 ;;
    -m | --mode | -O | --out)
      [ $# -ge 2 ] || usage_error "$1 needs a value"
      case $2 in -*) usage_error "$1 needs a value, not the option $2" ;; esac
      if [ "$1" = -m ] || [ "$1" = --mode ]; then modes=$2; else out=$2; fi
      shift 2 ;;
    -*) usage_error "unknown option: $1" ;;
    *) names+=("$1"); shift ;;
  esac
done

[ "$modes" = all ] && modes=light,dark,light-contrast,dark-contrast
IFS=, read -r -a mode_list <<<"$modes"
[ ${#mode_list[@]} -gt 0 ] || usage_error "no context given"
for m in "${mode_list[@]}"; do
  case $m in
    light | dark | light-contrast | dark-contrast) ;;
    *) usage_error "unknown context: $m" ;;
  esac
done

out=${out:-${TMPDIR:-/tmp}/design-previews}
chrome=${CHROME:-google-chrome}
command -v magick >/dev/null || { echo "$name: magick (ImageMagick) is required to crop the images" >&2; exit 1; }
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
trap 'exit 130' INT
trap 'exit 143' TERM
mkdir -p "$out"

if [ ${#names[@]} -eq 0 ]; then
  for d in "$design"/components/*/; do
    [ -f "$d/preview.html" ] && names+=("$(basename "$d")")
  done
fi
for n in "${names[@]}"; do
  [[ $n =~ ^[A-Za-z0-9][A-Za-z0-9_-]*$ ]] || usage_error "not a component name: $n"
  [ -f "$design/components/$n/preview.html" ] || usage_error "no preview for component: $n"
done

[ -d "$design/node_modules/react" ] || (cd "$design" && bun install --frozen-lockfile >/dev/null)
(cd "$design" && bun scripts/generate.mjs >/dev/null && bun scripts/make-bundle.mjs --out "$work/_ds_bundle.js" >/dev/null)
cat >"$work/react-entry.js" <<JS
import * as React from "$design/node_modules/react/index.js";
import * as ReactDOM from "$design/node_modules/react-dom/client.js";
window.React = React; window.ReactDOM = ReactDOM;
JS
bun build "$work/react-entry.js" --format=iife --define 'process.env.NODE_ENV="production"' \
  --outfile "$work/react-global.js" >/dev/null

run_chrome() {
  "$chrome" --headless=new --no-sandbox --disable-gpu --hide-scrollbars \
    --allow-file-access-from-files --user-data-dir="$work/profile" \
    --virtual-time-budget=4000 "$@" 2>"$work/chrome.log" \
    || { echo "$name: chrome failed" >&2; tail -5 "$work/chrome.log" >&2; exit 1; }
}

count=0
for n in "${names[@]}"; do
  for mode in "${mode_list[@]}"; do
    attrs="data-mode=\"${mode%-contrast}\""
    case $mode in *-contrast) attrs="$attrs data-contrast=\"more\"" ;; esac
    base="$work/$n-$mode"
    {
      printf '<!doctype html><html %s><head><meta charset="utf-8">\n' "$attrs"
      printf '<meta name="viewport" content="width=device-width, initial-scale=1">\n'
      printf '<link rel="stylesheet" href="file://%s/styles.css">\n' "$design"
      printf '<script src="react-global.js"></script><script src="_ds_bundle.js"></script></head><body>\n'
      cat "$design/components/$n/preview.html"
      printf '</body></html>\n'
    } >"$base.inner.html"
    # The outer page sizes both frames to the height in its hash and reports the content height
    # of the taller one in its title. Content that depends on vh (min-height: 40vh) changes with
    # the frame, so the height is measured again at the new size until it settles.
    cat >"$base.html" <<HTML
<!doctype html><html><body style="margin:0;background:#888;display:flex;gap:20px;align-items:flex-start">
<iframe src="$n-$mode.inner.html" style="border:0;width:1100px"></iframe>
<iframe src="$n-$mode.inner.html" style="border:0;width:360px"></iframe>
<script>
const frames = [...document.querySelectorAll("iframe")];
const start = Number(location.hash.slice(1)) || 600;
frames.forEach((x) => (x.style.height = start + "px"));
addEventListener("load", () => setTimeout(() => {
  const h = Math.max(...frames.map(
    (x) => Math.ceil(x.contentDocument.documentElement.getBoundingClientRect().height)));
  document.title = "H=" + h;
}, 800));
</script>
</body></html>
HTML
    # Start from a 900px viewport. A page whose height grows faster than its frame (several
    # 40vh sections) has no fixed point: it keeps the height measured at 900px, which clips
    # only the empty tail of its vh minimums.
    height=900
    first=
    first_content=
    stable=0
    for _ in 1 2 3 4; do
      measured=$(run_chrome --window-size="1480,$height" --dump-dom "file://$base.html#$height" \
        | sed -n 's/.*<title>H=\([0-9]*\)<\/title>.*/\1/p' | head -1)
      [ -n "$measured" ] || { echo "$name: could not measure $n $mode" >&2; exit 1; }
      [ "$measured" -ge 1 ] && [ "$measured" -le 30000 ] \
        || { echo "$name: implausible height $measured for $n $mode" >&2; exit 1; }
      # Headless Chrome has a minimum window height: below about 150px the viewport is smaller
      # than the window and the screenshot shows the grey outer page under a clipped preview.
      content=$measured
      [ "$measured" -lt 150 ] && measured=150
      first=${first:-$measured}
      first_content=${first_content:-$content}
      stable=$((measured - height < 2 && height - measured < 2))
      height=$measured
      [ "$stable" = 1 ] && break
    done
    if [ "$stable" != 1 ]; then
      height=$first
      content=$first_content
      echo "$name: $n $mode depends on the viewport height; using the 900px measure, $height" >&2
    fi
    run_chrome --window-size="1480,$height" --screenshot="$out/$n-$mode.png" "file://$base.html#$height" >/dev/null
    [ -s "$out/$n-$mode.png" ] || { echo "$name: no image written for $n $mode" >&2; exit 1; }
    # The window has a 150px floor; the image keeps only the measured content height.
    if [ "$content" -lt "$height" ]; then
      magick "$out/$n-$mode.png" -crop "x${content}+0+0" +repage "$out/$n-$mode.png"
    fi
    count=$((count + 1))
  done
done
echo "ok: $count images in $out"
