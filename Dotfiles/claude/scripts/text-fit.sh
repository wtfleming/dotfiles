#!/usr/bin/env bash
# Render a page or SVG in headless Chrome and report text that does not fit (text-fit.js).
#
# Usage:
#   text-fit.sh <file.html|file.svg>[?query] [WIDTHxHEIGHT]
#
# The query reaches the page, so a seekable film holds a frame: index.html?t=3.4. The size
# is the window, 1280x1400 unless given.
#
# Exit status:
#   0  every piece of text fits
#   1  findings, one per line on stdout
#   2  the probe could not run -- no Chrome, or no report came back -- so nothing was checked
#  64  called wrongly, or jq is missing
#
# CHROME names the browser binary where it is not found on its own.

set -Eeuo pipefail

[ $# -ge 1 ] && [ $# -le 2 ] || { echo "usage: text-fit.sh <file.html|file.svg>[?query] [WIDTHxHEIGHT]" >&2; exit 64; }
command -v jq >/dev/null 2>&1 || { echo "error: jq is not on PATH" >&2; exit 64; }
target=${1%%\?*} query=""
[ "$target" = "$1" ] || query="?${1#*\?}"
size=${2:-1280x1400}
[[ $size =~ ^[0-9]+x[0-9]+$ ]] || { echo "error: size must be WIDTHxHEIGHT, got $size" >&2; exit 64; }
[ -f "$target" ] || { echo "error: no such file: $target" >&2; exit 64; }

chrome=${CHROME:-}
if [ -z "$chrome" ]; then
  for c in "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome" google-chrome google-chrome-stable chromium chromium-browser; do
    if [ -x "$c" ] || command -v "$c" >/dev/null 2>&1; then chrome=$c; break; fi
  done
fi
[ -n "$chrome" ] || { echo "no Chrome found; set CHROME. Nothing was checked."; exit 2; }

# The probe sits beside the page so its relative scripts, images and fonts still load.
dir=$(cd "$(dirname "$target")" && pwd)
probe="$dir/.text-fit-probe.$$.html"
trap 'rm -f "$probe"' EXIT
{
  case $target in
    *.svg) echo '<!doctype html><html><body style="margin:0">'
           sed -e 's/<?xml[^>]*?>//' -e 's/<!DOCTYPE[^>]*>//' "$target"
           echo '</body></html>' ;;
    *) cat "$target" ;;
  esac
  echo '<script>'
  cat "$(dirname "$0")/text-fit.js"
  # Measure after fonts, after a film's READY promise, and after the page's own load work.
  # The report is base64 so --dump-dom's HTML escaping cannot touch it.
  cat <<'EOF'
addEventListener('load', async () => {
  try { await document.fonts.ready; if (window.READY) await window.READY; } catch (e) {}
  setTimeout(() => {
    let out;
    try { out = JSON.stringify(window.textFit()); } catch (e) { out = JSON.stringify({ error: String(e) }); }
    const pre = document.createElement('pre');
    pre.id = 'text-fit-report';
    pre.textContent = btoa(unescape(encodeURIComponent(out)));
    document.body.appendChild(pre);
  }, 300);
});
</script>
EOF
} > "$probe"

dom=$("$chrome" --headless=new --disable-gpu --no-first-run --hide-scrollbars \
  --window-size="${size/x/,}" --virtual-time-budget=5000 \
  --dump-dom "file://$probe$query" 2>/dev/null) || true
b64=$(printf '%s' "$dom" | sed -n 's:.*<pre id="text-fit-report">\([A-Za-z0-9+/=]*\)</pre>.*:\1:p' | head -1)
[ -n "$b64" ] || { echo "no report came back from the page; nothing was checked"; exit 2; }
report=$(printf '%s' "$b64" | base64 --decode)

if printf '%s' "$report" | jq -e 'type == "object"' >/dev/null; then
  echo "the probe failed in the page: $(printf '%s' "$report" | jq -r .error)"; exit 2
fi
[ "$(printf '%s' "$report" | jq length)" -gt 0 ] || { echo "all text fits"; exit 0; }
printf '%s' "$report" | jq -r '.[] |
  if .kind == "overflow" then "overflow  \"\(.text)\" spills \(.by)px out of \(.where)"
  else "overlap   \"\(.text)\" crosses \"\(.with)\" in \(.where)" end'
exit 1
