#!/usr/bin/env bash
# Render a page or SVG in headless Chrome and report text that does not fit (text-fit.js).
#
# Usage:
#   text-fit.sh <file.html|file.svg>[?query] [WIDTHxHEIGHT]
#
# The query reaches the page, so a seekable film holds a frame: index.html?t=3.4. The size
# is the window, 1280x1400 unless given.
#
# Exit status (every exit-2 line ends "nothing was checked"):
#   0  every piece of text fits
#   1  findings, one per line on stdout
#   2  the probe could not run -- no Chrome, no report came back, the page's READY rejected,
#      or a step here failed -- so nothing was checked
#  64  called wrongly, or jq is missing
#
# CHROME names the browser binary where it is not found on its own.

set -Eeuo pipefail
# Any step failing unexpectedly is "nothing was checked", never exit 1, which means findings.
# ERR does not fire on a failed redirect of a { } group, so the probe write checks its own.
trap 'echo "text-fit.sh failed at line $LINENO; nothing was checked"; exit 2' ERR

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
[ -n "$chrome" ] || { echo "no Chrome found, set CHROME; nothing was checked"; exit 2; }
[ -x "$chrome" ] || command -v "$chrome" >/dev/null 2>&1 ||
  { echo "no Chrome at $chrome; nothing was checked"; exit 2; }

# The probe sits beside the page so its relative scripts, images and fonts still load.
dir=$(cd "$(dirname "$target")" && pwd)
probe="$dir/.text-fit-probe.$$.html"
err=$(mktemp)
trap 'rm -f "$probe" "$err"' EXIT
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
  let failed = null;
  try { await document.fonts.ready; if (window.READY) await window.READY; } catch (e) { failed = 'window.READY rejected: ' + e; }
  setTimeout(() => {
    let out;
    try { out = JSON.stringify(failed ? { error: failed } : window.textFit()); } catch (e) { out = JSON.stringify({ error: String(e) }); }
    const pre = document.createElement('pre');
    pre.id = 'text-fit-report';
    pre.textContent = btoa(unescape(encodeURIComponent(out)));
    document.body.appendChild(pre);
  }, 300);
});
</script>
EOF
} > "$probe" || { echo "cannot write the probe beside the page in $dir; nothing was checked"; exit 2; }

rc=0
dom=$("$chrome" --headless=new --disable-gpu --no-first-run --hide-scrollbars \
  --window-size="${size/x/,}" --virtual-time-budget=5000 \
  --dump-dom "file://$probe$query" 2>"$err" || exit $?) || rc=$?   # inner ||: keep Chrome's own status from the ERR trap
b64=$(printf '%s' "$dom" | sed -n 's:.*<pre id="text-fit-report">\([A-Za-z0-9+/=]*\)</pre>.*:\1:p' | head -1)
if [ -z "$b64" ]; then
  # Chrome's stderr is noisy, so only its tail, and only here.
  tail -n 5 "$err" | sed 's/^/  chrome: /'
  echo "no report came back from the page (Chrome exited $rc); nothing was checked"
  exit 2
fi
report=$(printf '%s' "$b64" | base64 --decode)

if printf '%s' "$report" | jq -e 'type == "object"' >/dev/null; then
  echo "the probe failed in the page: $(printf '%s' "$report" | jq -r .error); nothing was checked"; exit 2
fi
count=$(printf '%s' "$report" | jq length)
[ "$count" -gt 0 ] || { echo "all text fits"; exit 0; }
printf '%s' "$report" | jq -r '.[] | "\(.kind)  \(.message)"'
exit 1
