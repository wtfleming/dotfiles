#!/usr/bin/env bash
# Exercise text-fit.sh against small pages in a real headless Chrome.
#
# Its failure modes are text that spills or collides passing as clean, a probe that never
# ran reading as "all text fits", and ordinary layout -- wrapped paragraphs, scrolling code,
# deliberate truncation -- reported as a defect until nobody reads the output.

set -Eeuo pipefail

FIT="$(cd "$(dirname "$0")/.." && pwd)/scripts/text-fit.sh"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT
failures=0

check() {
  local label=$1 expected=$2 actual=$3
  if [ "$expected" = "$actual" ]; then
    echo "  ok    $label"
  else
    echo "  FAIL  $label: expected '$expected', got '$actual'" >&2
    failures=$((failures + 1))
  fi
}

# Exit status, then the first word of each finding line.
run() {
  local rc=0 out
  out=$("$FIT" "$@") || rc=$?
  echo "$rc:$(printf '%s\n' "$out" | awk '{print $1}' | sort -u | tr '\n' ' ' | sed 's/ $//')"
}

pill() {  # pill NAME LABEL WIDTH
  cat > "$WORK/$1.svg" <<EOF
<?xml version="1.0"?>
<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 400 100" width="400" height="100">
  <rect width="400" height="100" fill="#f5f0e6"/>
  <g><rect x="20" y="30" width="$3" height="30" rx="15" fill="#c33"/>
  <text x="35" y="50" font-family="sans-serif" font-size="16">$2</text></g>
</svg>
EOF
}
pill fits "Kakapo" 120
pill spills "Kakapo recovery programme" 120

cat > "$WORK/html-cases.html" <<'EOF'
<!doctype html><html><body style="margin:20px;font:16px sans-serif">
<span style="display:inline-block;width:40px;background:#ddd;white-space:nowrap">a label far too long</span>
</body></html>
EOF
cat > "$WORK/clipped.html" <<'EOF'
<!doctype html><html><body style="font:16px sans-serif">
<div style="width:60px;overflow:hidden;white-space:nowrap">clipped away at the edge</div>
</body></html>
EOF
cat > "$WORK/ordinary.html" <<'EOF'
<!doctype html><html><body style="font:16px/1.2 sans-serif;margin:20px">
<div style="background:#f5f5f5;border:1px solid #ccc;padding:12px;width:300px">
  <h2 style="margin:0 0 8px">A card heading</h2>
  <p style="margin:0">A paragraph long enough to wrap over several lines inside the card,
  with <a href="#">a link</a> and <b>bold text</b> sitting inline beside it.</p>
</div>
<pre style="width:200px;overflow-x:auto;background:#eee">a code line much wider than its scrolling box, on purpose</pre>
<div style="width:80px;overflow:hidden;text-overflow:ellipsis;white-space:nowrap;background:#eee">truncated on purpose with an ellipsis</div>
<div style="position:relative;height:40px">
  <span style="position:absolute;left:0;top:0;color:#000">Shadowed</span>
  <span style="position:absolute;left:1px;top:1px;color:#999">Shadowed</span>
  <span style="position:absolute;left:200px;top:0;opacity:0;width:10px;overflow:hidden;white-space:nowrap">hidden for now, and too long</span>
</div>
</body></html>
EOF
cat > "$WORK/overlap.html" <<'EOF'
<!doctype html><html><body style="font:16px sans-serif">
<div style="position:relative;height:60px">
  <span style="position:absolute;left:10px;top:10px">first label</span>
  <span style="position:absolute;left:30px;top:14px">second label</span>
</div>
</body></html>
EOF
for f in offframe scrolls; do
  clip=""; [ "$f" = offframe ] && clip="overflow:hidden;"
  printf '%s\n' "<!doctype html><html><body style=\"margin:0;height:100%;${clip}font:40px sans-serif\">" \
    '<div style="position:absolute;left:300px;top:20px;white-space:nowrap">a headline off the edge</div></body></html>' \
    > "$WORK/$f.html"
done
# A film holding a frame from ?t: at t=1 its caption has slid out of the pill.
cat > "$WORK/film.html" <<'EOF'
<!doctype html><html><body style="margin:0;font:16px sans-serif">
<div style="position:absolute;left:20px;top:20px;width:200px;height:30px;background:#c33;white-space:nowrap">
  <span id="cap" style="position:relative;left:10px">caption</span></div>
<script>
addEventListener('load', () => {
  const t = Number(new URLSearchParams(location.search).get('t') || 0);
  document.getElementById('cap').style.left = (10 + t * 300) + 'px';
});
</script>
</body></html>
EOF

check "text running off a clipping frame is found" "1:overflow" "$(run "$WORK/offframe.html" 400x300)"
check "the same text on a page that scrolls is not judged against the window" \
  "0:all" "$(run "$WORK/scrolls.html" 400x300)"
check "text that fits its pill passes" "0:all" "$(run "$WORK/fits.svg" 400x100)"
check "text spilling out of its SVG pill is found" "1:overflow" "$(run "$WORK/spills.svg" 400x100)"
check "text spilling out of a fixed-width HTML box is found" "1:overflow" "$(run "$WORK/html-cases.html")"
check "text clipped by overflow:hidden is found" "1:overflow" "$(run "$WORK/clipped.html")"
check "two labels drawn over each other are found" "1:overlap" "$(run "$WORK/overlap.html")"
check "wrapped prose, scrolling code, ellipsis, a shadow and hidden text all pass" \
  "0:all" "$(run "$WORK/ordinary.html")"
check "the query reaches the page: frame 0 fits" "0:all" "$(run "$WORK/film.html?t=0")"
check "the query reaches the page: at frame 1 the caption has left its pill" \
  "1:overflow" "$(run "$WORK/film.html?t=1")"
check "a browser that cannot run is 'nothing checked', never a pass" \
  "2:no" "$(CHROME=/nonexistent/chrome run "$WORK/fits.svg")"
check "no probe file is left beside the page" "0" "$(find "$WORK" -name '.text-fit-probe*' | wc -l | tr -d ' ')"
rc=0; "$FIT" >/dev/null 2>&1 || rc=$?
check "no argument is a usage error" "64" "$rc"
rc=0; "$FIT" "$WORK/fits.svg" big >/dev/null 2>&1 || rc=$?
check "a malformed size is a usage error" "64" "$rc"

[ "$failures" -eq 0 ] || { echo "$failures check(s) failed" >&2; exit 1; }
echo "all checks passed"
