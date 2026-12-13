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
# Long enough that the label's centre is far outside its pill, in any font.
pill far "Kakapo recovery programme, Whenua Hou and Anchor Island" 60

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
cat > "$WORK/boxless.html" <<'EOF'
<!doctype html><body><div style="display:contents;overflow:hidden">
<p style="width:40px;border:1px solid;white-space:nowrap">far too long for this</p><p>Plain text</p></div></body>
EOF
# Clipped only sideways, so text below the window is reached by scrolling and text past its side is not.
for f in below beside; do
  at="left:20px;top:900px"; [ "$f" = beside ] && at="left:300px;top:20px"
  printf '%s\n' '<!doctype html><html><body style="margin:0;overflow-x:clip;font:40px sans-serif">' \
    "<div style=\"position:absolute;${at};white-space:nowrap\">a headline off the edge</div></body></html>" > "$WORK/$f.html"
done
# No <g>: a full-size background, then the pill, then its label, all siblings.
cat > "$WORK/flat.svg" <<'EOF'
<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 400 100" width="400" height="100">
  <rect width="400" height="100" fill="#f5f0e6"/>
  <rect x="20" y="30" width="120" height="30" rx="15" fill="#c33"/>
  <text x="35" y="50" font-family="sans-serif" font-size="16">Kakapo recovery programme</text>
</svg>
EOF
cat > "$WORK/twins.html" <<'EOF'
<!doctype html><html><body style="font:16px sans-serif">
<div style="position:relative;height:60px">
  <span style="position:absolute;left:10px;top:10px">write</span>
  <span style="position:absolute;left:22px;top:12px">write</span>
</div>
</body></html>
EOF
cat > "$WORK/skipped-geometry.html" <<'EOF'
<!doctype html><html><body style="font:16px sans-serif">
<div style="position:relative;height:40px">
  <div style="position:absolute;left:0;top:0;width:80px;overflow:hidden;text-overflow:ellipsis;white-space:nowrap">truncated on purpose with an ellipsis</div>
  <span style="position:absolute;left:100px;top:0">neighbour</span>
</div>
<pre style="width:200px;overflow-x:auto"><code style="display:block;background:#eee">a code line much wider than its scrolling box</code></pre>
</body></html>
EOF
# A whole page inside a scrolling shell is still checked: only text that runs past the
# scroller is hidden by it.
cat > "$WORK/shell.html" <<'EOF'
<!doctype html><html><body style="margin:0;font:16px sans-serif">
<main style="height:100vh;overflow-y:auto">
  <span style="display:inline-block;width:40px;background:#ddd;white-space:nowrap">a label far too long</span>
  <div style="position:relative;height:60px">
    <span style="position:absolute;left:10px;top:10px">first label</span>
    <span style="position:absolute;left:30px;top:14px">second label</span>
  </div>
</main>
</body></html>
EOF
cat > "$WORK/nested.html" <<'EOF'
<!doctype html><html><body style="font:16px sans-serif">
<div style="position:relative;height:40px">outer label<span style="position:absolute;left:0;top:0">inner label</span></div>
</body></html>
EOF
# The caption moves out of its pill only when READY resolves, after the load handlers ran.
cat > "$WORK/ready.html" <<'EOF'
<!doctype html><html><body style="margin:0;font:16px sans-serif">
<div style="position:absolute;left:20px;top:20px;width:200px;height:30px;background:#c33;white-space:nowrap">
  <span id="cap" style="position:relative;left:10px">caption</span></div>
<script>
window.READY = new Promise((ok) => setTimeout(() => {
  document.getElementById('cap').style.left = '310px'; ok();
}, 100));
</script>
</body></html>
EOF
printf '%s\n' '<!doctype html><html><body><p>never measured</p>' \
  '<script>window.READY = Promise.reject(new Error("asset failed"))</script></body></html>' > "$WORK/rejects.html"
mkdir "$WORK/locked" && cp "$WORK/rejects.html" "$WORK/locked/page.html"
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
check "text below the window on a page clipped only sideways passes" "0:all" "$(run "$WORK/below.html" 400x300)"
check "text past the side of that page is found" "1:overflow" "$(run "$WORK/beside.html" 400x300)"
check "a wrapper with no box hides nothing and clips nothing" "1:overflow" "$(run "$WORK/boxless.html" 400x300)"
check "text that fits its pill passes" "0:all" "$(run "$WORK/fits.svg" 400x100)"
check "text spilling out of its SVG pill is found" "1:overflow" "$(run "$WORK/spills.svg" 400x100)"
check "a label running far past its pill is still judged against the pill" \
  "1:overflow" "$(run "$WORK/far.svg" 400x100)"
check "a background drawn behind a flat SVG does not hide a label spilling from its pill" \
  "1:overflow" "$(run "$WORK/flat.svg" 400x100)"
check "two identical labels drawn over each other are an overlap, not a shadow" \
  "1:overlap" "$(run "$WORK/twins.html")"
check "a frame laid out once READY resolves is measured after it" \
  "1:overflow" "$(run "$WORK/ready.html")"
check "a READY that rejects is 'nothing checked', not a pass" "2:the" "$(run "$WORK/rejects.html")"
chmod 555 "$WORK/locked"
check "a probe that cannot be written is 'nothing checked', and Chrome never starts" \
  "2:cannot" "$(run "$WORK/locked/page.html")"
chmod 755 "$WORK/locked"
check "text hidden by an ellipsis or scrolled inside a painted child is not judged" \
  "0:all" "$(run "$WORK/skipped-geometry.html")"
check "text inside a scrolling shell is still judged" "1:overflow overlap" "$(run "$WORK/shell.html")"
check "a positioned child drawn over its parent's own text is an overlap" \
  "1:overlap" "$(run "$WORK/nested.html")"
cp "$WORK/fits.svg" "$WORK/unreadable.svg" && chmod 000 "$WORK/unreadable.svg"
check "a page that cannot be read is 'nothing checked', never a pass" \
  "2:cannot" "$(run "$WORK/unreadable.svg")"
chmod 644 "$WORK/unreadable.svg"
check "text spilling out of a fixed-width HTML box is found" "1:overflow" "$(run "$WORK/html-cases.html")"
check "text clipped by overflow:hidden is found" "1:overflow" "$(run "$WORK/clipped.html")"
check "two labels drawn over each other are found" "1:overlap" "$(run "$WORK/overlap.html")"
check "wrapped prose, scrolling code, ellipsis, a shadow and hidden text all pass" \
  "0:all" "$(run "$WORK/ordinary.html")"
check "the query reaches the page: frame 0 fits" "0:all" "$(run "$WORK/film.html?t=0")"
check "the query reaches the page: at frame 1 the caption has left its pill" \
  "1:overflow" "$(run "$WORK/film.html?t=1")"
check "a browser that is not there is 'nothing checked', never a pass" \
  "2:no" "$(CHROME=/nonexistent/chrome run "$WORK/fits.svg")"
printf '#!/bin/sh\necho "it crashed" >&2; exit 133\n' > "$WORK/crash" && chmod +x "$WORK/crash"
rc=0; out=$(CHROME="$WORK/crash" "$FIT" "$WORK/fits.svg") || rc=$?
check "a browser that crashes is 'nothing checked', with its exit status and stderr" \
  "2:1:1" "$rc:$(grep -c 'Chrome exited 133' <<<"$out"):$(grep -c 'chrome: it crashed' <<<"$out")"
check "every 'nothing checked' report ends on that line" "nothing was checked" "$(tail -1 <<<"$out" | grep -o 'nothing was checked$')"
printf '%s\n' '<!doctype html><html><body><p>stuck</p>' \
  '<script>addEventListener("load", () => { for (;;) {} })</script></body></html>' > "$WORK/stuck.html"
check "a page that never yields is 'nothing checked' once the time limit passes" \
  "2:Chrome" "$(TEXT_FIT_TIMEOUT=3 run "$WORK/stuck.html")"
check "no probe file is left beside the page" "0" "$(find "$WORK" -name '.text-fit-probe*' | wc -l | tr -d ' ')"
rc=0; "$FIT" >/dev/null 2>&1 || rc=$?
check "no argument is a usage error" "64" "$rc"
rc=0; "$FIT" "$WORK/fits.svg" big >/dev/null 2>&1 || rc=$?
check "a malformed size is a usage error" "64" "$rc"

[ "$failures" -eq 0 ] || { echo "$failures check(s) failed" >&2; exit 1; }
echo "all checks passed"
