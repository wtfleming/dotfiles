#!/usr/bin/env bash
# Exercise wtf-record's record.sh with a stand-in uvx that serves the checkout the way
# shot-scraper does, and "films" it by saving what the port answers.
#
# Its failure modes are the old code filmed as the fix, because something else held the port or the
# storyboard never named the checkout, and a failed recording that looks like a finished one.

set -Eeuo pipefail

RECORD="$(cd "$(dirname "$0")/.." && pwd)/skills/wtf-record/scripts/record.sh"
WORK="$(mktemp -d)"
PORT=$(python3 -c 'import socket; s = socket.socket(); s.bind(("", 0)); print(s.getsockname()[1])')
HELD=
# shellcheck disable=SC2329 # run by the trap
cleanup() { [ -z "$HELD" ] || kill "$HELD" 2>/dev/null || true; rm -rf "$WORK"; }
trap cleanup EXIT
cd "$WORK"
mkdir bin old new
echo old > old/index.html
echo new > new/index.html
failures=0

# Like shot-scraper, it stops the command it started and not that command's children.
cat > bin/uvx <<'PY'
#!/usr/bin/env python3
import re, subprocess, sys, time, urllib.request
story = open(sys.argv[3]).read()
out = sys.argv[sys.argv.index("-o") + 1]
field = lambda k: (re.search(rf'^{k}: *(?:"(.*)"|(.*))$', story, re.M) or [""])[0].partition(": ")[2].strip('"')
server = field("server") and subprocess.Popen(["sh", "-c", field("server")])
try:
    for _ in range(50):
        try:
            page = urllib.request.urlopen(field("url")).read()
            break
        except OSError:
            time.sleep(0.1)
    else:
        sys.exit("nothing answered")
    open(out, "wb").write(page)
    if "FAIL" in story:
        sys.exit("a step failed")
    open(out.replace(".webm", ".mp4"), "wb").write(page)
finally:
    if server:
        server.terminate()
PY
printf '#!/bin/sh\necho 3.0\n' > bin/ffprobe
printf '#!/bin/sh\nexit 0\n' > bin/ffmpeg
chmod +x bin/*
export PATH="$WORK/bin:$PATH"

cat > story.yml <<YML
server: python3 -m http.server $PORT --directory "\$TREE"; true
url: http://localhost:$PORT/
YML
# shellcheck disable=SC2016 # the storyboard's own $TREE
{
sed 's/"\$TREE"/new/' story.yml > fixed-tree.yml
{ echo '# uses $TREE'; cat fixed-tree.yml; } > commented.yml
{ echo 'sh: ls "$TREE"'; cat fixed-tree.yml; } > seed-only.yml
}
{ cat story.yml; echo '# FAIL'; } > failing.yml
grep -v '^server' story.yml > noserver.yml

# check LABEL STATUS FILMED ARGS...: FILMED is what is in the video, or "none".
check() {
  local label=$1 status=$2 filmed=$3 rc=0 out got
  shift 3
  out=$("$RECORD" "$@" 2>&1) || rc=$?
  got=$(cat "$2/$2.mp4" 2>/dev/null || cat "$2/$2.webm" 2>/dev/null || echo none)
  if [ "$rc:$got" = "$status:$filmed" ]; then
    echo "  ok    $label"
  else
    printf '  FAIL  %s: expected %s:%s, got %s:%s\n%s\n' "$label" "$status" "$filmed" "$rc" "$got" "$out" >&2
    failures=$((failures + 1))
  fi
}

check "the old code" 0 old story.yml before old
check "the new code, after a server that outlives its wrapper" 0 new story.yml after new
check "a failed run removes the earlier video and its own" 1 none failing.yml after new
check "a storyboard that names one checkout" 2 none fixed-tree.yml side old
check "a storyboard that only seeds from the checkout" 2 none seed-only.yml side old
check "a storyboard that only mentions TREE in a comment" 2 none commented.yml side old

python3 -m http.server "$PORT" --directory old >/dev/null 2>&1 &
HELD=$!
for _ in $(seq 50); do curl -fs "http://localhost:$PORT/" >/dev/null && break; sleep 0.1; done
check "a port that is already in use" 2 old story.yml before new
check "an app that is already running" 0 old noserver.yml running "http://localhost:$PORT/"
check "a URL for a storyboard with a server" 2 none story.yml side "http://localhost:$PORT/"
if kill -0 "$HELD" 2>/dev/null; then
  echo "  ok    a server it did not start is left alone"
else
  echo "  FAIL  it stopped a server it did not start" >&2
  failures=$((failures + 1))
fi

[ "$failures" -eq 0 ] || { echo "$failures failed" >&2; exit 1; }
echo "record.sh: all passed"
