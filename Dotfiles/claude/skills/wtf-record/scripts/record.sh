#!/usr/bin/env bash
# Record one side of a storyboard: the code with the bug, or the code with the fix.
#
#   record.sh STORYBOARD NAME TREE [SHOT-SCRAPER OPTIONS]   start the app from the checkout TREE
#   record.sh STORYBOARD NAME URL  [SHOT-SCRAPER OPTIONS]   film an app that is already running
#
# With a TREE, the storyboard's server: command uses $TREE, and its url: names the port.
# With a URL, the storyboard has no server:, and URL replaces its url:.
#
# Writes NAME/NAME.mp4, and everything the app and shot-scraper printed to NAME/record.log.
# The storyboard runs inside NAME/, so its own screenshots from two sides stay apart.
# Exits 1 with no video if the recording failed, 2 if it was not started, which leaves an earlier video alone.
set -Eeuo pipefail

SHOT_SCRAPER=shot-scraper@1.12
die() { echo "$*" >&2; exit 2; }
listeners() { lsof -nP -iTCP:"$port" -sTCP:LISTEN -t 2>/dev/null || true; }

[ $# -ge 3 ] || die "usage: record.sh STORYBOARD NAME TREE|URL [shot-scraper options]"
storyboard=$1 name=$2 target=$3
shift 3
[ -f "$storyboard" ] || die "no such storyboard: $storyboard"
[[ $name =~ ^[A-Za-z0-9_-]+$ ]] || die "NAME is letters, digits, - and _: $name"
for tool in uvx ffmpeg lsof; do command -v "$tool" >/dev/null || die "$tool is not installed"; done
mkdir -p "$name"
port=

if [[ $target =~ ^https?:// ]]; then
    ! grep -q '^server:' "$storyboard" || die "$storyboard starts its own server: give a checkout, or take server: out"
    grep -q '^url:' "$storyboard" || die "$storyboard has no top-level url: to replace"
    URL=$target awk '/^url:/ { print "url: \"" ENVIRON["URL"] "\""; next } { print }' "$storyboard" > "$name/storyboard.yml"
else
    [ -d "$target" ] || die "not a checkout or a URL: $target"
    # server: and the indented lines under it, without comments. If $TREE is not there, both sides film the same code.
    server=$(awk '/^[^ \t#-]/ { on = /^server:/ } on { sub(/(^|[ \t])#.*/, ""); print }' "$storyboard")
    [[ $server =~ \$\{?TREE ]] || die "the server: in $storyboard never uses \$TREE, so it would film the same code on both sides"
    # The port in a top-level url: such as http://localhost:3000/orders
    port=$(sed -nE 's#^url:[[:space:]]*["'\'']?https?://[^/:]+:([0-9]+).*#\1#p' "$storyboard")
    [ -n "$port" ] || die "$storyboard needs a top-level url: with a port, such as http://localhost:3000/"
    # shot-scraper films whatever answers, and exits 0, even when its own server could not start.
    held=$(listeners)
    [ -z "$held" ] || die "port $port is already in use by pid $(echo "$held" | paste -sd' ' -), and that is what would be filmed: use a free port"
    TREE=$(cd "$target" && pwd)
    export TREE
    cp "$storyboard" "$name/storyboard.yml"
fi

rm -f "$name/$name.webm" "$name/$name.mp4"
rc=0
(cd "$name" && uvx "$SHOT_SCRAPER" video storyboard.yml -o "$name.webm" --mp4 --fail "$@") > "$name/record.log" 2>&1 || rc=$?

# shot-scraper stops the command it ran, not that command's children. The port was free before, so
# what still holds it came from this run, and it would be filmed as the next side.
if [ -n "$port" ]; then
    for signal in "" TERM TERM KILL; do
        left=$(listeners)
        [ -n "$left" ] || break
        # shellcheck disable=SC2086 # one pid per word
        [ -z "$signal" ] || kill -"$signal" $left 2>/dev/null || true
        sleep 1
    done
    left=$(listeners)
    [ -z "$left" ] || echo "warning: pid $(echo "$left" | paste -sd' ' -) still holds port $port" >&2
fi

if [ "$rc" -ne 0 ] || [ ! -s "$name/$name.mp4" ]; then
    # A failed run leaves a short video that looks like a finished one.
    rm -f "$name/$name.webm" "$name/$name.mp4"
    tail -15 "$name/record.log" >&2
    echo "FAILED: no video. The whole log is $name/record.log" >&2
    exit 1
fi
rm -f "$name/$name.webm"
echo "$name/$name.mp4  $(ffprobe -v error -show_entries format=duration -of csv=p=0 "$name/$name.mp4")s"
