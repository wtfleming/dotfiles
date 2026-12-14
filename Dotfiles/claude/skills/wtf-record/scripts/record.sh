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
[[ $name =~ ^[A-Za-z0-9_][A-Za-z0-9_-]*$ ]] || die "NAME is letters, digits, - and _, and does not start with -: $name"
[ ! -e "$name" ] || [ -d "$name" ] || die "$name is a file, and the recording needs a folder of that name"
for tool in uvx ffmpeg lsof; do command -v "$tool" >/dev/null || die "$tool is not installed"; done
mkdir -p "$name"
port='' lock='' job='' recording=''

# shellcheck disable=SC2329 # run by the trap
cleanup() {
    trap '' INT TERM HUP  # a second Ctrl-C would leave the server and the video behind
    if [ -n "$job" ]; then
        # shot-scraper stops the command it ran, not that command's children. They are all in its process group.
        kill -TERM -- "-$job" 2>/dev/null || true
        for _ in 1 2 3 4 5 6 7 8 9 10; do
            kill -0 -- "-$job" 2>/dev/null || break
            sleep 0.3
        done
        kill -KILL -- "-$job" 2>/dev/null || true
    fi
    # A failed or interrupted run leaves a short video that looks like a finished one.
    [ -z "$recording" ] || rm -f "$name/$name.webm" "$name/$name.mp4"
    [ -z "$lock" ] || rm -rf "$lock"
}
trap cleanup EXIT
trap 'exit 130' INT
trap 'exit 143' TERM HUP

if [[ $target =~ ^https?:// ]]; then
    ! grep -q '^server:' "$storyboard" || die "$storyboard starts its own server: give a checkout, or take server: out"
    grep -q '^url:' "$storyboard" || die "$storyboard has no top-level url: to replace"
    URL=$target awk '/^url:/ { print "url: \"" ENVIRON["URL"] "\""; next } { print }' "$storyboard" > "$name/storyboard.new"
    mv "$name/storyboard.new" "$name/storyboard.yml"  # the storyboard may be this file
else
    [ -d "$target" ] || die "not a checkout or a URL: $target"
    # server: and the indented lines under it, without comments. If $TREE is not there, both sides film the same code.
    server=$(awk '/^[^ \t#-]/ { on = /^server:/ } on { sub(/(^|[ \t])#.*/, ""); print }' "$storyboard")
    [[ $server =~ \$\{?TREE([^A-Za-z0-9_]|$) ]] || die "the server: in $storyboard never uses \$TREE, so it would film the same code on both sides"
    # The port in a top-level url: such as http://localhost:3000/orders. On another host, both sides would be the same app.
    port=$(sed -nE 's#^url:[[:space:]]*["'\'']?https?://(localhost|[A-Za-z0-9.-]+\.localhost|127\.[0-9.]+|0\.0\.0\.0):([0-9]+)([/?"'\''[:space:]\#].*)?$#\2#p' "$storyboard")
    [ -n "$port" ] || die "$storyboard needs a top-level url: on this machine with a port, such as http://localhost:3000/"
    # Two runs at once would both find the port free, and one would film the other's server.
    if ! mkdir "${TMPDIR:-/tmp}/wtf-record-$port" 2>/dev/null; then
        other=$(cat "${TMPDIR:-/tmp}/wtf-record-$port/pid" 2>/dev/null || true)
        if [ -z "$other" ] || kill -0 "$other" 2>/dev/null; then
            die "another recording is using port $port: wait for it, or delete ${TMPDIR:-/tmp}/wtf-record-$port if there is none"
        fi
    fi
    lock=${TMPDIR:-/tmp}/wtf-record-$port
    echo $$ > "$lock/pid"
    # shot-scraper films whatever answers, and exits 0, even when its own server could not start.
    held=$(listeners)
    [ -z "$held" ] || die "port $port is already in use by pid $(echo "$held" | paste -sd' ' -), and that is what would be filmed: use a free port"
    TREE=$(cd "$target" && pwd)
    export TREE
    [ "$storyboard" -ef "$name/storyboard.yml" ] || cp "$storyboard" "$name/storyboard.yml"
fi

rm -f "$name/$name.webm" "$name/$name.mp4"
recording=1
rc=0
set -m  # gives the job a process group of its own
(cd "$name" && exec uvx "$SHOT_SCRAPER" video storyboard.yml -o "$name.webm" --mp4 --fail "$@") < /dev/null > "$name/record.log" 2>&1 &
job=$!
set +m
wait "$job" || rc=$?

if [ "$rc" -ne 0 ] || [ ! -s "$name/$name.mp4" ]; then
    tail -15 "$name/record.log" >&2
    echo "FAILED: no video. The whole log is $name/record.log" >&2
    exit 1
fi
recording=
rm -f "$name/$name.webm"
cleanup
job='' lock=''
left=
[ -z "$port" ] || left=$(listeners)
[ -z "$left" ] || echo "warning: pid $(echo "$left" | paste -sd' ' -) holds port $port and was not started by this recording, or detached from it: stop it before the next side" >&2
echo "$name/$name.mp4  $(ffprobe -v error -show_entries format=duration -of csv=p=0 "$name/$name.mp4")s"
