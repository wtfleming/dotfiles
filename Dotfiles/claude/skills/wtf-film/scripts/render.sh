#!/usr/bin/env bash
# Render film.py with several Blenders at once and join the frames into a video.
#
#   render.sh OUT.mp4 [--audio mix.wav] [--scale 50] [--size 1920x1080] [--jobs 3]
#   render.sh OUT.mp4 --check          one frame alone and after others: they must match
#   render.sh OUT.mp4 --rehearse       draws nothing: checks what the film's watch() and acts() name, and writes
#                                      sounds.json. Exit 1: a fault. Exit 2: nothing to check
#
# Run it in the folder that has film.py. An existing OUT is kept under a number, never written over.
# Frames and logs go to a new folder in frames/<OUT's name>/, which is emptied first, so no frame of an older cut
# can slip in (--check has its own).
# BLENDER names another Blender.
set -Eeuo pipefail

die() { echo "$*" >&2; exit 2; }
out='' audio='' scale=100 size=1920x1080 jobs=3 check=0 rehearse=0
while [ $# -gt 0 ]; do
    case $1 in
        --audio|--scale|--size|--jobs) [ -n "${2:-}" ] || die "$1 needs a value"; printf -v "${1#--}" '%s' "$2"; shift 2 ;;
        --check) check=1; shift ;;
        --rehearse) rehearse=1; shift ;;
        -*) die "unknown flag $1" ;;
        *) [ -z "$out" ] || die "one output file, not also $1"; out=$1; shift ;;
    esac
done
[ -n "$out" ] || die "usage: render.sh OUT.mp4 [--audio mix.wav] [--scale 50] [--size WxH] [--jobs 3] [--check | --rehearse]"
[[ $out == *.mp4 ]] || die "the output must end in .mp4: $out"
[ -d "$(dirname "$out")" ] || die "no such folder: $(dirname "$out")"
[ "$check$rehearse" != 11 ] || die "--check or --rehearse, one at a time"
[[ $jobs =~ ^[1-9][0-9]*$ ]] || die "--jobs needs a number: $jobs"
[ -f film.py ] || die "no film.py here"
[ -z "$audio" ] || [ -f "$audio" ] || die "no such audio: $audio"
BLENDER=${BLENDER:-blender}
for tool in "$BLENDER" ffmpeg ffprobe; do command -v "$tool" >/dev/null || die "missing: $tool"; done
[ -z "$audio" ] || [ -n "$(ffprobe -v error -select_streams a -show_entries stream=index -of csv=p=0 "$audio")" ] || die "no sound in $audio"

blend=("$BLENDER" -b --factory-startup --python-exit-code 1 -P film.py -- --size "$size" --scale "$scale")
film() { "${blend[@]}" "$@" </dev/null; }

table=$(film --list 2>&1) || { echo "$table" >&2; die "film.py failed before the first frame"; }
read -r total fps < <(awk '$1 == "TOTAL" { print $2, $4 }' <<<"$table") || die "film.py printed no shot table: does it end with kit.run(...)?"
[ "$total" -gt 0 ] || die "film.py has no frames"
grep -E '^(SHOT|TOTAL) ' <<<"$table"

if [ "$rehearse" = 1 ]; then
    rc=0
    said=$(film --rehearse 2>&1) || rc=$?
    # A crash exits 1 as well, so only the last line says that the rehearsal finished.
    grep -q '^REHEARSED ' <<<"$said" || { tail -20 <<<"$said" >&2; die "the rehearsal stopped"; }
    grep -E '^(FAIL|REHEARSED) ' <<<"$said"
    exit "$rc"
fi

name=$(basename "$out" .mp4)
frames=frames/$name
[ "$check" = 0 ] || frames=$frames-check
rm -rf "$frames" && mkdir -p "$frames"

if [ "$check" = 1 ]; then
    bad=0
    # The middle of each shot, once after the shot before it and once by itself.
    while read -r f; do
        film --out "$frames/after" --frames "$((f > 20 ? f - 20 : 0)),$f" >"$frames/log" 2>&1 || { tail -20 "$frames/log" >&2; die "a render failed"; }
        film --out "$frames/alone" --frames "$f" >"$frames/log" 2>&1 || { tail -20 "$frames/log" >&2; die "a render failed"; }
        png=$(printf '%05d.png' "$f")
        # PSNR and not a byte match: the GPU may round one pixel differently.
        psnr=$(ffmpeg -nostdin -hide_banner -i "$frames/after/$png" -i "$frames/alone/$png" -lavfi psnr -f null - 2>&1 | sed -n 's/.*average:\([0-9.inf]*\).*/\1/p') || true
        if [ "$psnr" = inf ] || awk -v p="${psnr:-0}" 'BEGIN { exit !(p >= 50) }'; then echo "frame $f holds"; else
            echo "FAIL frame $f depends on the frame before it (psnr ${psnr:-unreadable}): see $frames/after and $frames/alone"
            bad=1
        fi
    done < <(awk '$1 == "SHOT" { split($(NF - 2), a, "-"); print int((a[1] + a[2]) / 2) }' <<<"$table")
    exit "$bad"
fi

start=$SECONDS pids=()
# A render that is stopped takes its Blenders with it. One that outlives even that writes to a folder nobody reads.
trap '[ "${#pids[@]}" = 0 ] || kill "${pids[@]}" 2>/dev/null || true' EXIT
trap 'exit 130' INT
trap 'exit 143' TERM
frames=$frames/$$
mkdir "$frames"
for ((k = 0; k < jobs; k++)); do
    exec "${blend[@]}" --out "$frames" --part "$k/$jobs" </dev/null >"$frames/log$k" 2>&1 &   # exec: so $! is Blender
    pids+=($!)
done
failed=0
for k in "${!pids[@]}"; do wait "${pids[$k]}" || { failed=1; tail -20 "$frames/log$k" >&2; }; done
pids=()
[ "$failed" = 0 ] || die "a render failed; the last good $out is untouched"
got=$(find "$frames" -name '*.png' | wc -l | tr -d ' ')
[ "$got" = "$total" ] || die "expected $total frames, got $got"

sound=()
# apad and -shortest: a track shorter than the film must not cut the film.
[ -z "$audio" ] || sound=(-i "$audio" -map 0:v -map 1:a -af apad -c:a aac -b:a 256k -shortest)
part=${out%.mp4}.partial.mp4
ffmpeg -loglevel error -y -framerate "$fps" -i "${frames//%/%%}/%05d.png" ${sound[@]+"${sound[@]}"} \
    -vf "scale=trunc(iw/2)*2:trunc(ih/2)*2:out_color_matrix=bt709:out_range=tv" -colorspace bt709 -color_primaries bt709 -color_trc bt709 \
    -c:v libx264 -crf 16 -pix_fmt yuv420p -movflags +faststart "$part"
if [ -e "$out" ]; then
    n=1
    while [ -e "${out%.mp4}-v$n.mp4" ]; do n=$((n + 1)); done
    mv "$out" "${out%.mp4}-v$n.mp4"
    echo "the last cut is now ${out%.mp4}-v$n.mp4"
fi
mv "$part" "$out"
echo "$out: $total frames, $(ffprobe -v error -show_entries format=duration -of csv=p=0 "$out")s, rendered in $((SECONDS - start))s"
