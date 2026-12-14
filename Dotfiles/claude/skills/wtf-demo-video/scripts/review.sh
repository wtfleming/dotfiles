#!/usr/bin/env bash
# Turn a video into pictures that can be reviewed by someone who cannot press play.
#
#   review.sh sheet FILM [COUNT]     30 frames, evenly spread: sheet.png, and sheet-grey.png, blurred and grey
#                                    colours.png: the average colour of every half second, left to right
#   review.sh strip FILM FROM-TO     that stretch in seconds, as 12 frames a second: strip-FROM-TO.png
#
# Writes to review/, beside FILM. Read every picture from left to right, then down.
set -Eeuo pipefail

die() { echo "$*" >&2; exit 2; }
mode=${1:-} film=${2:-}
case $mode in sheet|strip) ;; *) die "usage: review.sh sheet FILM [COUNT] | review.sh strip FILM FROM-TO" ;; esac
[ -f "$film" ] || die "no such film: $film"
seconds=$(ffprobe -v error -show_entries format=duration -of csv=p=0 "$film") || die "ffprobe cannot read $film"
dir=$(dirname "$film")/review
mkdir -p "$dir"
grid() { awk -v n="$1" -v c="$2" 'BEGIN { print c "x" int((n + c - 1) / c) }'; }

if [ "$mode" = sheet ]; then
    count=${3:-30}
    [[ $count =~ ^[1-9][0-9]*$ ]] || die "COUNT is a whole number: $count"
    [ "$count" -le 100 ] || die "$count pictures are too many to read: ask for 100 or fewer"
    # Half a step in, so the first picture is not the first frame and the last is not past the end.
    half=$(awk -v s="$seconds" -v n="$count" 'BEGIN { print s / n / 2 }')
    pick="fps=$count/$seconds,scale=480:-2"
    ffmpeg -loglevel error -y -ss "$half" -i "$film" -an -vf "$pick,tile=$(grid "$count" 5):padding=6:color=0x808080" -frames:v 1 "$dir/sheet.png"
    ffmpeg -loglevel error -y -ss "$half" -i "$film" -an -vf "$pick,format=gray,gblur=sigma=7,tile=$(grid "$count" 5):padding=6:color=0x808080" -frames:v 1 "$dir/sheet-grey.png"
    swatches=$(awk -v s="$seconds" 'BEGIN { n = int(s * 2); print (n < 1 ? 1 : n) }')
    ffmpeg -loglevel error -y -i "$film" -an -vf "fps=2,scale=1:1:flags=area,scale=24:120:flags=neighbor,tile=${swatches}x1" -frames:v 1 "$dir/colours.png"
    echo "$dir/sheet.png $dir/sheet-grey.png $dir/colours.png"
else
    range=${3:-}
    [[ $range =~ ^([0-9]+(\.[0-9]+)?)-([0-9]+(\.[0-9]+)?)$ ]] || die "FROM-TO is in seconds, such as 3.5-5: $range"
    from=${BASH_REMATCH[1]} to=${BASH_REMATCH[3]}
    awk -v a="$from" -v b="$to" -v s="$seconds" 'BEGIN { exit !(a < b && a < s) }' || die "$range is not inside the film, which lasts ${seconds}s"
    n=$(awk -v a="$from" -v b="$to" -v s="$seconds" 'BEGIN { if (b > s) b = s; n = int((b - a) * 12 + 0.5); print (n < 1 ? 1 : n) }')
    [ "$n" -le 60 ] || die "$n pictures are too many to read: ask for 5 seconds or less"
    rm -f "$dir/strip-$range.png"
    ffmpeg -loglevel error -y -ss "$from" -i "$film" -an -vf "fps=12,scale=480:-2,tile=$(grid "$n" 6):nb_frames=$n:padding=6:color=0x808080" -frames:v 1 "$dir/strip-$range.png"
    [ -f "$dir/strip-$range.png" ] || die "no picture between $range: the last one may start before it"
    echo "$dir/strip-$range.png: $n pictures, 12 a second"
fi
