#!/usr/bin/env bash
# Turn score.py into music.wav, through sampled instruments. macOS only: the synth is Apple's.
#
#   score.sh SECONDS [--sonatina] [--band DB]
#
# Run it in the folder that has score.py and music.py. SECONDS is the film's length, from render.sh.
# --band       percussion against the orchestra, in dB: -6 unless given.
# --sonatina   recorded orchestra sections, more real than the default bank. ITS LICENCE FORBIDS USE IN
#              ADVERTISING OR PROMOTION, so never for a film that sells a product, a company or a service.
#
# The banks are downloaded once to ~/.cache/wtf-film: MuseScore General (206 MB, MIT) and, only with
# --sonatina, Sonatina Symphonic Orchestra (472 MB, CC Sampling Plus 1.0).
set -Eeuo pipefail

die() { echo "$*" >&2; exit 2; }
seconds='' sonatina=() band=-6
while [ $# -gt 0 ]; do
    case $1 in
        --sonatina) sonatina=(--sonatina); shift ;;
        --band) [ $# -ge 2 ] || die "--band needs a value"; band=$2; shift 2 ;;
        -*) die "unknown flag $1" ;;
        *) [ -z "$seconds" ] || die "one length, not also $1"; seconds=$1; shift ;;
    esac
done
[[ $seconds =~ ^[0-9]+(\.[0-9]+)?$ ]] || die "usage: score.sh SECONDS [--sonatina] [--band -6]"
[[ $band =~ ^-?[0-9]+(\.[0-9]+)?$ ]] || die "--band is a number of dB: $band"
[ -f score.py ] || die "no score.py here"
[ "$(uname)" = Darwin ] || die "score.sh needs macOS"
for tool in swift python3 ffmpeg; do command -v "$tool" >/dev/null || die "missing: $tool"; done

here=$(cd "$(dirname "$0")" && pwd)
cache=${XDG_CACHE_HOME:-$HOME/.cache}/wtf-film
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
mkdir -p "$cache"

fetch() { # URL SHA256 NAME: the bank lands under its name only once its contents check out
    [ -f "$cache/$3" ] && return
    echo "downloading $3, once" >&2
    curl -fsSL --connect-timeout 20 --speed-limit 1000 --speed-time 60 --retry 3 -o "$work/download" "$1" || die "could not download $1"
    if [[ $1 == *.zip ]]; then unzip -p "$work/download" "$3" >"$work/bank"; else mv "$work/download" "$work/bank"; fi
    [ "$(shasum -a 256 "$work/bank" | cut -d' ' -f1)" = "$2" ] || die "$3 is not the file this script was tested with"
    mv "$work/bank" "$cache/$3"
}
fetch https://ftp.osuosl.org/pub/musescore/soundfont/MuseScore_General/MuseScore_General.sf2 \
    ee51d2c4b1525e70f19a45909c4fd7a2e26d91d115fa89dbf5a6bc413d8b9bf3 MuseScore_General.sf2
if [ "${#sonatina[@]}" -gt 0 ]; then
    fetch https://ftp.osuosl.org/pub/musescore/soundfont/Sonatina_Symphonic_Orchestra_SF2.zip \
        c95351ccc95947687ec78478cd45127d00e3adf75db887b767a48acdad236761 Sonatina_Symphonic_Orchestra.sf2
fi

python3 score.py "$work" ${sonatina[@]+"${sonatina[@]}"} >"$work/parts"
[ -s "$work/parts" ] || die "score.py wrote no notes: does it end with save()?"
inputs=() chain='' names='' count=0
while read -r group programs; do
    bank=MuseScore_General.sf2 gain=0
    [ "$group" = orchestra ] && [ "${#sonatina[@]}" -gt 0 ] && bank=Sonatina_Symphonic_Orchestra.sf2
    [ "$group" = band ] && gain=$band
    swift -suppress-warnings "$here/render_midi.swift" "$work/$group.mid" "$work/$group.wav" "$seconds" "$cache/$bank" "$programs" </dev/null
    # Each group is brought to one level first, so --band means the same whatever the bank.
    level=$(ffmpeg -nostdin -hide_banner -i "$work/$group.wav" -af volumedetect -f null - 2>&1 | sed -n 's/.*mean_volume: \(.*\) dB/\1/p') || true
    awk -v l="${level:--91}" 'BEGIN { exit !(l > -80) }' || die "$group came out silent, or could not be read"
    inputs+=(-i "$work/$group.wav")
    chain+="[$count]volume=$(awk -v l="$level" -v g="$gain" 'BEGIN { print -24 - l + g }')dB[g$count];"
    names+="[g$count]"
    count=$((count + 1))
done <"$work/parts"

master="${chain}${names}amix=inputs=$count:normalize=0,bass=g=3:f=90,acompressor=threshold=-16dB:ratio=2:attack=15:release=200"
loud=$(ffmpeg -nostdin -hide_banner "${inputs[@]}" -filter_complex "$master,ebur128" -f null - 2>&1 | sed -n 's/^ *I: *\(-[0-9.]*\) LUFS/\1/p' | tail -1) || true
# Under 0.4 s there is nothing to measure, and ebur128 says -70.
awk -v l="${loud:--70}" 'BEGIN { exit !(l > -70) }' || die "could not measure the mix: is it too short?"
# 16-bit, because QuickTime and Music will not play the 32-bit float that comes out of the synth.
ffmpeg -nostdin -loglevel error -y "${inputs[@]}" -filter_complex \
    "$master,volume=$(awk -v l="$loud" 'BEGIN { print -14 - l }')dB,alimiter=limit=0.84:level=disabled" -ar 48000 -c:a pcm_s16le music.wav
echo "music.wav: ${seconds}s. Nobody has heard it yet: ask the user to listen."
