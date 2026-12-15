#!/usr/bin/env bash
# Exercise wtf-show-me's verify_geometry.py against small SVG pages.
#
# It is the only check on connector geometry a wtf-show-me page gets before a
# person looks at it, so its failure mode is a broken connector passing -- one
# rule not checked, a path it could not read counted as clean, or a page it read
# nothing from reported as checked.

set -Eeuo pipefail

CHECK="$(cd "$(dirname "$0")/.." && pwd)/skills/wtf-show-me/scripts/verify_geometry.py"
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

# page NAME CONNECTORS [MASK_X]: two boxes, painted after the connectors and a label mask.
page() {
  cat > "$WORK/$1.html" <<EOF
<svg viewBox="0 0 400 140" role="img">
$2
<rect x="${3:-172}" y="44" width="56" height="12" fill="#f5f5f5"/>
<rect x="40" y="40" width="120" height="48" rx="6" fill="#f5f5f5" stroke="#2d3142" stroke-width="1"/>
<rect x="240" y="40" width="120" height="48" rx="6" fill="#f5f5f5" stroke="#2d3142" stroke-width="1"/>
</svg>
EOF
}

# findings NAME PATTERN: how many findings for that page match the pattern.
findings() {
  python3 -I "$CHECK" "$WORK/$1.html" | grep -c "$2" || :
}

arrow='stroke="#4f5d75" marker-end="url(#arrow)"'

page clean "<line x1=\"160\" y1=\"64\" x2=\"240\" y2=\"64\" $arrow/>"
rc=0; python3 -I "$CHECK" "$WORK/clean.html" >/dev/null || rc=$?
check "a clean page passes" "0" "$rc"

page diagonal "<line x1=\"160\" y1=\"64\" x2=\"240\" y2=\"72\" $arrow/>"
check "a diagonal connector is reported" "1" "$(findings diagonal 'diagonal segment')"

page clipped "<line x1=\"160\" y1=\"64\" x2=\"240\" y2=\"64\" $arrow/>" 230
check "a label mask under a later box is reported" "1" "$(findings clipped 'clipped by node')"

page ports "<line x1=\"160\" y1=\"60\" x2=\"240\" y2=\"60\" $arrow/>
<line x1=\"160\" y1=\"66\" x2=\"240\" y2=\"66\" $arrow/>"
check "ports 6px apart are reported, on both boxes" "2" "$(findings ports 'fan the ports')"

page unreadable "<path d=\"M 160 64 X 240\" fill=\"none\" $arrow/>"
rc=0; python3 -I "$CHECK" "$WORK/unreadable.html" >/dev/null || rc=$?
check "path data it cannot read fails the run" "1" "$rc"

# code NAME: the exit status for that page.
code() {
  local rc=0
  python3 -I "$CHECK" "$WORK/$1.html" >/dev/null || rc=$?
  echo "$rc"
}

check "a missing file is not a pass" "2" "$(code missing)"

page arrowless ""
check "a page with no connector is not a pass" "2" "$(code arrowless)"

page css "<style>.a { marker-end: url(#arrow) }</style>
<line x1=\"160\" y1=\"64\" x2=\"240\" y2=\"64\" $arrow/>
<line class=\"a\" x1=\"160\" y1=\"64\" x2=\"240\" y2=\"72\"/>"
check "a connector styled in CSS beside a readable one is not a pass" "2" "$(code css)"

good="<line x1=\"160\" y1=\"64\" x2=\"240\" y2=\"64\" $arrow/>"
page shouting "<style>.a { MARKER-END:url(#arrow) }</style>$good"
check "CSS in capitals is read too" "2" "$(code shouting)"

page inline "$good<line x1=\"160\" y1=\"64\" x2=\"240\" y2=\"72\" style=\"marker-end: url(#arrow)\"/>"
check "an arrow set in a style attribute is not a pass" "2" "$(code inline)"

page harmless "<style>.a { --marker: red; marker-end: none } .marker:hover { color: red } /* ; marker-end: x */</style>
<!-- <style>.b { marker-end: url(#arrow) }</style> -->
<script>const style = {marker: 1}</script><text>Set the marker: it is red</text>$good"
check "the word marker outside an arrow declaration is ignored" "0" "$(code harmless)"

page turned "$good<g transform=\"rotate(5)\"><line x1=\"160\" y1=\"64\" x2=\"240\" y2=\"72\" $arrow/></g>"
check "an arrow under a rotation, beside a readable one, is not a pass" "2" "$(code turned)"

page defaulted "$good<line y1=\"64\" x2=\"240\" y2=\"72\" $arrow/>"
check "a coordinate left out counts as 0" "1" "$(findings defaulted 'diagonal segment')"

page percent "$good<line x1=\"50%\" y1=\"64\" x2=\"240\" y2=\"72\" $arrow/>"
check "a coordinate it cannot read is not a pass" "2" "$(code percent)"

page unquoted '<line x1=160 y1=64 x2=240 y2=72 MARKER-END=url(#arrow) />'
check "unquoted attributes, and names in capitals, are read" "1" "$(findings unquoted 'diagonal segment')"

page bare "$good<line x1=160 y1=64 x2=240 y2=72 style=marker-end:url(#arrow) />"
check "an arrow set in an unquoted style attribute is not a pass" "2" "$(code bare)"

page glob "<input accept=\"image/*\"><style>/* arrows */ .a { marker-end: url(#arrow) }</style>$good"
check "a /* outside CSS does not hide a stylesheet" "2" "$(code glob)"

page polyline "$good<polyline points=\"160,64 240,72\" $arrow/>"
check "an arrow on a polyline is not a pass" "2" "$(code polyline)"

page inherited "$good<g $arrow><line x1=\"160\" y1=\"64\" x2=\"240\" y2=\"72\"/></g>"
check "an arrow inherited from a group is not a pass" "2" "$(code inherited)"

page defined "<defs><g $arrow><polyline points=\"0,0 8,4\" $arrow/></g></defs><g><g>$good</g></g>"
check "arrows in defs and plain groups are ignored" "0" "$(code defined)"

page none "<g marker-end=\"none\">$good</g><polyline points=\"160,64 240,72\" marker-end=\"none\"/>"
check "a marker set to none is not an arrow" "0" "$(code none)"

check "a finding outranks a file that could not be checked" "1" \
  "$(rc=0; python3 -I "$CHECK" "$WORK/diagonal.html" "$WORK/missing.html" >/dev/null || rc=$?; echo "$rc")"

if [ "$failures" -gt 0 ]; then
  echo "$failures check(s) failed" >&2
  exit 1
fi
echo "all checks passed"
