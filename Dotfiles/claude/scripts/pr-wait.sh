#!/usr/bin/env bash
# Wait until a pull request's checks have finished on one named commit, or for one of the
# two other things wtf-babysit-pr waits on.
#
# Usage:
#   pr-wait.sh <pr> <sha>                       every check on <sha> has finished
#   pr-wait.sh --reviews <pr> <sha> <login>...  each <login> has reviewed <sha>
#   pr-wait.sh --rerun <run-id> <attempt>       the run's attempt is past <attempt>
#
# Exit status, each with one line on stdout saying why:
#   0  settled
#   1  timed out
#   2  no checks ever appeared -- the repo runs none on this PR (checks only)
#   3  gh failed on every poll for a whole grace period, so the state is unknown
#   4  the PR's head is some other commit (checks and --reviews)
#  64  called wrongly, or gh or jq is missing: nothing was waited for (message on stderr)
#
# Naming the commit is what makes "settled" mean this code: just after a push GitHub still
# serves the previous commit's finished checks, and a wait that asked only "is anything
# pending?" ends on those.
#
# PR_WAIT_POLL, PR_WAIT_GRACE and PR_WAIT_DEADLINE (seconds; 30, 300, and 1800 for checks,
# 600 for --reviews, 300 for --rerun) exist so the smoke test can run the loop without waiting.

set -Eeuo pipefail

usage() { echo "usage: pr-wait.sh [--reviews <pr> <sha> <login>... | --rerun <run-id> <attempt> | <pr> <sha>]" >&2; exit 64; }
mode=checks
case ${1:-} in
  --reviews) mode=reviews; shift; [ $# -ge 3 ] || usage ;;
  --rerun) mode=rerun; shift; [ $# -eq 2 ] && [[ $2 =~ ^[0-9]+$ ]] || usage ;;
  *) [ $# -eq 2 ] || usage ;;
esac
for tool in gh jq; do
  command -v "$tool" >/dev/null 2>&1 || { echo "error: $tool is not on PATH" >&2; exit 64; }
done
case $mode in
  checks) need=2 default_deadline=1800 ;;  # twice running: one check can register before the others exist
  reviews) need=1 default_deadline=600 ;;
  rerun) need=1 default_deadline=300 ;;
esac
poll=${PR_WAIT_POLL:-30} grace=${PR_WAIT_GRACE:-300} deadline=${PR_WAIT_DEADLINE:-$default_deadline}

err=$(mktemp); trap 'rm -f "$err"' EXIT   # gh's stderr, kept for the exit-3 message

# Each probe prints one word: settled, pending, moved or none. A --reviews pending names the
# logins still missing, so a timeout says which bot never looked.
# shellcheck disable=SC2016 # $sha, $logins and $n are jq variables, passed with --arg
probe() {
  case $mode in
    # From the status rollup of the PR's head. A check run is finished when COMPLETED; a
    # commit status when it is neither PENDING nor EXPECTED.
    checks)
      gh pr view "$1" --json headRefOid,statusCheckRollup 2>"$err" | jq -r --arg sha "$2" '
        if .headRefOid != $sha then "moved"
        elif (.statusCheckRollup | length) == 0 then "none"
        elif any(.statusCheckRollup[]; if .__typename == "CheckRun" then .status != "COMPLETED"
          else (.state == "PENDING" or .state == "EXPECTED") end) then "pending"
        else "settled" end' 2>>"$err" ;;
    reviews)
      local pr=$1 sha=$2; shift 2
      gh pr view "$pr" --json headRefOid,reviews 2>"$err" | jq -r --arg sha "$sha" \
        --argjson logins "$(printf '%s\n' "$@" | jq -R . | jq -s .)" '
        if .headRefOid != $sha then "moved"
        else . as $pr | [$logins[] | select(. as $l | any($pr.reviews[]; .author.login == $l and .commit.oid == $sha) | not)]
          | if length == 0 then "settled" else "pending: " + join(" ") end end' 2>>"$err" ;;
    rerun)
      gh run view "$1" --json attempt 2>"$err" | jq -r --argjson n "$2" \
        'if .attempt > $n then "settled" else "pending" end' 2>>"$err" ;;
  esac
}

start=$(date +%s) quiet=0 err_since="" answer=""
while :; do
  s=$(probe "$@") || s=error
  [ "$s" = error ] || answer=$s   # the last real answer, for a timeout that lands on a failed poll
  now=$(date +%s); elapsed=$(( now - start ))
  if [ "$s" = settled ]; then
    quiet=$((quiet + 1))
    [ "$quiet" -lt "$need" ] || { echo "settled"; exit 0; }
  else
    quiet=0
  fi
  # gh must fail for a whole grace period to count: one bad poll in a long wait is a blip.
  if [ "$s" = error ]; then
    : "${err_since:=$now}"
    [ $(( now - err_since )) -lt "$grace" ] || { echo "gh failing: $(cat "$err")"; exit 3; }
  else
    err_since=""
  fi
  if [ "$elapsed" -ge "$grace" ]; then
    case $s in
      none) echo "no checks after ${grace}s"; exit 2 ;;
      moved) echo "head is not $2"; exit 4 ;;
    esac
  fi
  if [ "$elapsed" -ge "$deadline" ]; then
    if [ "$s" = error ] && [ -n "$answer" ]; then echo "timed out (last poll: error; last answer: $answer)"
    else echo "timed out (last poll: $s)"; fi
    exit 1
  fi
  sleep "$poll"
done
