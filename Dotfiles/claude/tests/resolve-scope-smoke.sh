#!/usr/bin/env bash
# Exercise resolve-scope.sh against a scratch repository.
#
# Everything else CI runs is static -- shellcheck, `jq empty`, a frontmatter parse -- and
# none of it can reach the branching this script is almost entirely made of. That branching
# is now the single authority on what every review, verification and design pass reads, so
# a wrong answer here is a confident report about the wrong code.
#
# Each case asserts the manifest fields the consumers actually branch on. `correspondence`
# is the highest-value one: every agent decides from it whether to read a file from disk.

set -Eeuo pipefail

RESOLVE="$(cd "$(dirname "$0")/.." && pwd)/scripts/resolve-scope.sh"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT
# Every resolve publishes under $TMPDIR, and the trap above only removes $WORK -- so
# without this the suite scatters artifact trees through the ambient temp directory and
# cleans up none of them. It also makes the republish assertions independent of whatever
# a previous run left behind.
export TMPDIR="$WORK"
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

# `git init -b` needs git 2.28+; the runner has it, and so does the macOS target.
scratch_repo() {
  local dir=$1 branch=${2:-main}
  git init -q -b "$branch" "$dir"
  git -C "$dir" config user.email ci@example.invalid
  git -C "$dir" config user.name CI
}

commit() {
  local dir=$1 file=$2 body=$3 msg=$4
  printf '%s\n' "$body" > "$dir/$file"
  git -C "$dir" add "$file"
  git -C "$dir" commit -q -m "$msg"
}

field() {
  jq -r "$2" "$1/manifest.json"
}

echo "== default branch is resolved, not assumed =="
scratch_repo "$WORK/trunk" trunk
commit "$WORK/trunk" a.txt one base
check "base on a trunk repo" "trunk" "$(cd "$WORK/trunk" && "$RESOLVE" base)"

echo "== the three auto fall-through steps =="
scratch_repo "$WORK/auto"
commit "$WORK/auto" a.txt one base
printf 'dirty\n' >> "$WORK/auto/a.txt"
out=$(cd "$WORK/auto" && "$RESOLVE" resolve 2>/dev/null | tail -1)
check "auto step 1 shape" "worktree" "$(field "$out" .shape)"
check "auto step 1 step" "auto-1-worktree" "$(field "$out" .resolution_step)"
check "auto step 1 correspondence" "workspace" "$(field "$out" .correspondence)"

git -C "$WORK/auto" checkout -q -- a.txt
git -C "$WORK/auto" checkout -q -b feature
commit "$WORK/auto" b.txt two "on the branch"
out=$(cd "$WORK/auto" && "$RESOLVE" resolve 2>/dev/null | tail -1)
check "auto step 2 step" "auto-2-branch" "$(field "$out" .resolution_step)"
check "auto step 2 records step 1" "1" "$(field "$out" '.fell_through | length')"

echo "== untracked work is folded into the same diff =="
scratch_repo "$WORK/untracked"
commit "$WORK/untracked" a.txt one base
printf 'new\n' > "$WORK/untracked/fresh.txt"
out=$(cd "$WORK/untracked" && "$RESOLVE" resolve 2>/dev/null | tail -1)
check "untracked file is in the scope" "fresh.txt" "$(field "$out" '.files[0]')"

echo "== ranges split on the operator, not the last dot =="
scratch_repo "$WORK/range"
commit "$WORK/range" a.txt one base
git -C "$WORK/range" tag v1.0
commit "$WORK/range" a.txt two second
git -C "$WORK/range" tag v2.0
head=$(git -C "$WORK/range" rev-parse HEAD)
for spec in 'v1.0..v2.0' 'v1.0...v2.0' 'HEAD~1..'; do
  out=$(cd "$WORK/range" && "$RESOLVE" resolve --scope "$spec" 2>/dev/null | tail -1)
  check "range $spec resolves its head" "$head" "$(field "$out" .scope_head)"
done

echo "== a commit scope is one commit, and HEAD is a commit =="
out=$(cd "$WORK/range" && "$RESOLVE" resolve --scope HEAD 2>/dev/null | tail -1)
check "HEAD is a commit, not a branch" "commit" "$(field "$out" .shape)"

echo "== a scope whose slug starts with a dash still publishes =="
# scope_out_dir maps every character outside [A-Za-z0-9._-] to `-`, so `@` and the PR
# shape `#N` both name a directory beginning with one. Passed to `ln` unguarded it was
# read as flags -- `ln: illegal option -- 4` -- and the resolve died after the diff had
# already been paid for, publishing nothing. `@` reaches that code offline, where the PR
# shape needs the network.
out=$(cd "$WORK/range" && "$RESOLVE" resolve --scope '@' 2>/dev/null | tail -1)
check "a dash-leading slug publishes a manifest" "commit" "$(field "$out" .shape)"

echo "== the branch base is where the branch begins, not where the scope does =="
# A scope narrower than the branch -- one commit, a path, the working tree -- leaves the
# branch's earlier commits out of the diff. Without this field an agent cannot tell code
# they introduced from code that has been on the default branch for years, and reports both
# as pre-existing: the one tier a fix round skips unless asked, so the branch's own defect
# merges inside the PR that caused it. `base_sha` cannot stand in -- it is null on exactly
# these shapes.
scratch_repo "$WORK/branchbase"
commit "$WORK/branchbase" a.txt one base
mainhead=$(git -C "$WORK/branchbase" rev-parse HEAD)
git -C "$WORK/branchbase" checkout -q -b feature
commit "$WORK/branchbase" b.txt two "first on the branch"
commit "$WORK/branchbase" c.txt three "second on the branch"
out=$(cd "$WORK/branchbase" && "$RESOLVE" resolve --scope HEAD 2>/dev/null | tail -1)
check "a commit scope resolves the branch base" "$mainhead" "$(field "$out" .branch_base_sha)"
check "and its own base stays null" "null" "$(field "$out" .base_sha)"
printf 'dirty\n' >> "$WORK/branchbase/c.txt"
out=$(cd "$WORK/branchbase" && "$RESOLVE" resolve 2>/dev/null | tail -1)
check "the worktree shape resolves it too" "$mainhead" "$(field "$out" .branch_base_sha)"
git -C "$WORK/branchbase" checkout -q -- c.txt
# Both cases above leave BASE empty, so both take the resolve_default_branch arm. Point an
# explicit --base at a commit the default branch does not hold, or replacing the other arm
# with an empty string passes the whole suite.
firstonbranch=$(git -C "$WORK/branchbase" rev-parse HEAD~1)
git -C "$WORK/branchbase" branch other-base "$firstonbranch"
out=$(cd "$WORK/branchbase" && "$RESOLVE" resolve --scope HEAD --base other-base 2>/dev/null | tail -1)
check "--base moves the branch base" "$firstonbranch" "$(field "$out" .branch_base_sha)"

# Null is a documented state consumers branch on, and the jq guard that produces it is the
# kind that regresses to an empty string without anyone noticing.
scratch_repo "$WORK/nobase" oddname
commit "$WORK/nobase" a.txt one base
printf 'dirty\n' >> "$WORK/nobase/a.txt"
out=$(cd "$WORK/nobase" && "$RESOLVE" resolve 2>/dev/null | tail -1)
check "no resolvable base leaves the branch base null" "null" "$(field "$out" .branch_base_sha)"

echo "== correspondence tracks the checkout =="
out=$(cd "$WORK/range" && "$RESOLVE" resolve --scope HEAD~1 2>/dev/null | tail -1)
check "an older commit is scope-behind" "scope-behind" "$(field "$out" .correspondence)"
printf 'uncommitted\n' >> "$WORK/range/a.txt"
out=$(cd "$WORK/range" && "$RESOLVE" resolve --scope HEAD 2>/dev/null | tail -1)
check "a dirty checkout is same-dirty" "same-dirty" "$(field "$out" .correspondence)"
git -C "$WORK/range" checkout -q -- a.txt

echo "== the remaining correspondence states, and the branch shape =="
# `same`, `scope-ahead` and `divergent` were the states nothing asserted, and every agent
# decides from this field whether to read a file from disk. `unknown` is not reachable
# offline -- it needs a head that resolution produced but the object database lacks, which
# only the PR shape can do -- so it stays uncovered, deliberately and on the record.
scratch_repo "$WORK/corr"
commit "$WORK/corr" a.txt one base
git -C "$WORK/corr" checkout -q -b feature
commit "$WORK/corr" b.txt two "on the branch"
out=$(cd "$WORK/corr" && "$RESOLVE" resolve --scope HEAD 2>/dev/null | tail -1)
check "a clean checkout at the reviewed commit is same" "same" "$(field "$out" .correspondence)"

git -C "$WORK/corr" checkout -q main
out=$(cd "$WORK/corr" && "$RESOLVE" resolve --scope feature 2>/dev/null | tail -1)
check "an unmerged branch is scope-ahead" "scope-ahead" "$(field "$out" .correspondence)"
check "an explicit branch ref resolves as the branch shape" "branch" "$(field "$out" .shape)"

commit "$WORK/corr" c.txt three "on main"
out=$(cd "$WORK/corr" && "$RESOLVE" resolve --scope feature 2>/dev/null | tail -1)
check "a branch off another line is divergent" "divergent" "$(field "$out" .correspondence)"
# The note is the field advertised as ready to paste, so it must carry the head rather
# than a placeholder -- the relay hop where the Scope line is the only channel depends on it.
note=$(field "$out" .correspondence_note)
case "$note" in
  *"<scope_head>"*) echo "  FAIL  correspondence_note still carries a <scope_head> placeholder" >&2
                    failures=$((failures + 1)) ;;
  *) echo "  ok    correspondence_note names the head, not a placeholder" ;;
esac

echo "== a ref outranks a path, whatever directory the caller stands in =="
mkdir -p "$WORK/corr/sub/feature"
out=$(cd "$WORK/corr/sub" && "$RESOLVE" resolve --scope feature 2>/dev/null | tail -1)
check "a branch named like a subdirectory is still the branch" "branch" "$(field "$out" .shape)"
check "and the collision is disclosed" "1" "$(field "$out" '.warnings | length')"

echo "== --base overrides the resolved default =="
# Against a ref that is *not* the default. Passing `main` here would assert nothing: it is
# already what resolve_default_branch returns in this fixture, so an implementation that
# ignored --base entirely would still pass.
git -C "$WORK/corr" branch other-base main
out=$(cd "$WORK/corr" && "$RESOLVE" resolve --scope feature --base other-base 2>/dev/null | tail -1)
check "--base is used as the base ref" "other-base" "$(field "$out" .base_ref)"
check "and the diff is taken against it" "0" \
  "$(field "$out" .resolved_by | grep -c 'merge-base main' || true)"

echo "== auto step 3: a clean tree on the default branch falls through to HEAD =="
scratch_repo "$WORK/step3"
commit "$WORK/step3" a.txt one base
commit "$WORK/step3" a.txt two second
out=$(cd "$WORK/step3" && "$RESOLVE" resolve 2>/dev/null | tail -1)
check "auto step 3 step" "auto-3-head" "$(field "$out" .resolution_step)"
check "auto step 3 shape" "commit" "$(field "$out" .shape)"
check "auto step 3 records the two it skipped" "2" "$(field "$out" '.fell_through | length')"
# The head is already on the default branch here, so the merge base collapses onto it. That
# is not a failure and the field is not null -- but the ancestor test consumers run against
# it answers "pre-existing" for every line, a commit being its own ancestor, so they are
# told to read this equality as the distinction being undrawable.
check "auto step 3 collapses the branch base onto the head" \
  "$(field "$out" .scope_head)" "$(field "$out" .branch_base_sha)"

echo "== a path scope picks up untracked files under it =="
scratch_repo "$WORK/pathscope"
commit "$WORK/pathscope" a.txt one base
mkdir -p "$WORK/pathscope/lib" "$WORK/pathscope/other"
printf 'in\n' > "$WORK/pathscope/lib/new.txt"
printf 'out\n' > "$WORK/pathscope/other/new.txt"
out=$(cd "$WORK/pathscope" && "$RESOLVE" resolve --scope lib 2>/dev/null | tail -1)
check "path scope shape" "path" "$(field "$out" .shape)"
check "path scope takes only what is under it" "lib/new.txt" "$(field "$out" '.files | join(",")')"

echo "== changed_lines counts code, not tests, and the diff carries wide context =="
# /wtf-code-review skips most lenses at ten lines or fewer, so a count that took test lines
# in, or judged a rename out of test/ by its old path, would send a small change the full
# pass or a large one almost none.
scratch_repo "$WORK/count"
mkdir -p "$WORK/count/test"
seq 1 40 > "$WORK/count/lib.txt"
printf 'one\n' > "$WORK/count/test/t.txt"
seq 100 110 > "$WORK/count/test/old.txt"
git -C "$WORK/count" add . && git -C "$WORK/count" commit -q -m base
sed -i.bak 's/^20$/twenty/' "$WORK/count/lib.txt" && rm "$WORK/count/lib.txt.bak"
printf 'two\nthree\n' >> "$WORK/count/test/t.txt"
git -C "$WORK/count" mv test/old.txt new.txt
printf 'more\n' >> "$WORK/count/new.txt"
git -C "$WORK/count" add . && git -C "$WORK/count" commit -q -m change
out=$(cd "$WORK/count" && "$RESOLVE" resolve --scope HEAD 2>/dev/null | tail -1)
check "two lines in lib, one in the renamed file, none from test/" "3" "$(field "$out" .changed_lines)"
check "a line 19 lines from the change is in the diff" "1" "$(grep -c '^ 1$' "$out/scope.diff" || true)"
sed -i.bak 's/^30$/thirty/' "$WORK/count/lib.txt" && rm "$WORK/count/lib.txt.bak"
out=$(cd "$WORK/count" && "$RESOLVE" resolve 2>/dev/null | tail -1)
check "the working-tree diff carries wide context too" "1" "$(grep -c '^ 11$' "$out/scope.diff" || true)"
check "an uncommitted edit is counted" "2" "$(field "$out" .changed_lines)"
# A stub stands in for text nobody counted, so the count says null rather than too few.
head -c 1100000 /dev/zero | tr '\0' a > "$WORK/count/big.txt"
out=$(cd "$WORK/count" && "$RESOLVE" resolve 2>/dev/null | tail -1)
check "a stubbed untracked file voids the count" "null" "$(field "$out" .changed_lines)"

echo "== a root commit has no parent to diff against =="
scratch_repo "$WORK/root"
commit "$WORK/root" a.txt one base
out=$(cd "$WORK/root" && "$RESOLVE" resolve --scope HEAD 2>/dev/null | tail -1)
check "root commit resolves" "1" "$(field "$out" .file_count)"

echo "== a scope may not be an option, and prose is not a failure =="
rc=0; (cd "$WORK/range" && "$RESOLVE" resolve --scope '--output=/tmp/pwned' >/dev/null 2>&1) || rc=$?
check "an option-shaped scope is refused" "1" "$rc"
rc=0; (cd "$WORK/range" && "$RESOLVE" resolve --scope 'how login works' >/dev/null 2>&1) || rc=$?
check "prose exits 2" "2" "$rc"
rc=0; (cd "$WORK/range" && "$RESOLVE" resolve --scope 'no-such-branch' >/dev/null 2>&1) || rc=$?
check "an unresolvable token exits 1" "1" "$rc"

echo "== untracked bytes are bounded in aggregate, not just per file =="
scratch_repo "$WORK/budget"
commit "$WORK/budget" a.txt one base
# Twelve files of 1MB each: every one is at or under the per-file cap, so only the
# aggregate budget can stop them.
mkdir -p "$WORK/budget/bulk"
i=0
while [ "$i" -lt 12 ]; do
  head -c 1048576 /dev/zero | tr '\0' 'x' > "$WORK/budget/bulk/f$i.txt"
  i=$((i + 1))
done
out=$(cd "$WORK/budget" && "$RESOLVE" resolve 2>/dev/null | tail -1)
check "all twelve stay in the file list" "12" "$(field "$out" .file_count)"
bytes=$(field "$out" .diff_bytes)
if [ "$bytes" -lt 12582912 ]; then
  echo "  ok    the diff is bounded ($bytes bytes, not 12M+)"
else
  echo "  FAIL  aggregate budget did not bind: $bytes bytes" >&2
  failures=$((failures + 1))
fi

echo "== a PR URL for another repository is refused =="
# Exit 1, not 2: callers read 2 as "this is a subject" and would go looking for code that
# implements the URL. Both the no-origin and the wrong-origin paths must land on 1.
rc=0; (cd "$WORK/range" && "$RESOLVE" resolve --scope 'https://github.com/torvalds/linux/pull/1' >/dev/null 2>&1) || rc=$?
check "a foreign PR URL with no origin is a stop" "1" "$rc"
git -C "$WORK/range" remote add origin git@github.com:someone/thing.git
rc=0; (cd "$WORK/range" && "$RESOLVE" resolve --scope 'https://github.com/torvalds/linux/pull/1' >/dev/null 2>&1) || rc=$?
check "a foreign PR URL against a real origin is a stop" "1" "$rc"
git -C "$WORK/range" remote remove origin

echo "== bare digits that also name a commit are refused, not guessed =="
# An abbreviated SHA is all decimal digits about one time in twenty-seven at seven
# characters, and the digits-first rule then sent it to `gh pr diff` -- reviewing an
# unrelated PR, or dying on a number GitHub never issued without ever mentioning the local
# commit. A digits-named ref reaches the identical branch and is deterministic, where
# hunting for an all-decimal abbreviation would loop an unbounded number of commits.
scratch_repo "$WORK/numeric"
commit "$WORK/numeric" a.txt one base
commit "$WORK/numeric" a.txt two second
git -C "$WORK/numeric" tag 1382439
err="$( (cd "$WORK/numeric" && "$RESOLVE" resolve --scope 1382439) 2>&1 >/dev/null || true )"
rc=0; (cd "$WORK/numeric" && "$RESOLVE" resolve --scope 1382439 >/dev/null 2>&1) || rc=$?
check "the ambiguity is a stop" "1" "$rc"
# Asserted on the text, not just the status: every other refusal here also exits 1, so a
# status-only check would pass if this fell through to "neither a ref nor a path".
check "and it names both readings" "1" "$(printf '%s' "$err" | grep -c 'both a PR number and a commit' || true)"
check "and it does not reach gh" "0" "$(printf '%s' "$err" | grep -c 'gh pr diff' || true)"
# The advice the refusal gives has to work, or it sends the caller in a circle. `^!` is not
# offered because `rev-parse --verify` rejects it: it reads as whatever ref it is suffixed
# to, or fails outright, never as the single commit it looks like.
out="$(cd "$WORK/numeric" && "$RESOLVE" resolve --scope '1382439^0' | tail -1)"
check "the commit form it recommends resolves" "commit" "$(field "$out" .shape)"

# A digits-named *branch* takes different advice: `^0` resolves, but to the tip commit
# alone, so a caller following it reviews one commit of a branch that has many.
git -C "$WORK/numeric" checkout -q -b 4521
commit "$WORK/numeric" b.txt three third
git -C "$WORK/numeric" checkout -q main
rc=0; branch_err="$( (cd "$WORK/numeric" && "$RESOLVE" resolve --scope 4521) 2>&1 >/dev/null )" || rc=$?
check "a digits-named branch is a stop" "1" "$rc"
check "a digits-named branch is named as a branch" "1" "$(printf '%s' "$branch_err" | grep -c 'both a PR number and a branch' || true)"
check "and the spelling it offers is the full ref" "1" "$(printf '%s' "$branch_err" | grep -c "refs/heads/4521" || true)"
branch_out="$(cd "$WORK/numeric" && "$RESOLVE" resolve --scope 'refs/heads/4521' 2>/dev/null | tail -1)"
check "which resolves as a branch, not one commit" "branch" "$(field "$branch_out" .shape)"

# A ref that exists without being commit-ish -- a tag on a blob -- fails `^{commit}`, so
# the `refs/*` name test is what keeps it from being handed to `gh pr diff` as a PR number.
git -C "$WORK/numeric" tag 7654321 "$(git -C "$WORK/numeric" hash-object -w "$WORK/numeric/a.txt")"
rc=0; blob_err="$( (cd "$WORK/numeric" && "$RESOLVE" resolve --scope 7654321) 2>&1 >/dev/null )" || rc=$?
check "a non-commit-ish ref is a stop" "1" "$rc"
check "a non-commit-ish ref is refused too" "1" "$(printf '%s' "$blob_err" | grep -c 'does not name a commit' || true)"
check "and it does not reach gh either" "0" "$(printf '%s' "$blob_err" | grep -c 'gh pr diff' || true)"

# The guard must not widen. These die for want of a remote, which is the point -- the
# assertion is on which refusal they get, not on reaching GitHub.
plain_err="$( (cd "$WORK/numeric" && "$RESOLVE" resolve --scope 999999) 2>&1 >/dev/null || true )"
check "digits naming nothing local are still a PR" "0" "$(printf '%s' "$plain_err" | grep -c 'both a PR number and' || true)"
hashed_err="$( (cd "$WORK/numeric" && "$RESOLVE" resolve --scope '#1382439') 2>&1 >/dev/null || true )"
check "and '#N' still bypasses the guard" "0" "$(printf '%s' "$hashed_err" | grep -c 'both a PR number and' || true)"
# "PR 123" is how a PR is typed in prose. Without this it is read as a subject, exit 2.
for spelling in 'PR 1382439' 'pr#1382439' 'PR #1382439'; do
  pr_err="$( (cd "$WORK/numeric" && "$RESOLVE" resolve --scope "$spelling") 2>&1 >/dev/null || true )"
  check "'$spelling' is read as PR 1382439" "1" "$(printf '%s' "$pr_err" | grep -c 'gh pr diff 1382439' || true)"
done
# A branch spelled like one keeps its ref reading: only the spaced forms cannot be refs.
git -C "$WORK/numeric" branch pr7
pr_ref_err="$( (cd "$WORK/numeric" && "$RESOLVE" resolve --scope pr7) 2>&1 >/dev/null || true )"
git -C "$WORK/numeric" branch -D pr7 >/dev/null
check "a branch named pr7 is read as the branch, not PR 7" "0" "$(printf '%s' "$pr_ref_err" | grep -c 'gh pr diff' || true)"
mkdir "$WORK/numeric/pr8"
pr_path_err="$( (cd "$WORK/numeric" && "$RESOLVE" resolve --scope pr8) 2>&1 >/dev/null || true )"
rmdir "$WORK/numeric/pr8"
check "a directory named pr8 is read as the path, not PR 8" "0" "$(printf '%s' "$pr_path_err" | grep -c 'gh pr diff' || true)"
# An ambiguous name resolves to neither ref, so the branch reading is the one that would
# go unoffered -- `^0` resolves, but to the commit the bare name picks rather than to the
# branch. The refusal has to carry all three spellings.
git -C "$WORK/numeric" tag 4521 main
rc=0; amb_err="$( (cd "$WORK/numeric" && "$RESOLVE" resolve --scope 4521) 2>&1 >/dev/null )" || rc=$?
check "an ambiguous digits name is a stop" "1" "$rc"
check "and the refusal names it ambiguous" "1" "$(printf '%s' "$amb_err" | grep -c 'ambiguous ref' || true)"
check "and still offers the branch spelling" "1" "$(printf '%s' "$amb_err" | grep -c 'refs/heads/4521' || true)"
check "and does not reach gh" "0" "$(printf '%s' "$amb_err" | grep -c 'gh pr diff' || true)"

# The name test has to be exact. `show-ref -- 999999` matches `refs/heads/feature/999999`
# from the tail, which would refuse a PR number in any repo that names branches after
# tickets -- so this asserts the nested ref is not read as the scope naming a local ref.
git -C "$WORK/numeric" branch feature/999999
nested_err="$( (cd "$WORK/numeric" && "$RESOLVE" resolve --scope 999999) 2>&1 >/dev/null || true )"
check "a ref that merely ends in the digits does not capture them" "0" "$(printf '%s' "$nested_err" | grep -c 'both a PR number and' || true)"

# `^{commit}` accepts a unique prefix from four characters, so without a length gate an
# ordinary PR number was refused whenever some SHA happened to begin with it. Pinned from
# both sides on one untagged commit whose SHA begins with seven digits: only the gate
# refuses its 7-digit prefix, and its 4- and 6-digit prefixes stay PR numbers. Found by
# committing until one appears, about one SHA in twenty-seven; the cap bounds a bad run.
# The 4-digit prefix must name this commit alone, and must not start 4521, which the
# branch and tag above already claim -- add any numeric ref this fixture gains to the case.
digits_sha=""
tree=$(git -C "$WORK/numeric" write-tree)
for i in $(seq 1 1000); do
  sha=$(printf 'probe %s\n' "$i" | git -C "$WORK/numeric" commit-tree "$tree")
  case "${sha:0:7}" in
    *[!0-9]*|4521*) continue ;;
  esac
  if git -C "$WORK/numeric" rev-parse --verify --quiet "${sha:0:4}^{commit}" >/dev/null; then
    digits_sha=$sha
    break
  fi
done
if [ -z "$digits_sha" ]; then
  echo "  FAIL  no commit SHA began with seven digits" >&2
  failures=$((failures + 1))
else
  seven_err="$( (cd "$WORK/numeric" && "$RESOLVE" resolve --scope "${digits_sha:0:7}") 2>&1 >/dev/null || true )"
  check "seven digits naming an untagged commit are refused" "1" "$(printf '%s' "$seven_err" | grep -c 'both a PR number and a commit' || true)"
  for n in 4 6; do
    short_err="$( (cd "$WORK/numeric" && "$RESOLVE" resolve --scope "${digits_sha:0:$n}") 2>&1 >/dev/null || true )"
    check "a $n-digit prefix of that commit is still a PR" "0" "$(printf '%s' "$short_err" | grep -c 'both a PR number and' || true)"
  done
fi

echo "== an empty scope is never written =="
scratch_repo "$WORK/empty"
commit "$WORK/empty" a.txt one base
rc=0; (cd "$WORK/empty" && "$RESOLVE" resolve --scope main >/dev/null 2>&1) || rc=$?
check "standing on the default branch is a stop, not an empty manifest" "1" "$rc"

# Republishing is where the artifact directory stops being a value and starts being a
# shared resource: the path is keyed on repo and scope, so a second resolve of the same
# scope lands on the directory the first one's agents were handed. The old code deleted
# it; the fix flips a symlink instead, and both halves need pinning -- the swap has to
# actually take effect, and the tree it replaced has to survive.
echo "== republishing a scope neither loses the new answer nor deletes the old tree =="
scratch_repo "$WORK/republish"
commit "$WORK/republish" a.txt one base
commit "$WORK/republish" b.txt two second
commit "$WORK/republish" c.txt three third

# What the script prints is the pinned tree, not the pointer: a consumer that held the
# pointer would re-resolve it on read and get whichever run published last.
first="$(cd "$WORK/republish" && "$RESOLVE" resolve --scope 'HEAD~1...HEAD' | tail -1)"
check "the first resolve publishes its own file count" "1" "$(field "$first" '.file_count')"
check "the published path is a real directory, not a pointer" "yes" \
  "$([ -d "$first" ] && [ ! -L "$first" ] && echo yes || echo no)"
check "the manifest names the tree it was written into" "$first" \
  "$(field "$first" '.out_dir')"

# mktemp appends one suffix to $out, so stripping it back off names the pointer.
pointer="${first%.*}"
check "a pointer is left beside it for a human" "$(basename "$first")" \
  "$(readlink "$pointer" || echo "")"

# A different scope must not land on the same pointer at all -- and reading a field out
# of it cannot show that, since a collision would just serve the newer manifest. Both
# trees share a per-repo parent, so it is the pointer the comparison has to be on.
again="$(cd "$WORK/republish" && "$RESOLVE" resolve --scope 'HEAD~2...HEAD' | tail -1)"
check "a different scope gets its own directory" "no" \
  "$([ "${again%.*}" = "${first%.*}" ] && echo yes || echo no)"
check "and its own answer" "2" "$(field "$again" '.file_count')"

# Same scope string, so the same pointer: this is the collision the swap exists for.
# What it resolves to must differ, or a stale tree satisfies the assertion just as well
# as a fresh one -- two files in one commit gives a count the old manifest cannot have.
printf 'four\n' > "$WORK/republish/d.txt"
printf 'five\n' > "$WORK/republish/e.txt"
git -C "$WORK/republish" add d.txt e.txt
git -C "$WORK/republish" commit -q -m fourth

third="$(cd "$WORK/republish" && "$RESOLVE" resolve --scope 'HEAD~1...HEAD' | tail -1)"
check "republishing the same scope serves the new manifest" "2" "$(field "$third" '.file_count')"
check "on a tree of its own, not the one already handed out" "no" \
  "$([ "$third" = "$first" ] && echo yes || echo no)"

# The whole point: an agent dispatched with the first path still reads the first answer.
check "the tree it replaced still holds its own manifest" "1" "$(field "$first" '.file_count')"

check "the pointer now names the new tree" "$(basename "$third")" \
  "$(readlink "$pointer" || echo "")"

# `mv` onto an existing symlink-to-directory follows it and deposits the new link
# *inside* the old target, which leaves every later reader on the stale tree and is
# invisible from the exit status. The old tree holds its two files and nothing else.
check "the swap did not nest the new pointer inside the old tree" "manifest.json scope.diff" \
  "$(find "$first" -mindepth 1 -maxdepth 1 -exec basename {} \; | sort | tr '\n' ' ' | sed 's/ $//')"

echo "== the directory a scope is written into is validated first =="
# Both levels, because only the leaf being checked is the hole: `wtf-scope` is a fixed,
# publicly documented name, so it is the component a local user plants on a shared /tmp.
guard="$WORK/guard"
mkdir -p "$guard" "$WORK/guard-elsewhere"
ln -s "$WORK/guard-elsewhere" "$guard/wtf-scope"
rc=0
( cd "$WORK/republish" && TMPDIR="$guard" "$RESOLVE" resolve --scope HEAD ) >/dev/null 2>&1 || rc=$?
check "a symlinked wtf-scope is refused" "1" "$rc"
check "and nothing was written through it" "" "$(ls -A "$WORK/guard-elsewhere")"

# The per-repo level below it, which only exists once a resolve has created it.
guard2="$WORK/guard2"
mkdir -p "$guard2"
inner="$(cd "$WORK/republish" && TMPDIR="$guard2" "$RESOLVE" resolve --scope HEAD | tail -1)"
repo_parent="$(dirname "$inner")"
mv "$repo_parent" "$repo_parent.moved"
ln -s "$repo_parent.moved" "$repo_parent"
rc=0
( cd "$WORK/republish" && TMPDIR="$guard2" "$RESOLVE" resolve --scope HEAD ) >/dev/null 2>&1 || rc=$?
check "a symlinked per-repo parent is refused" "1" "$rc"

# Ownership alone accepts both of these: the directories are ours and only the mode is
# wrong. A group- or world-writable level lets another local user replace the staging
# directory or the published pointer after the check has passed.
for level in wtf-scope repo; do
  for mode in 777 770; do
    guard3="$WORK/guard-$level-$mode"
    mkdir -p "$guard3/wtf-scope"
    if [ "$level" = repo ]; then
      # Create the per-repo level by resolving once, then loosen that level only.
      inner3="$(cd "$WORK/republish" && TMPDIR="$guard3" "$RESOLVE" resolve --scope HEAD | tail -1)"
      chmod "$mode" "$(dirname "$inner3")"
    else
      chmod "$mode" "$guard3/wtf-scope"
    fi
    rc=0
    ( cd "$WORK/republish" && TMPDIR="$guard3" "$RESOLVE" resolve --scope HEAD ) >/dev/null 2>&1 || rc=$?
    check "a $mode $level level is refused" "1" "$rc"
  done
done

# The level checks alone miss an ancestor: wtf-scope can be 700 while the directory
# holding it is not, and renaming that one substitutes everything below it.
guard4="$WORK/guard-ancestor"
mkdir -p "$guard4/wtf-scope"
chmod 777 "$guard4"
rc=0
( cd "$WORK/republish" && TMPDIR="$guard4" "$RESOLVE" resolve --scope HEAD ) >/dev/null 2>&1 || rc=$?
check "a 777 non-sticky ancestor of wtf-scope is refused" "1" "$rc"
chmod 1777 "$guard4"
rc=0
( cd "$WORK/republish" && TMPDIR="$guard4" "$RESOLVE" resolve --scope HEAD ) >/dev/null 2>&1 || rc=$?
check "and the same ancestor is accepted when sticky" "0" "$rc"


echo "== a jq failure is not mistaken for a subject =="
# Exit 2 is a contract, so nothing but the deliberate prose exit may produce it. jq
# itself exits 2 on a system error -- a missing --slurpfile input, a full TMPDIR -- and
# under `set -e` that status would have become the script's.
#
# Driven through the real script rather than a copy of the trap: a hand-copied guard
# passes this case whether or not resolve-scope.sh still carries one. The stub sits
# ahead of the real jq on PATH and still satisfies the `command -v jq` preflight, then
# fails the first time the script actually asks it to do something.
stub="$WORK/jq-stub"
mkdir -p "$stub"
cat > "$stub/jq" <<'JQ'
#!/bin/sh
exit 2
JQ
chmod +x "$stub/jq"

rc=0; ( PATH="$stub:$PATH" jq --version ) >/dev/null 2>&1 || rc=$?
check "the stub really exits 2, so the guard is load-bearing" "2" "$rc"

rc=0
( cd "$WORK/republish" && PATH="$stub:$PATH" "$RESOLVE" resolve --scope HEAD ) >/dev/null 2>&1 || rc=$?
check "a jq system error leaves the script at 1, not 2" "1" "$rc"

echo "== a phrase naming the default scope resolves as the default, not as a subject =="
# `/wtf-code-review this branch` is the natural way to ask for the default, and the
# argument-hint teaches the word "branch" -- but the phrase has a space, so before this it
# hit the whitespace rule and the caller ran the subject procedure against prose no file
# implements. The two collision cases matter more than the happy path: the guard has to let
# a real ref or a real path win, or naming one becomes unreachable.
scratch_repo "$WORK/deictic"
commit "$WORK/deictic" a.txt one base
(cd "$WORK/deictic" && git checkout -q -b feature && :)
commit "$WORK/deictic" b.txt two feature

# Captured whole and sliced afterwards, never piped straight out of the resolver: `head`
# closes the pipe on its first line while the resolver is still writing its second, the
# resolver takes EPIPE, and `pipefail` turns that into a suite-ending failure. Every case
# above uses `tail -1`, which drains the stream and cannot trip it.
first_line() { printf '%s\n' "$1" | sed -n '1p'; }
bare_out=$(cd "$WORK/deictic" && "$RESOLVE" resolve 2>/dev/null)
bare=$(first_line "$bare_out")
# Pin the baseline before comparing anything to it. Every check below asserts that a phrase
# resolves to the same line as a bare invocation, and two empty strings satisfy that just as
# well as two real ones -- so a resolver that produced nothing at all would pass the whole
# section. Assert the baseline is a scope line first, and the comparisons mean something.
case "$bare" in
  "git diff"*) echo "  ok    the bare baseline is a real scope line" ;;
  *) echo "  FAIL  the bare baseline is a real scope line: got '$bare'" >&2
     failures=$((failures + 1)) ;;
esac
for phrase in "this branch" "the branch" "my changes" "THE Working Tree " "uncommitted"; do
  phrase_out=$(cd "$WORK/deictic" && "$RESOLVE" resolve --scope "$phrase" 2>/dev/null)
  out=$(first_line "$phrase_out")
  check "'$phrase' resolves as the bare default" "$bare" "$out"
done
# Announced, not silent: the manifest says nothing was named, which is only true after the
# phrase has been translated.
err_out=$(cd "$WORK/deictic" && "$RESOLVE" resolve --scope 'this branch' 2>&1 >/dev/null)
err=$(first_line "$err_out")
case "$err" in
  *"names the default scope"*) echo "  ok    the translation is announced on stderr" ;;
  *) echo "  FAIL  the translation is announced on stderr: got '$err'" >&2; failures=$((failures + 1)) ;;
esac

# A phrase describing some *other* scope is still a subject, which is the boundary that
# keeps the list from growing into a natural-language parser.
rc=0; (cd "$WORK/deictic" && "$RESOLVE" resolve --scope 'the last three commits' >/dev/null 2>&1) || rc=$?
check "a phrase naming a different scope still exits 2" "2" "$rc"

# Collision 1: a real branch wins. `uncommitted` is a legal refname, so this one is
# reachable -- the space-bearing phrases are not, since git refuses spaces in a refname.
(cd "$WORK/deictic" && git checkout -q -b uncommitted && :)
commit "$WORK/deictic" c.txt three uncommitted
ref_out=$(cd "$WORK/deictic" && "$RESOLVE" resolve --scope uncommitted 2>/dev/null)
out=$(first_line "$ref_out")
case "$out" in
  *"merge-base main uncommitted"*) echo "  ok    a real branch named 'uncommitted' still wins" ;;
  *) echo "  FAIL  a real branch named 'uncommitted' still wins: got '$out'" >&2; failures=$((failures + 1)) ;;
esac

# Collision 3: a ref that exists without being commit-ish. Reported on the PR: the guard
# tested only `rev-parse --verify <scope>^{commit}`, so a tag pointing at a blob fell
# through to the phrase list and `uncommitted` was answered with the default instead of an
# error. A ref named on the command line must never resolve to a different scope silently.
# Two shapes, and neither `rev-parse` test sees either: a tag pointing at a blob is not
# commit-ish, and a name carried by both a branch and a tag is *ambiguous*, which makes
# `--symbolic-full-name` fail as though no ref existed at all.
(cd "$WORK/deictic" && git update-ref refs/tags/uncommitted "$(git -C "$WORK/deictic" hash-object -w a.txt)")
rc=0; (cd "$WORK/deictic" && "$RESOLVE" resolve --scope uncommitted >/dev/null 2>&1) || rc=$?
check "an ambiguous ref name is not translated to the default" 1 "$rc"
(cd "$WORK/deictic" && git branch -D uncommitted >/dev/null 2>&1) || true
rc=0; (cd "$WORK/deictic" && "$RESOLVE" resolve --scope uncommitted >/dev/null 2>&1) || rc=$?
check "a non-commit ref is not translated to the default" 1 "$rc"
noterr=$( (cd "$WORK/deictic" && "$RESOLVE" resolve --scope uncommitted 2>&1 >/dev/null) || true )
case "$noterr" in
  *"names the default scope"*) echo "  FAIL  a non-commit ref was translated to the default" >&2
     failures=$((failures + 1)) ;;
  *) echo "  ok    and it is not reported as a default-scope phrase" ;;
esac
(cd "$WORK/deictic" && git update-ref -d refs/tags/uncommitted)

# Collision 4: a ref that merely *ends* in the phrase does not take it. `show-ref` matches
# a trailing path component, so `refs/heads/wip/uncommitted` made `uncommitted` look taken,
# the translation was skipped, and the run died as neither a ref nor a path.
scratch_repo "$WORK/deictic-nested"
commit "$WORK/deictic-nested" a.txt one base
git -C "$WORK/deictic-nested" branch wip/uncommitted
printf 'dirty\n' >> "$WORK/deictic-nested/a.txt"
rc=0; nested_out=$( (cd "$WORK/deictic-nested" && "$RESOLVE" resolve --scope uncommitted 2>&1 >/dev/null) ) || rc=$?
check "a nested ref ending in the phrase still resolves" 0 "$rc"
case "$nested_out" in
  *"names the default scope"*) echo "  ok    and it is translated to the default" ;;
  *) echo "  FAIL  and it is translated to the default: got '$nested_out'" >&2; failures=$((failures + 1)) ;;
esac

# Collision 2: a real path wins. Committed and then modified, so the path scope has a diff
# to resolve and the run reaches a manifest rather than the empty-diff guard.
scratch_repo "$WORK/deictic-path"
commit "$WORK/deictic-path" "the branch" one base
(cd "$WORK/deictic-path" && printf 'changed\n' >> "the branch")
out=$(cd "$WORK/deictic-path" && "$RESOLVE" resolve --scope 'the branch' 2>/dev/null | tail -1)
check "a real path named 'the branch' still wins" "1" "$(field "$out" .file_count)"
patherr_out=$(cd "$WORK/deictic-path" && "$RESOLVE" resolve --scope 'the branch' 2>&1 >/dev/null)
err=$(first_line "$patherr_out")
case "$err" in
  *"names the default scope"*) echo "  FAIL  a real path was translated to the default" >&2; failures=$((failures + 1)) ;;
  *) echo "  ok    a real path is not translated" ;;
esac

echo "== the lens plan is read from the listing, the count and one pattern =="
scratch_repo "$WORK/lenses"
commit "$WORK/lenses" README.md one base
printf 'more\n' >> "$WORK/lenses/README.md"
out=$(cd "$WORK/lenses" && "$RESOLVE" resolve 2>/dev/null | tail -1)
check "prose skips tests" "prose only" "$(field "$out" .lenses.tests.skipped_by)"
check "prose skips dependencies as prose" "prose only" "$(field "$out" .lenses.dependencies.skipped_by)"
check "prose with no boundary skips security" "no security surface" "$(field "$out" .lenses.security.skipped_by)"

# Agent instructions are Markdown that is executed, so they are code and a boundary.
mkdir -p "$WORK/lenses/skills/x"
printf 'do the thing\n' > "$WORK/lenses/skills/x/SKILL.md"
out=$(cd "$WORK/lenses" && "$RESOLVE" resolve 2>/dev/null | tail -1)
check "agent instructions are not prose" "true" "$(field "$out" .lenses.tests.dispatch)"
check "agent instructions are a security boundary" "true" "$(field "$out" .lenses.security.dispatch)"
check "ten lines or fewer skips maintainability" "small change" "$(field "$out" .lenses.maintainability.skipped_by)"
check "no manifest skips dependencies" "no manifest" "$(field "$out" .lenses.dependencies.skipped_by)"
rm -rf "$WORK/lenses/skills"

seq 1 20 > "$WORK/lenses/lib.rb"
printf '{}\n' > "$WORK/lenses/package.json"
out=$(cd "$WORK/lenses" && "$RESOLVE" resolve 2>/dev/null | tail -1)
check "a manifest dispatches dependencies" "true" "$(field "$out" .lenses.dependencies.dispatch)"
check "a larger change dispatches maintainability" "true" "$(field "$out" .lenses.maintainability.dispatch)"
check "no interface file skips ui" "no interface" "$(field "$out" .lenses.ui.skipped_by)"
check "no boundary and no sink skips security" "no security surface" "$(field "$out" .lenses.security.skipped_by)"
check "no contract file skips compatibility" "no contract surface" "$(field "$out" .lenses.compatibility.skipped_by)"
mkdir -p "$WORK/lenses/db/migrations"
printf 'ALTER TABLE t DROP COLUMN c;\n' > "$WORK/lenses/db/migrations/002_drop.sql"
out=$(cd "$WORK/lenses" && "$RESOLVE" resolve 2>/dev/null | tail -1)
check "a migration dispatches compatibility" "true" "$(field "$out" .lenses.compatibility.dispatch)"
rm -f "$WORK/lenses/package.json"
out=$(cd "$WORK/lenses" && "$RESOLVE" resolve 2>/dev/null | tail -1)
check "a migration alone is not a manifest" "no manifest" "$(field "$out" .lenses.dependencies.skipped_by)"
rm -rf "$WORK/lenses/db"
printf 'system("ls")\n' >> "$WORK/lenses/lib.rb"
out=$(cd "$WORK/lenses" && "$RESOLVE" resolve 2>/dev/null | tail -1)
check "a sink in the diff dispatches security" "true" "$(field "$out" .lenses.security.dispatch)"

echo "== classify separates the base from the branch's own work =="
scratch_repo "$WORK/classify"
commit "$WORK/classify" a.txt base base
base_sha=$(git -C "$WORK/classify" rev-parse HEAD)
git -C "$WORK/classify" checkout -q -b feature
printf 'branch\n' >> "$WORK/classify/a.txt"
git -C "$WORK/classify" commit -q -am "on the branch"
printf 'uncommitted\n' >> "$WORK/classify/a.txt"
printf 'new\n' > "$WORK/classify/fresh.txt"
out=$(cd "$WORK/classify" && "$RESOLVE" resolve 2>/dev/null | tail -1)
classify() { (cd "$WORK/classify" && "$RESOLVE" classify "$out" "$1" "$2"); }
check "a line from the base" "pre-existing $base_sha" "$(classify a.txt 1)"
check "a line an earlier branch commit wrote" "this-branch" "$(classify a.txt 2)"
check "an uncommitted line" "this-branch" "$(classify a.txt 3)"
check "a line in an untracked file" "this-branch" "$(classify fresh.txt 1)"
# The head is the base itself. Uncommitted work is still told apart from it; a committed
# scope is not, since every line would test as pre-existing.
git -C "$WORK/classify" checkout -q -- a.txt
rm "$WORK/classify/fresh.txt"
git -C "$WORK/classify" checkout -q main
printf 'uncommitted\n' >> "$WORK/classify/a.txt"
out=$(cd "$WORK/classify" && "$RESOLVE" resolve 2>/dev/null | tail -1)
check "on the base, a committed line" "pre-existing $base_sha" "$(classify a.txt 1)"
check "on the base, an uncommitted line" "this-branch" "$(classify a.txt 2)"
git -C "$WORK/classify" checkout -q -- a.txt
out=$(cd "$WORK/classify" && "$RESOLVE" resolve --scope HEAD 2>/dev/null | tail -1)
case "$(classify a.txt 1)" in
  unknown:*) echo "  ok    a head contained in the base is unknown" ;;
  *) echo "  FAIL  a head contained in the base is unknown: got '$(classify a.txt 1)'" >&2
     failures=$((failures + 1)) ;;
esac

if [ "$failures" -gt 0 ]; then
  echo "$failures check(s) failed" >&2
  exit 1
fi
echo "all checks passed"
