#!/usr/bin/env bash
# Resolve "what code is under review" once, in code, and write it down.
#
# Several tools here -- /wtf-code-review and its lenses, wtf-change-reviewer,
# wtf-design-reviewer, wtf-code-verify, wtf-prod-impact -- work the scope out from
# prose instructions. On the full pass that is nine lens agents beside the reviewer,
# each running its own git commands, and "the same scope" holds only for as long as every
# one of them derives it identically. This produces the diff once, writes it to a file,
# and hands every agent the path.
#
# The second thing it settles is whether the working tree actually holds the code under
# review. Reviewing HEAD~3, or a branch that is not checked out, is ordinary -- and in
# both the files on disk are not the files being reviewed. An agent reading the working
# tree there judges the wrong code, and an agent drops a finding it cannot locate, so
# the mismatch does not add noise: it silently deletes true findings. Hence
# `correspondence`, which callers disclose and adapt to rather than abort on.
#
# One invariant the consumers rely on: **if manifest.json exists, the scope is non-empty.**
# Every path that would describe an empty scope either falls through to the next step or
# exits without writing anything. An empty diff on disk is indistinguishable from a
# collapsed range, and that confusion is a confident report about nothing.
#
# What it deliberately does not do: resolve a prose *subject* ("login and
# authentication"). There is no diff to produce. Prose exits 2 -- a distinct code, so a
# caller can branch to its subject path without parsing an error string. A single token
# that is simply not a ref or a path is a caller error and exits 1, because a typo'd
# branch name routed into the subject procedure returns a confident review of a scope
# nobody asked for.
#
# Written for bash 3.2 (the macOS system bash), so no associative arrays, no mapfile.
#
# Usage:
#   resolve-scope.sh resolve [--scope <ref|range|path|PR#|PR-url>] [--base <ref>]
#   resolve-scope.sh classify <artifact-dir> <path> <line>
#   resolve-scope.sh base
#
# The subcommands have different callers. `resolve` serves the review tools named above,
# and `classify` answers one question about a line for the agents `resolve` handed an
# artifact to: was it already on the base, or is it this branch's work. `base` is called
# on its own by /wtf-create-pr and wtf-ship-it, which need the default branch and never
# read scope.diff or manifest.json -- so a change to `base`'s output or its
# die-rather-than-default behaviour reaches a caller that none of the paragraphs above
# describe.

set -Eeuo pipefail

# Exit 2 is a contract: it means "the scope is prose, run the subject procedure", and a
# caller that reads it will happily review an area of behaviour named after a real commit.
# jq exits 2 on a system error of its own -- a truncated or missing --slurpfile input, a
# full $TMPDIR -- and under `set -e` that status would become this script's.
#
# The deliberate `exit 2` below needs no exemption here: bash runs no ERR trap for an
# explicit exit, so the only status this trap ever sees is a command's.
trap 'rc=$?; [ "$rc" -ne 2 ] || rc=1; exit "$rc"' ERR

WARNINGS=()
FELL_THROUGH=()
FETCH_WARNING=""
FILE_LIST_SOURCE=git-apply-numstat
CHANGED_LINES=""
STUBBED_UNTRACKED=false
SHAPE=""
PR_NUMBER=""
CORRESPONDENCE=""
CORRESPONDENCE_NOTE=""

# Set by resolve_diff_for_shape: the commit the diff is of, a human label for it, the
# command that produced it, and which fall-through step settled an unnamed scope.
SCOPE_HEAD=""
HEAD_LABEL=""
RESOLVED_BY=""
RESOLUTION_STEP=explicit

# Untracked files above this go into the diff as a stub rather than inline. A single
# untracked 200MB CSV would otherwise become a 200MB scope.diff that nine agents are
# each told to read in full.
MAX_INLINE_BYTES=1048576
# And a budget across all of them, because the per-file cap alone does not bound the total:
# four hundred files of just under the per-file limit clear every check individually and
# still build a diff nobody can read. Ten times the per-file cap -- high enough that
# ordinary untracked work never trips it, low enough to bite well before nine agents'
# context does.
MAX_UNTRACKED_TOTAL_BYTES=10485760
# Past this many untracked files the per-file `git diff` calls dominate the run, so say so
# rather than appearing to hang.
UNTRACKED_NOISY_COUNT=500
# Context wide enough that a lens can judge most hunks without opening the file. On replayed
# reviews it cut lens cost by two thirds with the same findings fixed. A PR keeps
# `gh pr diff`'s three lines: its hunks are what a posted comment has to anchor in.
DIFF_CONTEXT=-U25
# Directories whose files are tests or fixtures, left out of `changed_lines`.
TEST_DIRS='["test","tests","spec","__tests__","fixtures"]'

warn() {
  WARNINGS+=("$*")
}

flush_warnings() {
  [ ${#WARNINGS[@]} -eq 0 ] || printf 'warning: %s\n' "${WARNINGS[@]}" >&2
  [ -z "$FETCH_WARNING" ] || echo "warning: $FETCH_WARNING" >&2
}

# Flush what was collected before exiting. Without this the diagnostic that explains a
# failure is printed on the success path and discarded on the failure path -- exactly
# backwards, since the failure is when a reader needs it.
die() {
  flush_warnings
  echo "error: $*" >&2
  exit 1
}

# Resolves the main checkout even when invoked from inside a linked worktree, where
# --show-toplevel returns the enclosing worktree. Same reason as baseline-worktree.sh.
repo_root() {
  git rev-parse --git-common-dir >/dev/null 2>&1 || die "not inside a git repository"
  dirname "$(git rev-parse --path-format=absolute --git-common-dir)"
}

# owner/repo for the origin remote, from the local config -- no network. Handles the scp
# form (git@host:o/r), the URL forms, and a trailing .git.
# Empty output rather than a failure when there is no origin: this runs inside a command
# substitution, so a non-zero return would take `set -e` with it and exit carrying git's
# own status -- which for a missing remote is 2, the code callers read as "this is a
# subject". The caller checks for empty and reports the real cause.
remote_slug() {
  local url
  url="$(git remote get-url origin 2>/dev/null)" || return 0
  printf '%s' "$url" | sed -e 's|\.git$||' -e 's|^.*://[^/]*/||' -e 's|^.*:||'
}

# Guarded like jq and gh below: this runs before either of their checks, so an image
# without perl died on a bare `shasum: command not found` and exit 127.
#
# Captured into a variable rather than piped straight into `cut`: sha256_stdin's `die`
# runs as a pipeline element, so it exits that subshell alone. Every caller interpolates
# hash12 into a larger string, which would then be built from an empty hash and used to
# name a directory -- the run limping on past a failure it already reported.
hash12() {
  local h
  h="$(printf '%s' "$1" | sha256_stdin)" || exit 1
  printf '%s' "${h:0:12}"
}

# One place, because there are two callers and a bare `shasum` in either dies with
# `command not found` and exit 127 rather than a named cause.
sha256_stdin() {
  if command -v shasum >/dev/null 2>&1; then
    shasum -a 256
  elif command -v sha256sum >/dev/null 2>&1; then
    sha256sum
  else
    die "neither shasum nor sha256sum is installed; one is needed to hash the scope"
  fi
}

# Take the first candidate that resolves to a commit. Validating the result rather than
# trusting the source is the whole point: origin/HEAD can be a dangling symbolic ref after
# the upstream default branch is renamed, a local name can be missing in a fresh clone, and
# the prefix can be stripped off a ref that needed it. All three produce a base that looks
# resolved and is not.
#
# Written as `if ... then ... fi` rather than the `&& base=$c && break` form this is lifted
# from: that statement's value is 1 when a candidate misses, which under `set -e` kills the
# script on the first non-resolving candidate -- in exactly the repos the loop exists for.
resolve_default_branch() {
  local c
  for c in "$(git symbolic-ref --short refs/remotes/origin/HEAD 2>/dev/null || true)" \
           origin/main origin/master origin/trunk main master trunk; do
    [ -n "$c" ] || continue
    if git rev-parse --verify --quiet "$c^{commit}" >/dev/null 2>&1; then
      echo "$c"
      return 0
    fi
  done
  return 1
}

# A wall-clock ceiling on a network call that has none of its own -- gh sets no client
# timeout, so a connection that establishes and then goes silent hangs for as long as
# the peer holds it open. `timeout` is GNU and `gtimeout` is its Homebrew name; where
# neither is installed the call runs unbounded rather than not at all, since a missing
# bound is worse than a missing resolver.
#
# It bounds *duration*, not idleness, so a slow-but-progressing transfer can hit it: a
# few thousand files over a metered link is a real diff, not a hang. Hence the override
# -- the alternative is a hard failure recoverable only by editing this file.
WTF_SCOPE_TIMEOUT="${WTF_SCOPE_TIMEOUT:-30}"
run_bounded() {
  local timeout_bin=""

  if command -v timeout >/dev/null 2>&1; then
    timeout_bin="timeout"
  elif command -v gtimeout >/dev/null 2>&1; then
    timeout_bin="gtimeout"
  fi

  if [ -n "$timeout_bin" ]; then
    "$timeout_bin" "$WTF_SCOPE_TIMEOUT" "$@"
  else
    "$@"
  fi
}

# Refresh the base before it is used as a merge base. A stale remote-tracking ref does not
# fail, it just moves the merge base back, and the review scope grows to include commits
# nobody asked to review. Non-fatal on purpose -- offline review is legitimate -- so the
# failure is recorded and disclosed instead of raised.
#
# Bounded, because "non-fatal" is not the same as "non-blocking": with --quiet and stderr
# discarded, a remote that black-holes SYNs would otherwise stall every review for the OS
# TCP timeout -- 75 seconds, silently, before any agent is dispatched.
fetch_base() {
  local base=$1 remote branch
  case "$base" in
    # A local name is only ever chosen when no remote-tracking ref resolved, so there is no
    # remote for it to be behind. Warning there would put a staleness note on every review
    # in a local-only repo, which spends the credibility of the real one.
    */*) remote="${base%%/*}"; branch="${base#*/}" ;;
    *)   return 0 ;;
  esac
  # Three bounds, because none of them covers the others. ConnectTimeout stops a
  # remote that black-holes SYNs, but only during connection setup; the HTTP
  # low-speed pair stops a transfer that stalls, but only over HTTP; and neither
  # bounds an ssh session that connects and then goes quiet. run_bounded is the
  # only one that holds whatever the transport does.
  if ! run_bounded env GIT_TERMINAL_PROMPT=0 \
       GIT_SSH_COMMAND='ssh -o ConnectTimeout=5 -o BatchMode=yes -o ServerAliveInterval=5 -o ServerAliveCountMax=2' \
       GIT_HTTP_LOW_SPEED_LIMIT=1000 GIT_HTTP_LOW_SPEED_TIME=10 \
       git fetch --quiet "$remote" "$branch" 2>/dev/null; then
    FETCH_WARNING="git fetch $remote $branch failed; the merge base may be behind $remote"
  fi
}

# Create one directory level, refusing anything somebody else could have planted. Each
# level is made non-recursively, so `mkdir -p` cannot walk down through a symlink on the
# way, and both tests run against that level itself.
#
# Reports through its exit status and writes nothing to stdout, for the reason hash12
# spells out: a `die` inside a command substitution exits only that subshell.
# A directory is only as private as every directory above it. If any ancestor can be
# renamed by somebody else, they can swap a validated tree for their own after the
# check has passed -- so the leaf mode test alone protects nothing.
#
# World-writable is safe *only* with the sticky bit, which is the whole reason /tmp at
# 1777 is a normal place to work: without `t`, anyone may rename anyone's entries.
# Ownership by root is accepted for the same reason -- the system owns /, /tmp and
# /var/folders, and requiring our own uid there would refuse every real path.
#
# Fails closed. `find` printing nothing is not the same as `find` failing, and testing
# its output alone accepted a directory it could not stat at all.
path_is_unsafe() {
  local dir=$1 out rc=0
  out="$(find "$dir" -maxdepth 0 \( \( -perm -g+w -o -perm -o+w \) ! -perm -1000 \) 2>/dev/null)" || rc=$?
  [ "$rc" -eq 0 ] || return 0
  [ -z "$out" ] || return 0
  [ -O "$dir" ] || [ -n "$(find "$dir" -maxdepth 0 -user root 2>/dev/null)" ] || return 0
  return 1
}

# Every component from / down, because TMPDIR itself may be the weak link.
#
# Walked on the *physical* path, and symlink-ness is not what is tested here: on macOS
# /tmp is a symlink to /private/tmp, so rejecting every symlinked component refuses
# every run on the platform this is written for. What matters is whether the directory
# the path really lands on can be renamed by somebody else. The levels this script
# creates are tested for being symlinks by their own callers, where a planted link is
# a redirection rather than a system layout.
#
# An array rather than a string: a TMPDIR with a space in it is ordinary on macOS.
ensure_safe_ancestry() {
  local dir=$1 what=$2 c
  local real
  real="$(cd "$dir" 2>/dev/null && pwd -P)" || real=""
  [ -n "$real" ] || real=$dir
  local p=$real
  local chain=()
  while :; do
    chain=("$p" ${chain[@]+"${chain[@]}"})
    case "$p" in /|.|"") break ;; esac
    p="$(dirname "$p")"
  done
  for c in ${chain[@]+"${chain[@]}"}; do
    [ -e "$c" ] || continue
    path_is_unsafe "$c" && die "$c is writable by other users, or could not be inspected; refusing to $what under it. Fix with: chmod go-w '$c'"
    :
  done
}

ensure_private_dir() {
  local dir=$1 what=$2
  [ ! -L "$dir" ] || die "$dir is a symlink; refusing to $what under it."
  mkdir -m 700 "$dir" 2>/dev/null || [ -d "$dir" ] \
    || die "cannot create $dir to hold the scope."
  [ -O "$dir" ] || die "$dir is not owned by you; refusing to $what under it."

  # Ownership is not enough, and neither is this level alone: every directory above it
  # is part of the same question.
  ensure_safe_ancestry "$dir" "$what"
}

# Keyed on the repo *and* the scope. The repo half carries a hash of the absolute path
# because two checkouts can share a basename -- for baseline-worktree.sh that collision is
# loud, since `git worktree add` refuses an existing directory, but here it would silently
# hand one repo's diff to the other's agents. The scope half keeps two scopes in one repo
# from overwriting each other.
scope_out_dir() {
  local scope=$1 root=$2 tmp slug
  tmp="${TMPDIR:-/tmp}"
  slug="$(printf '%s' "${scope:-auto}" | tr -c 'A-Za-z0-9._-' '-' | cut -c1-40)"
  echo "${tmp%/}/wtf-scope/$(basename "$root")-$(hash12 "$root")/${slug}-$(hash12 "${scope:-auto}")"
}

# A phrase that names the default scope rather than a revision. `/wtf-code-review this
# branch` is the natural way to ask for the default, and the argument-hint teaches the
# vocabulary -- it offers "branch" and describes the default as "else the branch" -- but
# the phrase has a space in it, so the shape dispatch below reads it as a subject and the
# caller runs the subject procedure against prose no file implements.
#
# The list is deliberately closed: it holds only phrases meaning *the default*, never one
# describing a different scope. "the last three commits" and "the auth changes" are a
# revision and a subject respectively and must stay that way, or this becomes a natural
# language parser with no boundary.
is_default_scope_phrase() {
  # Lower-cased and trimmed, so trailing whitespace and capitals do not decide it.
  local p
  p="$(printf '%s' "$1" | tr '[:upper:]' '[:lower:]' | sed 's/^[[:space:]]*//; s/[[:space:]]*$//')"
  case "$p" in
    "this branch"|"the branch"|"current branch"|"the current branch") return 0 ;;
    "this diff"|"the diff"|"this change"|"this changeset") return 0 ;;
    "my changes"|"these changes"|"the changes"|"current changes") return 0 ;;
    "working tree"|"the working tree"|"my working tree") return 0 ;;
    "uncommitted"|"uncommitted changes") return 0 ;;
  esac
  return 1
}

# Sets SHAPE, and PR_NUMBER for a pull request. Assigns to globals rather than echoing,
# because `shape="$(scope_shape_of ...)"` runs in a subshell, and every `warn` raised in
# here would be appended to a copy of WARNINGS that is discarded when it returns.
#
# `scope` has already been rewritten to a repo-relative path by the caller where it named
# one. Order matters: a PR before a ref because bare digits almost never name one, a ref
# before a path because that is git's own convention, a path last. Where digits name both a
# PR and a local name, the scope is refused rather than ordered.
scope_shape_of() {
  local scope=$1 full is_ref branch_ref url_slug here_slug
  [ -n "$scope" ] || { SHAPE=worktree; return 0; }

  # A leading dash reaches `git diff` in option position, where `--output=<path>` truncates
  # and overwrites that path. The scope is not always the user's own typing -- a parent
  # agent composes it after reading the tree under review -- so this is refused outright.
  case "$scope" in
    -*) die "a scope may not begin with '-': $scope" ;;
  esac

  # "PR 123", "PR #123" and "pr#123" are how a PR is typed in prose: read them as #123.
  # The same string naming a ref or a path keeps that reading, as it always had.
  if [[ $scope =~ ^[Pp][Rr][[:space:]]*#?([0-9]+)$ ]] && [ ! -e "$scope" ] &&
    ! git rev-parse --verify --quiet "$scope" >/dev/null 2>&1; then
    SHAPE="pr"; PR_NUMBER="${BASH_REMATCH[1]}"; return 0
  fi

  case "$scope" in
    */pull/[0-9]*)
      # A URL names a repository as well as a number, and dropping that half is how
      # `https://github.com/someone-else/repo/pull/123` becomes `gh pr diff 123` against
      # *this* repo -- publishing an unrelated PR's diff while reporting the URL as its
      # scope. Everything downstream (the merge base, the correspondence, the blob reads)
      # is local anyway, so a foreign PR has no meaning here and is refused rather than
      # retargeted.
      SHAPE="pr"
      PR_NUMBER="${scope##*/pull/}"; PR_NUMBER="${PR_NUMBER%%/*}"
      url_slug="${scope#*://}"; url_slug="${url_slug#*/}"; url_slug="${url_slug%%/pull/*}"
      here_slug="$(remote_slug)"
      [ -n "$here_slug" ] \
        || die "cannot tell which repository this checkout is; pass the PR number rather than a URL"
      [ "$(printf '%s' "$url_slug" | tr '[:upper:]' '[:lower:]')" \
        = "$(printf '%s' "$here_slug" | tr '[:upper:]' '[:lower:]')" ] \
        || die "that PR URL is for $url_slug, but this checkout is $here_slug. Review it from a checkout of that repository."
      return 0 ;;
    '#'[0-9]*)     SHAPE="pr"; PR_NUMBER="${scope#\#}"; return 0 ;;
    ''|*[!0-9]*)   ;;
    *)
      # Bare digits almost never name a ref, but an abbreviated SHA is all decimal digits
      # about one time in twenty-seven at seven characters, and both readings of one then
      # exist at once. Only from seven does a commit prefix count: `^{commit}` accepts a
      # unique prefix from four, and would refuse an ordinary PR number whenever some SHA
      # happened to begin with it. A named ref counts at any length.
      #
      # Taken as a PR it either publishes an unrelated PR's diff or dies on
      # a number GitHub has never issued, never mentioning the commit that was sitting
      # right there -- and `gh`'s failure does not distinguish "no such PR" from a token
      # or network problem, so no fallback can tell which happened. Refuse and name both
      # readings instead. `^!` is not a way to say which was meant: `rev-parse --verify`
      # rejects it, so it reads as whatever ref it is suffixed to or fails as neither a
      # ref nor a path -- never as the single commit it looks like.
      #
      # Matched on `refs/*` rather than tested with `show-ref`, which matches a pattern
      # from the tail of the full name: `show-ref -- 4521` matches `refs/heads/feature/4521`
      # and would refuse a PR number in any repo that names branches after tickets. The
      # name test has to be exact, and `symbolic-full-name` is exact. It also covers the
      # case `^{commit}` misses on its own -- a tag pointing at a blob resolves to
      # `refs/tags/<name>` here, where `^{commit}` fails and would hand a local ref to
      # `gh pr diff` as a PR number.
      full="$(git rev-parse --symbolic-full-name "$scope" 2>/dev/null || true)"
      case "$full" in refs/*) ;; *) full="" ;; esac
      # An *ambiguous* name -- a branch and a tag both carrying it -- resolves to neither
      # above, and the branch spelling would then be the one reading never offered. Asked
      # for by full path, because `--verify` matches that path exactly where a bare pattern
      # matches from the tail.
      branch_ref=""
      if git show-ref --verify --quiet "refs/heads/$scope" 2>/dev/null; then
        branch_ref="refs/heads/$scope"
      fi
      if [ -n "$full" ] || [ -n "$branch_ref" ] \
        || { [ "${#scope}" -ge 7 ] \
             && git rev-parse --verify --quiet "$scope^{commit}" >/dev/null 2>&1; }; then
        case "$full" in
          # A branch means "against its merge base"; `^0` would answer its tip commit
          # alone, which is a narrower scope than the one that was asked for. The full ref
          # spelling is the one that survives this branch and still reads as a branch.
          refs/heads/*|refs/remotes/*)
            die "'$scope' is both a PR number and a branch in this checkout. Pass '#$scope' for the PR, or '$full' for the branch." ;;
        esac
        if [ -n "$branch_ref" ]; then
          die "'$scope' is a PR number and an ambiguous ref in this checkout -- a branch and a tag both carry it. Pass '#$scope' for the PR, '$branch_ref' for the branch, or '$scope^0' for the commit the bare name resolves to."
        fi
        if git rev-parse --verify --quiet "$scope^{commit}" >/dev/null 2>&1; then
          die "'$scope' is both a PR number and a commit in this checkout. Pass '#$scope' for the PR, or '$scope^0' for the commit."
        fi
        die "'$scope' is both a PR number and a ref in this checkout, and that ref does not name a commit, so there is no revision spelling to offer. Pass '#$scope' for the PR, or rename the ref."
      fi
      SHAPE="pr"; PR_NUMBER="$scope"; return 0 ;;
  esac

  case "$scope" in
    # HEAD names one commit, and the auto fall-through's third step reads it as exactly
    # that. Left to the symbolic-name test below it resolves to refs/heads/<branch> and is
    # read as the whole branch, so one commit would mean two scopes depending on whether it
    # was spelled HEAD or HEAD~0.
    HEAD|@) SHAPE=commit; return 0 ;;
    *..*)   SHAPE=range;  return 0 ;;
  esac

  # Matched against refs/, not merely tested for emptiness: `rev-parse
  # --symbolic-full-name` echoes an argument it does not recognise straight back, so a bare
  # `-n` test reads every path as a ref and sends it to be diffed as a commit.
  full="$(git rev-parse --symbolic-full-name "$scope" 2>/dev/null || true)"
  case "$full" in
    refs/*) is_ref=true ;;
    *)      is_ref=false ;;
  esac
  if [ "$is_ref" = true ] || git rev-parse --verify --quiet "$scope^{commit}" >/dev/null 2>&1; then
    # The collision is disclosed once, here, before the split below -- a branch that shares
    # a name with a file is the same ambiguity as a tag that does, and warning on only one
    # of them means the quieter case is the one nobody hears about.
    [ -e "$scope" ] && warn "'$scope' is both a ref and a path; read as a ref (pass ./$scope for the path)"
    case "$full" in
      # A branch means "against its merge base"; any other commit-ish means that commit
      # alone. Conflating them reviews one commit of a branch that has many.
      refs/heads/*|refs/remotes/*) SHAPE=branch; return 0 ;;
    esac
    SHAPE=commit
    return 0
  fi
  [ -e "$scope" ] && { SHAPE=path; return 0; }

  # Prose and a typo need different answers, and one exit code cannot carry both. Callers
  # treat exit 2 as "this is a subject" and run the subject procedure; a mistyped branch
  # name sent down that path returns a confident review of a scope nobody asked for.
  case "$scope" in
    *[[:space:]]*)
      cat >&2 <<EOF
error: not a PR, a range, a ref or an existing path: $scope
  Read as a subject -- prose naming an area of behaviour. There is no diff to resolve and
  this is the wrong tool; the caller classifies subjects itself.
EOF
      exit 2 ;;
  esac
  die "'$scope' resolves to neither a ref nor a path. Check the spelling, or fetch the branch first. (Prose naming an area of behaviour is a subject, and exits 2.)"
}

# Untracked files are uncommitted work that `git diff` never lists, and a new source file
# beside a Markdown edit is exactly the change that would otherwise pass as prose. They go
# into the same diff as everything else so no agent has to rediscover them.
#
# --no-index against /dev/null produces a real `new file mode` hunk with the right path,
# and reduces a binary to a single "Binary files ... differ" line, so neither needs
# synthesising here. It exits 1 whenever the files differ, which is always -- unguarded,
# that kills the script on the first untracked file.
append_untracked() {
  local out=$1 filter=$2 f rc size count=0 pending total=0 over_budget=false noted=false list

  # Enumerated once, into a file. The walk below needs the same list, and on a large
  # checkout this traversal is the expensive part -- but the reason it is a file rather
  # than a second identical command is correctness: two enumerations can disagree, and
  # the count on stderr would then describe a set other than the one folded into the diff.
  # It lands beside scope.diff and is removed here, the way files.json is.
  list="$(dirname "$out")/untracked.list"
  git ls-files --others --exclude-standard -z ${filter:+-- "$filter"} > "$list"
  pending="$(tr -cd '\0' < "$list" | wc -c | tr -d ' ')"

  # Straight to stderr, and before the walk rather than after it. This exists to explain
  # a wait -- two processes per file -- and `warn` only queues a line for the flush that
  # happens once the manifest is written, which is after the slow part is over.
  if [ "${pending:-0}" -gt "$UNTRACKED_NOISY_COUNT" ]; then
    echo "note: folding $pending untracked files into the diff; this takes a moment." >&2
    noted=true
  fi

  while IFS= read -r -d '' f; do
    count=$((count + 1))

    # Skipped once the budget is gone: past that point the file is stubbed whatever its
    # size, so the probe buys nothing but a process per file.
    if [ "$over_budget" = true ]; then
      size=0
    else
      size="$(wc -c < "$f" 2>/dev/null | tr -d ' ')" || size=0
    fi
    if [ "$over_budget" = false ] \
       && [ $((total + ${size:-0})) -gt "$MAX_UNTRACKED_TOTAL_BYTES" ]; then
      over_budget=true
      warn "untracked files passed ${MAX_UNTRACKED_TOTAL_BYTES} bytes in total; the rest are stubbed rather than inlined"
    fi
    if [ "$over_budget" = true ] || [ "${size:-0}" -gt "$MAX_INLINE_BYTES" ]; then
      # The same shape git uses for a binary, so `git apply --numstat` still counts the
      # file and it survives into the file list. Dropping it instead would narrow the
      # scope without saying so.
      {
        printf 'diff --git a/%s b/%s\n' "$f" "$f"
        printf 'new file mode 100644\n'
        printf 'index 0000000..0000000\n'
        printf 'Binary files /dev/null and b/%s differ\n' "$f"
      } >> "$out"
      STUBBED_UNTRACKED=true
      [ "$over_budget" = true ] \
        || warn "untracked file over ${MAX_INLINE_BYTES} bytes, stubbed rather than inlined: $f ($size bytes)"
      continue
    fi
    total=$((total + ${size:-0}))
    rc=0
    git diff --no-index -- /dev/null "$f" >> "$out" || rc=$?
    # Exit 1 is "they differ", which is every file here. Anything above it is a real
    # failure on one file, and one bad file must not cost the whole scope.
    [ "$rc" -le 1 ] || warn "could not diff untracked file: $f (git exit $rc)"
  done < "$list"
  rm -f "$list"
  if [ "$noted" = true ]; then
    warn "$count untracked files were folded into the diff; consider gitignoring what does not belong in a review"
  fi
}

# `git diff <ref>^!` is shorthand for `<ref>^ <ref>` and has no parent to name on a root
# commit, where the whole tree is the change. The `--` keeps a ref that is also a path from
# aborting the run with git's ambiguous-argument fatal.
diff_one_commit() {
  local ref=$1
  if git rev-parse --verify --quiet "$ref^" >/dev/null 2>&1; then
    git diff "$DIFF_CONTEXT" "$ref^!" --
  else
    git diff-tree -p "$DIFF_CONTEXT" --root "$ref" --
  fi
}

# The file list is projected from the finished artifact, never from a second git command.
# Two commands can disagree about what the scope holds; one artifact cannot disagree with
# itself, which is the whole reason the diff is materialised. `git apply --numstat` reads
# it, because it handles the two shapes a header parser silently drops -- a
# 100%-similarity rename, which has no `+++` line at all, and a mode-only change.
#
# -z and jq, not awk: a path may contain a newline, and the BSD awk on macOS cannot use NUL
# as a record separator at all -- it silently processes only the first record, which would
# report a one-file scope for a diff of twenty. jq is already required here for the
# manifest, so this costs no new dependency.
#
# The same numstat gives CHANGED_LINES, the lines added plus removed outside test and
# fixture directories. `git apply` names a rename by its new path only, and a binary file
# counts `-`, which is no lines. It is left empty, so the manifest says null, wherever it
# would undercount: under the fallback, since a header scrape cannot count, and when an
# untracked file was stubbed, since a stub stands in for text nobody counted.
files_from_diff() {
  local diff=$1 dest=$2
  if git apply --numstat -z "$diff" > "$dest.raw" 2>/dev/null; then
    jq -Rs 'split("\u0000") | map(select(length > 0) | sub("^[^\t]*\t[^\t]*\t"; ""))' \
      "$dest.raw" > "$dest"
    CHANGED_LINES="$(jq -Rs --argjson test_dirs "$TEST_DIRS" '
      split("\u0000")
      | [ .[] | capture("^(?<a>[-0-9]+)\t(?<d>[-0-9]+)\t(?<p>.*)$")?
          | (.p | ascii_downcase | split("/") | .[:-1]) as $dirs
          | select(($dirs - $test_dirs) == $dirs)
          | [.a, .d | tonumber? // 0] | add ]
      | add // 0' "$dest.raw")"
    [ "$STUBBED_UNTRACKED" = false ] || CHANGED_LINES=""
  else
    FILE_LIST_SOURCE=fallback-headers
    warn "git apply could not parse the diff; the file list was recovered from its headers and may be incomplete"
    # Both sides, because a deleted file's `+++` line is /dev/null. Scraping only `+++`
    # reports a change that deletes a source file and edits a README as prose-only, and
    # prose-only is what skips six lenses.
    # `|| :` because grep exits 1 when it selects nothing, which pipefail turns into a
    # silent abort -- on a rename-only or mode-only diff, which is exactly the shape that
    # reaches this fallback, and which the empty-file-list `die` below exists to report.
    sed -n -e 's|^+++ b/||p' -e 's|^--- a/||p' "$diff" \
      | { grep -v '^/dev/null$' || :; } \
      | sort -u \
      | jq -Rs 'split("\n") | map(select(length > 0))' > "$dest"
  fi
  rm -f "$dest.raw"
}

# Which of /wtf-code-review's lenses have a surface in this scope, decided from the file
# list, the changed-line count and one pattern over the diff -- never from a reading of
# the change, which is the author waving off a reviewer. Prints the manifest's `lenses`
# object: every lens, with `dispatch` and, where false, the check that excluded it.
#
# Every check errs towards dispatching: a lens sent to a thin surface costs a line in the
# report, and one never sent costs the finding without a word.
lens_plan() {
  local diff=$1 files=$2 sink=false
  # An added or removed line naming a shell, eval, deserialiser, file, query, HTML or URL
  # sink, a tool grant, or a secret. Removed lines count, so deleting a guard dispatches.
  if grep -qiE '^[+-].*(exec|spawn|system\(|popen|subprocess|child_process|shell=|eval\(|Function\(|unserialize|deserializ|pickle\.|yaml\.load|Marshal\.load|binary_to_term|readFile|writeFile|open\(|sendFile|path\.join|query\(|execute\(|raw\(|fragment\(|innerHTML|outerHTML|insertAdjacentHTML|dangerouslySetInnerHTML|document\.write|v-html|redirect|urlopen|requests\.|fetch\(|allowed-?tools|permissions|secret|passw|api_?key|private_?key|token|credential)' "$diff"; then
    sink=true
  fi
  jq --argjson sink "$sink" \
     --arg source "$FILE_LIST_SOURCE" \
     --arg changed_lines "$CHANGED_LINES" '
    def among($l): . as $x | $l | index($x) != null;
    def base: split("/") | last | ascii_downcase;
    def dirs: split("/") | .[:-1] | map(ascii_downcase);
    def ext: base | if test("[.]") then sub("^.*[.]"; "") else "" end;
    def markdown: ext | among(["md","markdown","rst","adoc"]);
    # Markdown an agent executes: a change to it is a change to what an agent does.
    def agent_instructions:
      markdown and ((base | among(["claude.md","agents.md","skill.md"]))
                    or (dirs | any(among(["claude",".claude","agents","commands","skills"]))));
    # An allowlist. `.txt` is absent on purpose: requirements.txt is a manifest.
    def prose:
      (agent_instructions | not)
      and (markdown or (base | among(["readme","license","changelog","notice"])));
    def manifest:
      (base | among(["package.json","package-lock.json","yarn.lock","pnpm-lock.yaml",
          "bun.lock","bun.lockb","npm-shrinkwrap.json","cargo.toml","cargo.lock","go.mod",
          "go.sum","pyproject.toml","poetry.lock","uv.lock","pdm.lock","pipfile",
          "pipfile.lock","setup.py","setup.cfg","gemfile","gemfile.lock","composer.json",
          "composer.lock","pom.xml","build.gradle","build.gradle.kts","mix.exs","mix.lock",
          "brewfile"]))
      or (base | test("^requirements.*[.](txt|in)$") or test("[.]gemspec$"));
    # Path words and formats where a shape another version or caller reads tends to live:
    # schemas, payloads, routes, exports, config. Compared with one trailing `s` dropped.
    def contract:
      (ext | among(["sql","proto","graphql","gql","avsc","thrift"]))
      or (ascii_downcase | [scan("[a-z0-9]+") | sub("s$"; "")]
          | any(among(["migration","migrate","schema","openapi","swagger","api","route",
              "router","controller","endpoint","handler","serializer","model","entity",
              "dto","event","message","job","worker","queue","consumer","producer",
              "topic","webhook","client","contract","cache","session","config","cli",
              "cmd","command"])))
      or (ascii_downcase | split("/") | any(test("_web$")));
    # Path words that mark an input boundary, compared with one trailing `s` dropped.
    def boundary:
      agent_instructions
      or (ascii_downcase | [scan("[a-z0-9]+") | sub("s$"; "")]
          | any(among(["router","route","controller","endpoint","handler","middleware",
              "plug","socket","channel","auth","session","token","password","secret",
              "credential","webhook","upload","api","config","sandbox","network","fetch",
              "tool","permission","workflow"])))
      or (ascii_downcase | split("/") | any(test("_web$")));
    # Templates often live inside code files, so this errs towards UI.
    def interface:
      (ext | among(["html","htm","css","scss","sass","less","js","mjs","cjs","jsx","ts",
          "tsx","vue","svelte","astro","heex","leex","eex","erb","hbs","njk","jinja",
          "twig","liquid"]))
      or (dirs | any(among(["live","components","templates","layouts","views","pages",
          "assets","static"]) or test("_web$")));

    . as $files
    | ($source == "git-apply-numstat") as $trusted
    | ($trusted and ($files | all(prose))) as $prose_only
    | ($trusted and $changed_lines != "" and ($changed_lines | tonumber) <= 10) as $small
    | def skip_when($checks):
        ($checks | map(select(.[0]) | .[1]) | first // null) as $why
        | if $why then {dispatch: false, skipped_by: $why} else {dispatch: true} end;
      {
        security: skip_when([
          [$trusted and ($sink | not) and ($files | any(boundary) | not), "no security surface"]]),
        tests: skip_when([[$prose_only, "prose only"]]),
        maintainability: skip_when([[$small, "small change"]]),
        resilience: skip_when([[$prose_only, "prose only"], [$small, "small change"]]),
        performance: skip_when([[$prose_only, "prose only"], [$small, "small change"]]),
        dependencies: skip_when([
          [$prose_only, "prose only"],
          [$trusted and ($files | any(manifest) | not), "no manifest"]]),
        compatibility: skip_when([
          [$prose_only, "prose only"],
          [$trusted and ($files | any(contract) | not), "no contract surface"]]),
        observability: skip_when([[$prose_only, "prose only"]]),
        ui: skip_when([
          [$prose_only, "prose only"], [$small, "small change"],
          [$trusted and ($files | any(interface) | not), "no interface"]])
      }' "$files"
}

# NUL-delimited into jq rather than split on newlines: a path or a warning containing a
# newline would otherwise arrive as two array elements.
json_array_from_lines() {
  printf '%s\0' "$@" | jq -Rs 'split("\u0000") | map(select(length > 0))'
}

# Sets CORRESPONDENCE and CORRESPONDENCE_NOTE. The note names the real head rather than a
# `<SCOPE_HEAD>` placeholder: it is the one field advertised as ready to paste, it is
# concatenated into `scope_line` verbatim, and on the relay hop where that line is the only
# channel a placeholder leaves the next agent with no head to read the code from.
#
# Direction matters, so the ancestor case is two states rather than one: reviewing HEAD~3
# leaves the checkout carrying commits the review does not cover, while reviewing an
# unmerged branch means the reviewed commits are not checked out at all. Those call for
# opposite disclosures. `unknown` is its own answer for a PR head that was never fetched --
# `divergent` there would report a comparison that was never made. And `same-dirty` is a
# value of its own because the rule every agent follows keys on exactly this field: a
# checkout sitting at the reviewed commit with uncommitted edits does *not* hold the
# reviewed code, and folding it into `same` leaves that state unrouted in the two agents
# that anchor and kill findings.
classify_correspondence() {
  local shape=$1 scope_head=$2 workspace_head=$3 workspace_dirty=$4 rc
  if [ "$shape" = worktree ] || [ "$shape" = path ]; then
    CORRESPONDENCE=workspace
    CORRESPONDENCE_NOTE="the scope is the working tree itself, so uncommitted state is the subject rather than a contaminant"
    return 0
  fi
  if [ -z "$scope_head" ] || ! git rev-parse --verify --quiet "$scope_head^{commit}" >/dev/null 2>&1; then
    CORRESPONDENCE=unknown
    CORRESPONDENCE_NOTE="the scope's head is not present locally, so no comparison with the checkout was possible; read the code from the diff rather than from disk"
    return 0
  fi
  if [ "$scope_head" = "$workspace_head" ]; then
    if [ "$workspace_dirty" = true ]; then
      CORRESPONDENCE="same-dirty"
      CORRESPONDENCE_NOTE="the checkout is at the reviewed commit but carries uncommitted edits, so a file on disk may not match the diff; read with git show $scope_head:<path>"
    else
      CORRESPONDENCE=same
      CORRESPONDENCE_NOTE="the checkout holds exactly the code under review"
    fi
    return 0
  fi
  rc=0; git merge-base --is-ancestor "$scope_head" "$workspace_head" || rc=$?
  case $rc in
    0) CORRESPONDENCE="scope-behind"
       CORRESPONDENCE_NOTE="the checkout is ahead of what is under review; a file read at its current contents may not match the diff" ;;
    # Only exit 1 means "not an ancestor". Anything above it means the question could not be
    # asked, which must not be reported as an answer.
    1) rc=0; git merge-base --is-ancestor "$workspace_head" "$scope_head" || rc=$?
       case $rc in
         0) CORRESPONDENCE="scope-ahead"
            CORRESPONDENCE_NOTE="the reviewed commits are not checked out; read them with git show $scope_head:<path> rather than from disk" ;;
         1) CORRESPONDENCE=divergent
            CORRESPONDENCE_NOTE="the checkout and the scope are on different lines of history; read files with git show $scope_head:<path>, never from disk" ;;
         *) CORRESPONDENCE=unknown
            CORRESPONDENCE_NOTE="the two heads could not be compared" ;;
       esac ;;
    *) CORRESPONDENCE=unknown
       CORRESPONDENCE_NOTE="the two heads could not be compared" ;;
  esac
}

# Resolved and fetched only where it is used. A PR, a range, a single commit, a path and a
# working tree that has uncommitted work all carry their own endpoints, and fetching for
# them buys a network round trip plus a `base_stale` flag that callers are told to disclose
# as "the scope may be wider than the branch" -- a claim that is false when the base cannot
# affect the scope at all.
BASE=""
BASE_SHA=""
BASE_RESOLVED=false
need_base() {
  [ "$BASE_RESOLVED" = true ] && return 0
  if BASE="$(resolve_default_branch)"; then
    BASE_RESOLVED=true
    fetch_base "$BASE"
    BASE_SHA="$(git rev-parse "$BASE")"
    return 0
  fi
  BASE=""
  return 1
}

# Produce the diff for the shape `scope_shape_of` settled on, and record the four
# facts about it that only this step knows.
#
# Lifted out of cmd_resolve, which was 300 lines and is the one function in this file
# that did not read like the rest of it. The three-step fall-through for an unnamed
# scope is the part that most needed a name of its own: it is the only place where
# *not* finding a diff is the normal outcome and the next step is the answer.
#
# Out-values travel as globals, the way SHAPE and CORRESPONDENCE already do, rather
# than as an echoed tuple -- there are four of them and one is a multi-word label.
resolve_diff_for_shape() {
  local scope=$1 diff=$2

  case "$SHAPE" in
    pr)
      command -v gh >/dev/null 2>&1 || die "scope '$scope' is a PR but gh is not installed"
      # gh pr diff is the single authority for a PR, and a failure is a stop rather than a
      # fallback. A locally computed base...head is a *different change*: the local base ref
      # may be stale, the PR may target a non-default base, and the PR may have been
      # rebased. Silently reviewing a near-miss is worse than not reviewing.
      # Bounded for the reason fetch_base is: gh sets no client timeout, so a proxy that
      # accepts the connection and then goes silent hangs the resolver indefinitely,
      # before any agent has been dispatched and with nothing on stderr.
      run_bounded gh pr diff "$PR_NUMBER" > "$diff" \
        || die "gh pr diff $PR_NUMBER failed or timed out. Not falling back to a local diff, which would review something other than the PR."
      SCOPE_HEAD="$(run_bounded gh pr view "$PR_NUMBER" --json headRefOid -q .headRefOid 2>/dev/null || true)"
      HEAD_LABEL="PR #$PR_NUMBER head"
      RESOLVED_BY="gh pr diff $PR_NUMBER"
      ;;
    range)
      git diff "$DIFF_CONTEXT" "$scope" -- > "$diff"
      # Split on the range operator, not on the last dot: `${scope##*.}` turns v1.0..v2.0
      # into `0`, which resolves to nothing, and the manifest then reports the scope's head
      # as absent while the checkout sits exactly on it.
      local rhs
      case "$scope" in
        *...*) rhs="${scope#*...}" ;;
        *)     rhs="${scope#*..}" ;;
      esac
      [ -n "$rhs" ] || rhs=HEAD
      SCOPE_HEAD="$(git rev-parse --verify --quiet "$rhs^{commit}" 2>/dev/null || true)"
      HEAD_LABEL="$scope"
      RESOLVED_BY="git diff $scope"
      ;;
    commit)
      diff_one_commit "$scope" > "$diff"
      SCOPE_HEAD="$(git rev-parse "$scope^{commit}")"
      HEAD_LABEL="$scope"
      RESOLVED_BY="git diff $scope^!"
      ;;
    branch)
      need_base || die "cannot resolve a default branch to diff '$scope' against; pass --base"
      local mb
      mb="$(git merge-base "$BASE" "$scope")" \
        || die "no merge base between $scope and $BASE"
      BASE_SHA="$mb"
      git diff "$DIFF_CONTEXT" "$mb...$scope" -- > "$diff"
      SCOPE_HEAD="$(git rev-parse "$scope^{commit}")"
      HEAD_LABEL="$scope"
      RESOLVED_BY="git diff \$(git merge-base $BASE $scope)...$scope"
      ;;
    path)
      git diff "$DIFF_CONTEXT" HEAD -- "$scope" > "$diff"
      append_untracked "$diff" "$scope"
      SCOPE_HEAD="$(git rev-parse HEAD)"
      HEAD_LABEL="working tree"
      RESOLVED_BY="git diff HEAD -- $scope, plus untracked files under it"
      ;;
    worktree)
      # The three-step order from scope-resolution.md: uncommitted work, else the branch
      # against its merge base, else the commit at HEAD. An empty result at any step means
      # *fall through*, never "no changes" -- so each step that produces nothing records
      # why, and the reasons are carried into the manifest even when a later step succeeds.
      git diff "$DIFF_CONTEXT" HEAD > "$diff"
      append_untracked "$diff" ""
      SCOPE_HEAD="$(git rev-parse HEAD)"
      HEAD_LABEL="working tree"
      RESOLVED_BY="git diff HEAD, plus untracked files"
      RESOLUTION_STEP=auto-1-worktree

      if [ ! -s "$diff" ]; then
        FELL_THROUGH+=("auto-1-worktree: no uncommitted or untracked changes")
        if need_base; then
          local mb2
          if mb2="$(git merge-base "$BASE" HEAD 2>/dev/null)"; then
            BASE_SHA="$mb2"
            git diff "$DIFF_CONTEXT" "$mb2...HEAD" > "$diff"
            SHAPE=branch
            HEAD_LABEL=HEAD
            RESOLVED_BY="git diff \$(git merge-base $BASE HEAD)...HEAD"
            RESOLUTION_STEP=auto-2-branch
            [ -s "$diff" ] || FELL_THROUGH+=("auto-2-branch: empty diff against the merge base with $BASE (standing on the default branch, or the branch has no commits of its own)")
          else
            FELL_THROUGH+=("auto-2-branch: no merge base between HEAD and $BASE")
          fi
        else
          FELL_THROUGH+=("auto-2-branch: no default branch resolved")
        fi
      fi

      if [ ! -s "$diff" ]; then
        diff_one_commit HEAD > "$diff"
        SHAPE=commit
        HEAD_LABEL=HEAD
        RESOLVED_BY="git show HEAD"
        RESOLUTION_STEP=auto-3-head
        if [ ! -s "$diff" ]; then
          FELL_THROUGH+=("auto-3-head: HEAD is an empty commit")
          die "nothing to review. $(printf '%s; ' "${FELL_THROUGH[@]}")Name a scope -- a ref, a range, a PR number or a path."
        fi
      fi
      ;;
  esac
}

# publish_scope <built-tree> <pointer>
#
# Published by flipping a pointer, never by deleting the old one: the out dir is keyed on
# repo and scope, so a second resolve of the same scope would otherwise `rm -rf` the
# manifest that the agents from the first one are reading by path.
publish_scope() {
  local final=$1 out=$2 parent root_dir link

  parent="$(dirname "$out")"
  root_dir="$(dirname "$parent")"

  # A real directory here predates this scheme; replace it once.
  [ -L "$out" ] || rm -rf "$out"

  # Swapped by rename, not by `ln -sfn` onto $out directly: BSD `ln -f` unlinks before it
  # links, leaving a window in which $out does not exist at all and a reader takes ENOENT
  # -- and "never neither" is the whole point. `mv -h` (BSD) and `mv -T` (GNU) each
  # rename *onto* the symlink rather than through it; NOT a plain `mv`, which follows an
  # existing symlink and deposits the new link inside the old target, leaving readers on
  # the stale tree. Where neither flag exists the direct form is still better than none.
  # `--` because the leaf name is derived, not chosen: scope_out_dir maps every character
  # outside [A-Za-z0-9._-] to `-`, so a scope of `#49` or `@` yields a name starting with
  # one and `ln` reads it as flags -- `ln: illegal option -- 4`, and no pointer published.
  link="$out.new.$$"
  ln -sfn -- "$(basename "$final")" "$link"
  if ! mv -h "$link" "$out" 2>/dev/null && ! mv -T "$link" "$out" 2>/dev/null; then
    rm -f "$link"
    ln -sfn -- "$(basename "$final")" "$out"
  fi

  # The swap orphans the previous target, which the old unconditional `rm -rf` used to
  # take with it. Pruned on age rather than immediately, because "not the current target"
  # and "nobody is reading it" are different things: an hour is far longer than any run
  # holds a manifest open, and $TMPDIR is purged on a timer anyway.
  #
  # Swept across every repo's parent rather than only this run's. The directory is keyed
  # on the repo path, so a scope resolved once -- or a checkout at a path never revisited
  # -- would otherwise hold its diff until the OS purges $TMPDIR: days on macOS, and on a
  # Linux box with no tmpfiles timer, never.
  find "$root_dir" -mindepth 2 -maxdepth 2 -type d -mmin +60 \
    ! -name "$(basename "$final")" -exec rm -rf {} + 2>/dev/null || :
  # Then the pointers whose target the sweep just took, and the parents left holding
  # nothing -- otherwise the sweep trades whole trees for dangling links and empty dirs.
  find "$root_dir" -mindepth 2 -maxdepth 2 -type l \
    -exec sh -c 'for l; do [ -e "$l" ] || rm -f "$l"; done' _ {} + 2>/dev/null || :
  find "$root_dir" -mindepth 1 -maxdepth 1 -type d -empty \
    -exec rmdir {} + 2>/dev/null || :
}

cmd_resolve() {
  local scope="" base_override=""
  while [ $# -gt 0 ]; do
    case "$1" in
      --scope) scope="${2?--scope needs a value}"; shift 2 ;;
      --base)  base_override="${2:?--base needs a ref}"; shift 2 ;;
      *) die "unknown argument: $1" ;;
    esac
  done

  local root out prefix
  command -v jq >/dev/null 2>&1 \
    || die "jq is required to write the manifest but is not installed (brew install jq)"
  # Probed here rather than left to the first hash. hash12 is only ever reached from
  # inside scope_out_dir's `echo`, so a `die` down there exits that substitution and
  # nothing else -- the run would carry on and name a directory with the hash missing.
  command -v shasum >/dev/null 2>&1 || command -v sha256sum >/dev/null 2>&1 \
    || die "shasum or sha256sum is required to hash the scope but neither is installed"
  root="$(repo_root)"

  # A relative path scope names something relative to where the caller stands, and the `cd`
  # below would silently re-root it at the repo top -- diffing a same-named directory the
  # caller did not mean, or, where no such name exists up there, failing the -e test and
  # being classified as prose. --show-prefix has to be read before the cd.
  prefix="$(git rev-parse --show-prefix 2>/dev/null || true)"
  cd "$root"
  git rev-parse --verify --quiet HEAD >/dev/null 2>&1 \
    || die "this repository has no commits; there is nothing to resolve a scope against"

  # Only when the bare name is not a ref. Rewriting first would let the caller's cwd
  # overturn the ref-before-path precedence below: the same argument would resolve as a
  # branch from the repo root and as a path from a subdirectory that happens to contain a
  # matching name -- two different reviews, chosen by where the caller stood, silently.
  if [ -n "$prefix" ] && [ -n "$scope" ] && [ -e "$prefix$scope" ]; then
    if git rev-parse --verify --quiet "$scope^{commit}" >/dev/null 2>&1; then
      warn "'$scope' is both a ref and a path under $prefix; read as a ref (pass ./$scope for the path)"
    else
      scope="$prefix$scope"
    fi
  fi

  # After the ref-and-path tests above and before the out dir is keyed, so a repo that
  # really has a branch or a file called `the branch` still resolves to it, and a phrase
  # that survives to here lands on the same artifact directory a bare invocation would --
  # it is the same scope, so it must not be a second cache entry. Announced rather than
  # silent: the manifest will say nothing was named, and that is only true after this.
  # The question here is only whether the name is taken, by any ref at all: a tag pointing
  # at a blob or a name both a branch and a tag carry must not fall through to the phrase
  # list, where a named ref would be answered with the default instead of an error.
  # Answering a different scope silently is the worst outcome this script has. Plain
  # `rev-parse --verify` succeeds on both, and on everything `^{commit}` would.
  #
  # `rev-parse --verify` and not `show-ref`, which matches a trailing path component rather
  # than the whole refname: with only `refs/heads/wip/uncommitted` present it called
  # `uncommitted` taken, so the translation was skipped and the run died.
  if [ -n "$scope" ] \
    && ! git rev-parse --verify --quiet "$scope" >/dev/null 2>&1 \
    && [ ! -e "$scope" ] \
    && is_default_scope_phrase "$scope"; then
    warn "'$scope' names the default scope, not a revision; resolving as if nothing were named"
    scope=""
  fi

  out="$(scope_out_dir "$scope" "$root")"
  scope_shape_of "$scope"

  if [ -n "$base_override" ]; then
    BASE="$base_override"
    # Fetched before it is validated, and validated before it is used. Setting
    # BASE_RESOLVED short-circuits need_base(), which is where the fetch otherwise lives,
    # so without this an explicit --base origin/main computes its merge base against
    # whatever the last fetch left behind. Fetching *first* matters too: a remote-tracking
    # ref that has never been fetched does not resolve yet, and validating ahead of the
    # fetch rejects a base that is perfectly reachable. fetch_base returns immediately for a
    # local name, so this costs nothing when the base is not a remote-tracking ref.
    fetch_base "$BASE"
    git rev-parse --verify --quiet "$BASE^{commit}" >/dev/null 2>&1 \
      || die "--base $BASE does not resolve to a commit"
    BASE_RESOLVED=true
    BASE_SHA="$(git rev-parse "$BASE")"
  fi

  # Every level this script creates is validated, and validated before anything is
  # written beneath it. With TMPDIR unset this lands in a world-writable /tmp, `mkdir -p`
  # accepts a directory somebody else created, and both components are predictable from
  # the repo path and the scope.
  #
  # Both levels, because checking only the leaf checks one level too deep: `wtf-scope` is
  # the fixed, publicly documented name an attacker plants, and a `mkdir -p` that walks
  # through their symlink creates the leaf *inside* their tree -- where it is not a
  # symlink and is owned by us, so it passes both tests. And before the diff rather than
  # after, because by then a planted symlink has already redirected scope.diff and
  # manifest.json.
  local parent
  parent="$(dirname "$out")"
  ensure_private_dir "$(dirname "$parent")" "write a scope"
  ensure_private_dir "$parent" "write a scope"

  # Build in an exclusive directory and publish it by flipping a symlink, so a consumer
  # that finds a manifest finds a complete scope.diff beside it. `mktemp -d` rather than a
  # $$ suffix: a pid is reused, and the old name's `rm -rf` would then delete the tree a
  # reader is holding.
  local tmp diff
  tmp="$(mktemp -d "$parent/$(basename "$out").XXXXXXXX")" \
    || die "cannot create a working directory under $parent"
  trap 'rm -rf "$tmp"' EXIT
  diff="$tmp/scope.diff"
  : > "$diff"
  resolve_diff_for_shape "$scope" "$diff"

  # The invariant. An empty artifact is the one thing a consumer must never be handed,
  # because a collapsed range and a genuinely empty change look identical on disk.
  if [ ! -s "$diff" ]; then
    die "--scope $scope resolved to an empty diff. That is not a verified absence of changes -- a collapsed range looks the same. Name a scope that has one."
  fi

  local workspace_head workspace_dirty=false workspace_untracked=false rc
  workspace_head="$(git rev-parse HEAD)"
  # An error from `git diff --quiet` must not read as clean, so the exit code is captured
  # and the three outcomes are separated rather than collapsed into a boolean.
  rc=0; git diff --quiet HEAD || rc=$?
  case $rc in
    0) ;;
    1) workspace_dirty=true ;;
    *) die "git diff --quiet HEAD failed (exit $rc); the state of the working tree is unknown" ;;
  esac
  # --directory collapses an untracked tree to one entry, which is all an emptiness test
  # needs; --no-empty-directory keeps an empty directory from reading as untracked work.
  [ -z "$(git ls-files --others --exclude-standard --directory --no-empty-directory)" ] \
    || workspace_untracked=true

  classify_correspondence "$SHAPE" "$SCOPE_HEAD" "$workspace_head" "$workspace_dirty"

  # Where the branch under review begins, which is a different question from `base_sha`.
  # `base_sha` is the comparison point for *this scope* and is null on every shape narrower
  # than a branch -- a single commit, a path, the working tree. An agent handed one of those
  # therefore cannot tell code an earlier commit of the same branch introduced from code that
  # has been on the default branch for years, so it reports both as pre-existing. That tier
  # means "somebody else's ticket, do not fix it here", and the fix path skips it unless the
  # user names it, so the effect is that a defect the branch introduced merges inside the very
  # PR that introduced it.
  #
  # No fetch of its own. `need_base` already fetched for the shapes that consult a base, and
  # for the rest this resolves the default branch locally. A stale remote-tracking ref only
  # moves the merge base backwards, which widens what counts as the branch's own work -- the
  # safe direction, since it over-reports work as this branch's rather than handing a real
  # defect to a ticket nobody writes.
  local branch_base_sha branch_base_ref
  branch_base_ref="$BASE"
  [ -n "$branch_base_ref" ] || branch_base_ref="$(resolve_default_branch || true)"
  #
  # Three different things produce an empty result here, and consumers are told to say the
  # distinction could not be made for all of them. Only the merge-base failure is worth a
  # warning: it is the one a reader would misdiagnose, since it happens with the base ref
  # resolving perfectly well. Two ways in -- a PR head taken from the API and never fetched
  # is not in this clone (`merge-base` exits 128 while `origin/main` is right there), and
  # two histories with no common ancestor exit 1 with no output.
  branch_base_sha=""
  if [ -n "$SCOPE_HEAD" ] && [ -n "$branch_base_ref" ]; then
    branch_base_sha="$(git merge-base "$SCOPE_HEAD" "$branch_base_ref" 2>/dev/null || true)"
    [ -n "$branch_base_sha" ] \
      || warn "no merge base between $SCOPE_HEAD and $branch_base_ref, so the branch base is null despite the base ref resolving; either the head is not in this clone or the two share no history"
  fi

  local file_count
  files_from_diff "$diff" "$tmp/files.json"
  file_count="$(jq length < "$tmp/files.json")"
  [ "$file_count" -gt 0 ] \
    || die "the diff resolved but no files could be read from it; refusing to write a manifest that would claim an empty scope"

  lens_plan "$diff" "$tmp/files.json" > "$tmp/lenses.json"

  # Composed once, here, so that nine lenses and a merged report describe one scope in one
  # form rather than ten.
  local scope_line
  scope_line="$RESOLVED_BY — $file_count files"
  [ "$RESOLUTION_STEP" = explicit ] || scope_line="$scope_line ($RESOLUTION_STEP, nothing named)"
  scope_line="$scope_line; $CORRESPONDENCE_NOTE"

  local diff_sha256 diff_bytes
  diff_sha256="$(sha256_stdin < "$diff" | cut -d' ' -f1)"
  diff_bytes="$(wc -c < "$diff" | tr -d ' ')"

  # jq builds the JSON: a path with a quote, a backslash or a newline in it cannot break a
  # manifest it escaped, and hand-rolled escaping here would be one more thing to get wrong.
  jq -n \
    --arg scope_arg "$scope" \
    --arg shape "$SHAPE" \
    --arg resolution_step "$RESOLUTION_STEP" \
    --arg resolved_by "$RESOLVED_BY" \
    --arg scope_line "$scope_line" \
    --arg base_ref "$BASE" \
    --arg base_sha "$BASE_SHA" \
    --arg branch_base_sha "$branch_base_sha" \
    --arg scope_head "$SCOPE_HEAD" \
    --arg head_label "$HEAD_LABEL" \
    --arg workspace_head "$workspace_head" \
    --argjson workspace_dirty "$workspace_dirty" \
    --argjson workspace_untracked "$workspace_untracked" \
    --arg correspondence "$CORRESPONDENCE" \
    --arg correspondence_note "$CORRESPONDENCE_NOTE" \
    --argjson default_branch_resolved "$BASE_RESOLVED" \
    --arg base_stale_reason "$FETCH_WARNING" \
    --arg out_dir "$tmp" \
    --arg diff_sha256 "$diff_sha256" \
    --argjson diff_bytes "$diff_bytes" \
    --argjson file_count "$file_count" \
    --arg file_list_source "$FILE_LIST_SOURCE" \
    --arg changed_lines "$CHANGED_LINES" \
    --slurpfile files "$tmp/files.json" \
    --slurpfile lenses "$tmp/lenses.json" \
    --argjson fell_through "$(json_array_from_lines ${FELL_THROUGH[@]+"${FELL_THROUGH[@]}"})" \
    --argjson warnings "$(json_array_from_lines ${WARNINGS[@]+"${WARNINGS[@]}"})" \
    '{
      scope_arg: (if $scope_arg == "" then null else $scope_arg end),
      shape: $shape,
      resolution_step: $resolution_step,
      resolved_by: $resolved_by,
      scope_line: $scope_line,
      fell_through: $fell_through,
      base_ref: (if $base_ref == "" then null else $base_ref end),
      base_sha: (if $base_sha == "" then null else $base_sha end),
      branch_base_sha: (if $branch_base_sha == "" then null else $branch_base_sha end),
      default_branch_resolved: $default_branch_resolved,
      base_stale: ($base_stale_reason != ""),
      base_stale_reason: (if $base_stale_reason == "" then null else $base_stale_reason end),
      scope_head: (if $scope_head == "" then null else $scope_head end),
      head_label: $head_label,
      workspace_head: $workspace_head,
      workspace_dirty: $workspace_dirty,
      workspace_untracked: $workspace_untracked,
      correspondence: $correspondence,
      correspondence_note: $correspondence_note,
      out_dir: $out_dir,
      diff_path: ($out_dir + "/scope.diff"),
      diff_bytes: $diff_bytes,
      diff_sha256: $diff_sha256,
      file_count: $file_count,
      file_list_source: $file_list_source,
      changed_lines: (if $changed_lines == "" then null else ($changed_lines | tonumber) end),
      files: $files[0],
      lenses: $lenses[0],
      warnings: $warnings
    }' > "$tmp/manifest.json"
  rm -f "$tmp/files.json" "$tmp/lenses.json"

  publish_scope "$tmp" "$out"

  # The tree is published; the EXIT trap must not take it away.
  trap - EXIT

  echo "$scope_line"
  flush_warnings
  # The pinned tree, not the $out pointer. A consumer handed the pointer resolves it when
  # it *reads*, so a second resolve of the same scope between dispatch and read would
  # serve it the other run's diff -- the divergence this artifact exists to prevent.
  # $out stays behind as a stable name a human can look up.
  echo "$tmp"
}

# Was the line at <path>:<line> already on the base, or is it this branch's work? One line
# on stdout: `pre-existing <branch_base_sha>`, `this-branch`, or `unknown: <reason>`.
#
# Blame names the last commit to touch a line, so one an earlier branch commit merely
# moved reads as this branch's. That is the safe direction: pre-existing means "somebody
# else's ticket", and a defect filed there wrongly merges with the PR that caused it.
cmd_classify() {
  [ $# -eq 3 ] || die "usage: $0 classify <artifact-dir> <path> <line>"
  local dir=$1 path=$2 line=$3 manifest base head correspondence commit rc
  manifest="$dir/manifest.json"
  [ -f "$manifest" ] || die "no manifest.json in $dir"
  case "$line" in
    ''|*[!0-9]*) die "line must be a number: $line" ;;
  esac
  base="$(jq -r '.branch_base_sha // ""' "$manifest")"
  head="$(jq -r '.scope_head // ""' "$manifest")"
  correspondence="$(jq -r '.correspondence' "$manifest")"

  if [ -z "$base" ]; then
    echo "unknown: no branch base could be computed for this scope"
    return 0
  fi
  # A head already contained in the base collapses the merge base onto it, and every
  # line would then test as pre-existing, a commit being its own ancestor. Not on
  # `workspace`: there the change is the uncommitted work, which blames to no commit,
  # and everything committed really is on the base.
  if [ "$base" = "$head" ] && [ "$correspondence" != workspace ]; then
    echo "unknown: the scope's head is already contained in the base"
    return 0
  fi

  cd "$(repo_root)"
  # On `workspace` the reviewed content is on disk, so the line number addresses a
  # working-tree line; blaming the committed blob there reads whatever the uncommitted
  # edit shifted into place.
  if [ "$correspondence" = workspace ]; then
    commit="$(git blame -L "$line,$line" --porcelain -- "$path" 2>/dev/null | head -1 | cut -d' ' -f1 || true)"
  else
    commit="$(git blame -L "$line,$line" --porcelain "$head" -- "$path" 2>/dev/null | head -1 | cut -d' ' -f1 || true)"
  fi
  # No blame is an untracked file, and the all-zero sha an uncommitted line: both are
  # this change's own work.
  case "$commit" in
    ''|*[!0]*) ;;
    *) commit="" ;;
  esac
  if [ -z "$commit" ]; then
    echo "this-branch"
    return 0
  fi
  rc=0; git merge-base --is-ancestor "$commit" "$base" 2>/dev/null || rc=$?
  case $rc in
    0) echo "pre-existing $base" ;;
    1) echo "this-branch" ;;
    *) echo "unknown: $commit could not be compared with the branch base" ;;
  esac
}

# scope.diff is the full source of whatever is under review, so it is not left readable by
# other users on the machine. On macOS $TMPDIR is already a per-user 0700 directory; this is
# for the Linux boxes where it is unset and the fallback is a shared /tmp.
umask 077

case "${1:-}" in
  resolve) shift; cmd_resolve "$@" ;;
  classify) shift; cmd_classify "$@" ;;
  base)
    repo_root >/dev/null
    resolve_default_branch || die "cannot resolve a default branch; ask for one, or pass --base"
    ;;
  *) die "usage: $0 resolve [--scope <ref|range|path|PR#|PR-url>] [--base <ref>] | classify <artifact-dir> <path> <line> | base" ;;
esac
