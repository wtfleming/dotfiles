# Deriving expectations

An expectation is a falsifiable pair: an input or action, and the observable it should
produce. Getting these right is most of the work — a probe built on the wrong idea of
correct will run cleanly, pass, and tell you nothing.

## Contents

- Where expectations come from
- The tautology trap
- One clause per row
- When the claim is that a command runs
- The negative-case catalogue
- How it fails, not just that it does
- Producing the condition
- The state afterwards is an observable
- An invariant is an expectation over every input
- Verifying prose against code
- Verifying a subject with no diff
- How many expectations

## Where expectations come from

In rough order of authority, because each of these was written by someone who knew
something you are trying to reconstruct:

1. **The PR body, ticket or commit message.** The author already wrote down what they
   think they did. Start here and treat it as a claim to be tested, not a fact.
2. **The existing tests.** What the suite already asserts *is* the intended contract.
   A test that pins the old behaviour and was edited in this change is the single most
   informative thing in the diff: someone decided the contract should move. A test or
   golden file this change *adds* is the author's claim, and where its values were
   captured by running the new code it is the implementation again. When the claim is
   parity with something else — the legacy output, another service — only that other
   thing is the oracle.
3. **The schema or types.** What is required, what is nullable, what the enum permits,
   what the response is declared to contain. GraphQL SDL, OpenAPI, migrations, structs.
4. **Validation code and error messages.** The author's own list of what to refuse.
5. **Docs, README, ADRs, comments** — with the caveat below that these are claims too.

## The tautology trap

The most common way an expectation goes wrong is being read off the implementation it is
about to test. If you read `if (!user) return 401` and write the expectation "anonymous
caller gets 401", you have verified that the code does what the code does. It will pass.
It would also pass if 401 were the wrong answer.

Take the expectation from somewhere outside the implementation: the test that already
exists, the schema, the documented contract, the caller that depends on it, or plain
reasoning about what an endpoint of this kind must do to be correct. Where no external
source exists and the expectation is genuinely your own inference, say so in the report
and treat it as weaker evidence — an inference confirmed is worth less than a contract
upheld, and the reader cannot tell them apart unless you separate them.

## One clause per row

Split a compound claim before numbering the list. Underline every clause that could be
checked on its own — including the ones joined by "and", "with" or a list — and ask what
observation would disprove each without disproving the others. Each becomes its own row,
with its own observable and its own result.

"The function and its test cases are deleted" is two rows. A differential showing the
function exported on the base and absent on HEAD proves the first and says nothing about
the second: the test cases may still be in the tree. Give that row its own observable —
the named cases absent from the tracked test sources, with the search and its exit
captured — and if you could not check it, it is unsettled, not carried by the function's
evidence.

**Coverage and discrimination are separate questions.** A partner that discriminated
proves the clause it observed, not the clause next to it that nothing observed. And one
command producing several observables does not make them one expectation: rows that
share a command still get a row each, and are only the same row when they share the
input, the observable and the captured result.

## When the claim is that a command runs

Some rows assert nothing about behaviour — "compiles with warnings as errors", "the
selected tests run with zero failures". What settles them is a fresh capture of that
command meeting its declared result, not a discriminating partner: breaking the code to
make a compiler fail proves nothing the claim was about. SKILL.md §4's partner rule is for
behavioural rows; a command row is met on the capture, unmet when the command fails,
and unsettled when it could not be run.

Read the whole capture all the same. `0 tests` with exit zero is not a met row when tests
were asked for, and a broader command's output is not the narrower one that was
requested. A grep or a test invocation used to *show a behaviour* is still a behavioural
row and still needs its partner — classify by what the claim asks for, not by the tool
that checks it.

## The negative-case catalogue

The positive case was always going to pass; it is the one the author ran by hand. Bugs
live in the cases below. Pick the ones the change's surface actually has — this is a
menu, not a checklist to exhaust.

**Input crossing a boundary**

- absent, empty, and null — three distinct inputs, and code routinely handles two of them
- wrong type, wrong shape (an array where an object belongs, a nested value flattened)
- boundary values: `0`, `-1`, exactly the limit, one past the limit
- too long, too many, past the pagination cap
- an unknown or extra field — rejected or silently ignored? Both can be right, and the
  change decides which; the bug is when nobody decided
- encoding: unicode, emoji, a newline, leading and trailing whitespace
- injection-shaped input: a quote, `<script>`, `../`, a null byte. Not primarily to hunt
  a vulnerability, but because the escaping path is where the 500s are

**Valid input whose answer is a choice** — nothing is refused, and more than one output
is defensible

- elements that touch or are equal: do `[1,2]` and `[2,3]` merge? Is an interval's end
  inclusive?
- ties and order: which of two duplicates survives, and does a sort keep equal items in
  their input order?
- rounding and precision: a half rounds which way, and is `0.1 + 0.2` compared exactly?
- what length or equality means for text: bytes, code points or graphemes, before or
  after normalisation

These are the cases a verifier passes with confidence and without noticing, because the
code's choice reads as the right answer. For each that the change's surface has, find a
source above that decides it, or drop it with a reason. Where nothing decides it, still
probe it, and record what HEAD does as the row's result: `❔ undecided — nothing
chooses; HEAD keeps the last copy`. It is not met, not falsified and not a probe that
failed to discriminate. It is a decision the code made on the user's behalf, and it goes
to them in the closing question.

**Authorisation** — the highest-value negatives, and the ones an author is least likely
to have tried by hand

- no credential at all
- a malformed credential
- an **expired** credential, which is a different code path from a missing one and the
  classic gap
- a valid credential belonging to **another user** — can A read or write B's object? This
  is the most commonly missed case in the catalogue and the most expensive to miss
- a valid credential with insufficient role or scope
- a revoked or logged-out credential still presented
- and whether the refusal leaks existence: `404` and `403` tell the caller different
  things about whether the object is there

**State and persistence**

- the same request twice — a duplicate row, a `409`, or a silent overwrite?
- two at once, if concurrency is plausible
- a partial failure midway: does the write roll back, or leave half a record?
- a request that arrives before its prerequisite

**Unusual use** — for anything a person operates: a screen, a wizard, an interactive CLI.
Each step works when tried alone, and most of these bugs are in what the step before left
behind

- a setting, filter or input changed halfway through, after part of the work used the old
  value: do the totals, labels and summary still agree with each other?
- undo, cancel, close or deselect: does everything the action changed go back?
- start again after the end, after a cancel, or after the other way of running it
- Back, Forward and reload: does what the controls show match what the code is using?
- an action taken while the last one is still running
- something closed while it is still opening, or toggled five times fast: does it end in the state of the last click,
  with no click lost?
- the keyboard alone, and a shortcut pressed while a control or a dialog has the focus
- phone width, with each panel open and closed: does anything cover what it should not?

**Dependencies**

- the dependency down, slow, or returning garbage. Does it fail **open** or **closed**?
  An auth check that fails open is a security hole; a cache that fails closed is an
  outage. The change has to pick one, and the expectation names which it picked.

**Scale** — review can spot an N+1 by reading it; what running adds is the number

- the request against a realistic row count, not the ten rows in the fixture
- **query count per request, compared across the differential.** A list endpoint that
  issued 3 queries and now issues 3 + N has a loop in it, and the count says so plainly
  where a wall-clock reading is noise
- a response with no upper bound: what comes back when the collection has 10,000
  members, and does anything page it?
- work newly done *inside* a loop — a network call, a file read, a serialization
- memory across a long run, where the change holds something it used to release

This lives here rather than under the performance variant because nobody claimed
anything. A performance claim gets measured because someone made it; an accidental
regression ships because every correctness probe passed on ten rows.

## How it fails, not just that it does

An expectation that says only "it should error" cannot be falsified by the most common
real defect, which is erroring *wrongly*. Name the shape of the refusal:

- the right status or exit code — `400` for a bad request, not `500`; `401` for absent
  credentials, `403` for insufficient ones
- a message a human can act on, naming the field or the constraint
- no stack trace, no SQL, no internal path, no secret in the response body
- nothing written on the failure path — no orphaned row, no partial file, no sent email
- logged at a level that matches: a user's typo is not an error-level event, and a
  failing dependency is not a debug one

**One fault per probe.** A refusal tells you which layer answered first, not which layers
exist. A malformed body sent with no credential can come back `400` from a parser that
runs before authentication, and read as "the auth check is missing"; the same request
with a well-formed `{}` gets the `401`. The reverse happens as often: a bad field sent
without a session is refused by auth, and the validation the row was about never ran. So
make each negative input valid in every respect except the one under test — a real
session, a parseable body, a route that exists — and where the response does not name the
fault you injected, the row has not reached its control.

**Could you debug it from outside?** You have already run the negative case, so this
costs one look at the log. Read only what an on-call engineer would have — the log line,
the metric, the error-tracker event — and ask whether it names the input, the caller and
the operation. `Error: undefined` with no correlation id means the code is correct and
the next incident is going to be a long one. It is the only part of the failure path that
nobody exercises until the moment they need it.

## Producing the condition

Much of the catalogue above describes a *state* rather than an input, and a case whose
state you have no way to produce is a case that drops quietly out of the plan between
being written and being run. The mechanism is not a detail of the case; without one you
have a worry.

**The clock.** An expired credential is a different code path from a missing one, and the
only reason it goes untried is that nobody has an expired one to hand. Mint it rather than
wait for it: sign a token with an `exp` in the past, insert the row with its timestamp
backdated past the window, set the TTL to a second and sleep it. Where the project already
controls time in its own tests — an injected clock, a `Mox`-style stub, `libfaketime` —
reach for that first. It is the only form that also reaches a scheduler, a backoff, a
retention sweep or a DST boundary, none of which will otherwise ever be exercised.

**A dependency that misbehaves.** Down is the easy case and the rare one: stop the
container and everything fails fast and loudly. The expensive failures are slow, flapping
or wrong — the timeout nobody reached in development, the retry that amplifies, the
fallback that never fires. Point the client at a stub you control and make it sleep past
the timeout, return a 500, return a 200 with a truncated body, or close the connection
mid-response. Each one asks the question the catalogue asks: open or closed, and did this
change decide which?

**Two at once.** Concurrency needs no framework. The same request fired in parallel from
the shell is enough to expose the duplicate row, the lost update, and the constraint that
only holds under a lock the code does not take.

```bash
URL='http://localhost:3000/posts'   # a variable, since a bare <placeholder> is a redirect
seq 20 | xargs -P 20 -I{} \
  curl -s -o /dev/null -w '%{http_code}\n' --connect-timeout 2 --max-time 10 \
       -X POST -H 'Content-Type: application/json' \
       -d '{"slug":"the-same-slug-each-time"}' "$URL" \
  | sort | uniq -c
```

**The time bounds are load-bearing here, more than in an ordinary probe.** A lock wait or
a deadlock is exactly what this is looking for, and it hangs every one of the twenty
requests; `sort` prints nothing until EOF, so an unbounded run ends as a tool timeout with
no captured bytes and the row records *Not verified, environmental* when the truth was the
finding.

A `000` in the table is only "no HTTP response arrived", which covers the finding and the
setup failure alike — a timeout against a held lock, but equally a refused connection, a
DNS failure or a TLS error. `curl`'s exit status is what separates them, so capture it
alongside the code (`-w '%{http_code} '` then `echo $?`, or run the probe through a wrapper
that prints both). 28 is the timeout and is a result about the endpoint; 6 and 7 are the
name and the connection, and mean the probe never reached the service — environmental, and
a reason to fix the setup rather than to record a finding.

Where the contract is a unique create, expect one `201` and nineteen `409`s, then count
the rows; an endpoint documented as idempotent expects twenty successes and one row. The
status split is the contract's and changes with it — the row count is the invariant either
way, which is why both get asserted. Two winners is the finding, and
it is invisible to every probe that runs one request at a time.

**A partial failure.** Kill the process between two writes, or make the second of two
dependent calls fail. What the run leaves behind is the observable — the next section.

Each of these produces a real condition rather than a description of one, which is what
keeps it on this skill's side of the line. And each is worth exactly what the expectation
attached to it is worth: name the refusal before you produce the condition, not after you
see what happened.

## The state afterwards is an observable

A probe that reads the response and stops has checked the half of the behaviour a caller
can see. The other half is what the run left in the world, and that is where the writes
nobody intended live: the duplicate row from the retry, the record half-written when the
second call failed, the cache entry nothing invalidated, the job enqueued twice, the email
sent on a path that was supposed to refuse. None of it reaches the caller, so no assertion
on the response can be falsified by any of it.

Snapshot, run, diff. The snapshot is whatever is cheap for the store in question — row
counts per table, a `SELECT` of the entity, `SCAN` over the cache prefix, the queue depth,
`find` over the directory the process writes to.

```bash
OUT='<scratch>'/code-verify   # not the working directory, per differential.md
snapshot() { psql -v ON_ERROR_STOP=1 -Atc "SELECT 'posts', count(*) FROM posts
                        UNION ALL SELECT 'audit_log', count(*) FROM audit_log"; }
snapshot > "$OUT/before.txt" || { echo 'snapshot failed' >&2; exit 1; }
[ -s "$OUT/before.txt" ] || { echo 'empty snapshot, not an unchanged one' >&2; exit 1; }
# ... run the probe ...
snapshot > "$OUT/after.txt" || { echo 'snapshot failed' >&2; exit 1; }
diff "$OUT/before.txt" "$OUT/after.txt"
```

The snapshots go to the scratch directory for the reason every other capture does: pasted
into a repository checkout, a bare `before.txt` writes into the tree under review, and
`before` and `after` are ordinary enough names to land on something.

Check the exit status and the emptiness, because a snapshot that never reached the
database is a zero-byte file and two of those diff clean — reading as *unchanged*, which
is one of the assertions below. A container not yet accepting connections, an unset
`PGDATABASE` and a typo in the table list all produce it. With `count(*)` a healthy
snapshot always has rows, so emptiness discriminates cleanly.

`count(*)` rather than `pg_stat_user_tables`: `n_live_tup` there is an estimate the stats
collector flushes on its own schedule, so a probe that holds its connection open can write
the unwanted row and leave the counts — and the diff — unchanged.

The negative cases are where it pays. "Rejected with a 400" is satisfied by a handler that
validates *after* it writes, and the two responses are identical — the row is the only
witness. So write the expected state change into the plan beside the response you expect:
**empty** on a refusal, exactly one row on a create, unchanged on a read. Deciding afterwards whether
what you see looks reasonable is the after-the-fact expectation this file opens by warning
about, arriving through the one observable nobody wrote down.

## An invariant is an expectation over every input

Some claims are not about one input. A round trip (`decode(encode(x)) == x`), an
idempotent operation (`f(f(x)) == f(x)`), an output confined to a domain (never negative,
always sorted, always matching a format), a comparator that must be total and transitive,
a mutation that must preserve a count or an ordering — each says something about *every*
input, and a handful of examples picked by the person who wrote the code tests the handful
they already thought of. Write the row as the property and generate the inputs.

**Only an invariant that is stated.** The sources at the top of this file apply here
unchanged: a docstring, a type, the docs, an existing test, a matched pair such as
`serialize`/`parse`. A property inferred from the body is the tautology trap at scale — it
runs thousands of times and agrees with itself every time. And the expected side must
never be computed by the code under test; an oracle is the base tree (`differential.md`)
or a simpler implementation, not the function asserting on itself.

**Use the project's generator, or a loop.** A property library the project already uses
(`hypothesis`, `fast-check`, `proptest`, `StreamData`, `QuickCheck`) gives generation and
shrinking for free; write the probe in its idiom, in the scratch directory. Where there is
none, do not add one for a throwaway probe — a seeded loop over generated inputs is a
harness you can write in a minute, and what it lacks is shrinking, so report the smallest
failing input it hit rather than the first.

**Record the seed and the count.** `Input` in the plan reads `2,000 generated strings,
seed 41`, and a failure is quoted as the counterexample, re-run from that seed to confirm
it reproduces — the same twice-per-side rule SKILL.md §4 applies to any probe. A property
that failed once and not again is *Not verified*, non-deterministic, until the
counterexample fails on its own.

**A pass is only as wide as what the generator produced.** A property with a filter or
`assume` that discards most cases ran far fewer than the count says, and a generator whose
range never reaches the changed branch passes without testing it. Read the library's own
statistics where it has them (`--hypothesis-show-statistics`, `fc.statistics`) and the
coverage from SKILL.md §6 against the changed lines. The discriminating partner is the
deliberate break from SKILL.md §4: invert the condition the change turns on and the
property must go red with a counterexample — one that stays green under the break was
never looking.

## Verifying prose against code

For docs, comments and READMEs the code is the source of truth and the prose is the
subject under test. Only two kinds of claim in it are this skill's:

- **procedural** — "run `make setup`, then `make dev`": actually run it, in a clean
  worktree, which is what makes the worktree worth building for a docs change
- **behavioural** — "returns 404 when the slug is unknown": a row like any other

A claim settled by reading — a symbol or parameter exists, a constant is 30 — is
`wtf-code-review`'s. List it under **Left out** rather than grepping for it and reporting
the grep as verification. Do not verify a claim by re-reading the prose either: two
paragraphs that agree are consistent, not accurate.

## Verifying a subject with no diff

`/wtf-code-verify login and authentication` has no diff, no author and no claim. You have
to derive the contract first, from the sources above, and then test that contract —
including its refusals, which for a subject like authentication are most of the contract.

Say plainly which files you settled on and how you found them, and separate what you
verified against an external contract from what you verified against your own inference.
Without that split the report reads as though the whole area was pinned down, when part
of it was you agreeing with yourself.

## How many expectations

One per meaningful area of the change, not one per change. A five-file diff verified by a
single probe leaves four areas unexercised while the report reads as if it covered them.

Keep it affordable by picking the cheapest tier that can see each claim rather than by
cutting the list — several tier-0 probes cost less than one tier-2 probe and cover more.
When the list genuinely runs past the budget, name the claims you dropped and why.
An honest three-of-six is useful; a silent three-of-six is misleading.

The "valid input whose answer is a choice" cases and the circular-golden rule are
adapted from GSD Core's edge-probe and verifier references (MIT, see
`~/.claude/reference/LICENSE-gsd`). The interrupted open and close comes from Emil
Kowalski's `interrupt-ui` (MIT, see `~/.claude/skills/wtf-ui-design/LICENSE`). The
one-fault rule is adapted from Claude-BugHunter's layer-ordering trap (CC BY 4.0, see
`~/.claude/reference/LICENSE-bughunter`).
