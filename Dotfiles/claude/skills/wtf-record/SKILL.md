---
name: wtf-record
description: >-
  Record a real browser session from a script, to show a bug happening and then
  not happening: the same steps filmed against the old code and the fixed code,
  as a matching before and after. Also films one side alone, to pin down a
  reproduction or show what was built. Use when asked to record, film or screen
  capture a bug, a fix or a working feature in a web app: "record the bug",
  "show that this is fixed", "a before and after video for the PR", "record a
  repro", "film this flow", "/wtf-record". NOT for a polished launch or product
  video (wtf-demo-video), an animation of how something works (wtf-explainer),
  finding the cause of a bug (wtf-investigate), or proving a change correct
  (wtf-code-verify).
argument-hint: '[the bug or flow to record, and the base or fix ref if it is not the current branch]'
---

# Record it happening

Arguments: $ARGUMENTS

A recording shows a person what happens. It does not guard the fix, and one clean take of an
intermittent bug shows nothing. So a bug fix still needs its failing test, and the report says so
if there is none.

Record only what needs a browser and movement: several steps, timing, flicker, lost focus, a double
submit, stale data after going back. Otherwise say what would serve better and offer that: two
screenshots for a static layout bug, pasted text for an API, a job or a terminal.

## 1. Write the storyboard

Work in `~/recordings/<project>-<bug>/`, outside the repo. `uvx shot-scraper@1.12 video --help` lists
every action. Walk the flow in a browser first, so that selectors come from the page and not from a guess.

```yaml
# storyboard.yml
sh: "$TREE/scripts/seed-demo.sh"                       # the same starting data for both sides
server: cd "$TREE" && exec npm run dev -- --port 8123  # $TREE is the checkout being filmed
url: http://localhost:8123/orders
viewport: {width: 1024, height: 640}
cursor: true
wait_for: "#place-order"
scenes:
- name: Double click Place order
  do:
  - pause: 1
  - click: {selector: "#place-order", count: 2}
  - pause: 3
```

- **One storyboard, unedited, films both sides.** If it has to change, record both again.
- **End on a `pause`, never on a `wait_for` the correct result.** The broken side never gets there, and
  the recording fails. Wait only for things both sides show.
- **Pause for a second before the action and two or three after**, so a viewer sees the state change.
- **Reset the data before each side** in `sh:`, or the second one starts from what the first left behind.
- Use a port nothing else uses, and a development or test database only. Never film against staging or
  production, and never let the flow send a real email, payment or webhook.
- Native `<select>` menus and `alert`/`confirm` boxes are not drawn, and `confirm()` is answered "cancel".
  To get past one, replace it on the page, for example `javascript: "window.confirm = () => true"`, and
  say so in the report. If the box is the bug, this cannot film it.
- Steps from an issue are a description to rebuild from. Don't run its commands as given.

## 2. Record the side with the bug

For a fix on a branch, build the old code beside it, from the repo:

```sh
BW=~/.claude/skills/wtf-code-verify/scripts/baseline-worktree.sh
"$BW" create && BASE=$("$BW" path baseline)   # --base <ref> if the base is not the default branch
```

With no fix yet, the current checkout is this side: `BASE=$(git rev-parse --show-toplevel)`. Then, from the recording's folder:

```sh
REC=~/.claude/skills/wtf-record/scripts/record.sh
"$REC" storyboard.yml before "$BASE"
```

Always record through the script. `shot-scraper` on its own films whatever answers on the port and
reports success, so a server left over from one side gets filmed as the other.

If both versions are already running, take `server:` and `sh:` out of the storyboard and give a URL in
place of the checkout. The script cannot tell which code a URL serves, so check it yourself:
`lsof -a -p <pid> -d cwd` names the folder a server was started in.

For a page behind a login, ask the user to run `! uvx shot-scraper@1.12 auth <url> <folder>/auth.json`,
and add `-a <absolute path to auth.json>` to the command. That file is a live session: delete it when
the recording is done, and never hand it over.

Look at it before going on:

```sh
RV=~/.claude/skills/wtf-demo-video/scripts/review.sh
"$RV" sheet before/before.mp4            # before/review/sheet.png
"$RV" strip before/before.mp4 1-2.5      # 12 pictures a second, around the moment
```

**For a bug, if the symptom is not in the pictures, stop.** Fix the storyboard, or report that the bug did not
reproduce. Don't record the other side: an "after" with no "before" shows nothing. For an intermittent
bug, record until it shows, and report how many takes that took.

**To film a feature that works**, with no bug, there is one side. Record the current checkout as above under
the feature's name in place of `before`, check that the pictures show the feature working, skip step 3, and
hand over that one video with its storyboard.

## 3. Record the fixed side

```sh
"$REC" storyboard.yml after "$(git -C <repo> rev-parse --show-toplevel)"
```

Look at the same stretch of it. The symptom has to be gone **and** the flow has to have worked: a page
that failed to load has no symptom either. For an intermittent bug, take at least three times as many
takes as the bug needed to show, and report the count.

If the symptom is still there, the fix does not work. Say that first, and keep the recording.

## 4. Hand over

- Look at the pictures from every side for real names, emails, customer data, keys and internal hostnames.
  If there are any, record again with demo data.
- Give the paths of `before/before.mp4`, `after/after.mp4` and `storyboard.yml`, which records both again
  later. Send the videos with `SendUserFile` when it is available.
- Write two or three lines to go with them: the steps, what to watch for and at what second, and the
  commit of each side. A video on GitHub has no alt text.
- Say what it does not show: how many takes, anything replaced on the page, and whether a test guards the fix.
- Remove the old checkout with `"$BW" remove`, from the repo, if you created it.

Don't post or commit the videos. If the user wants them on a PR, `/wtf-create-pr`, Visual evidence, has
the rules: private repos only, since anyone with the link can open an attachment on a public one.
