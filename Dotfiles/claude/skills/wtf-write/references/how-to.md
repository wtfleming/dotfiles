# How-to, runbook, tutorial

The reader has a task and is probably doing it while they read. Every line either moves them
forward or keeps them safe.

## Steps come from sources

A step counts only if a source gives its action: the user's notes, a script you read, a
command you ran. Never fill a missing step from memory, even an obvious one. Mark the gap
where it falls (`TODO: how is the key rotated?`) and ask about it. A runbook with a visible
hole is safer than one with an invented step.

Run the commands when that is safe here, and correct the text from what they print. Say which
ones you did not run. To prove a whole procedure, offer `wtf-code-verify`.

## Order

Leave out any part that has no facts, unless the Runbook section below asks for it. There,
mark the gap.

1. **Title:** "How to" and the task, or the runbook's alert or symptom.
2. **Opening:** the result, and the time or cost if known. One or two sentences.
3. **What you need:** access, tools and versions, each specific enough to check.
4. **Before you begin:** backups, permissions, who to tell, and anything that cannot be undone.
5. **Steps:** one goal each, numbered, with a heading that is an action ("Drain the queue").
6. **Check it worked:** what the reader sees when it did, and which step to redo when it did not.
7. **Troubleshooting:** what the reader sees, then the cause, then the fix. How to avoid a
   problem belongs in its step, not here.

## Inside a step

- Put the reason first, if there is one, then the warning, then the actions, then the result.
  A warning after the command arrives too late.
- One action per line, verb first: "Restart the worker", not "the worker should be
  restarted".
- Copy commands, paths, values and on-screen names exactly, except a secret. Put a
  placeholder in angle brackets and say where its value comes from.
- Start an optional action with "Optional:". Start a conditional one with its condition.
- Give the result the reader can see ("`status` prints `ready`"), not a summary ("The
  worker is now configured").

> ### 3. Pause the queue
>
> New uploads wait until you resume it, so finish step 4 within the hour.
>
> 1. Open **Admin > Queues** and select `uploads`.
> 2. Click **Pause**.
>
> The **Active** count falls to 0 as running jobs finish.

## Runbook

The reader may be tired, paged and new to the system.

- Open with how to tell this is the right runbook, and what to use if it is not.
- Put the action that stops the damage before the search for a cause.
- Give the expected output after each command, and what to do if the output differs.
- Put the rollback beside the step it undoes. If there is none, say so before the
  step. If nobody has said, that is a gap, not a "none".
- State when to stop and escalate, and to whom.

## Tutorial

The reader wants to learn, so they should succeed at something small.

- One path, with no options or alternatives.
- Each step ends in something visible.
- Explain an idea when a step first needs it, in a sentence or two, and link to the rest.
