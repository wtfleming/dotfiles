# Explainer

The reader wants a working picture of something: what it does, how, and why it is that way.
They are not performing a task. Instructions go in a how-to that this links to.

Read the code before you explain it. Every component, name and path in the text is one you
have seen.

## Two layers

For a mixed audience, use both layers. For engineers only, shrink the top layer to one
paragraph. For non-engineers only, write the top layer and stop.

### Top layer: for anyone

Answer these in order, skipping any with nothing to say:

1. What is it, and what does it do for the person using the product?
2. What is different now, or what would be, and for whom?
3. What can it not do, and what does it cost?
4. What does a user see when it fails, and how likely is that? If nobody measures it,
   say so.
5. What is decided, what is still open, and who decides?

Rules for this layer:

- **Say what a mechanism means for someone.** The reader cares about the right-hand column:

  | Engineering fact | What it means |
  |---|---|
  | The cache has a 5-minute TTL | A price change can take 5 minutes to show |
  | The webhook handler is idempotent | If the provider sends an event twice, the customer is charged once |
  | The job is asynchronous | The user can leave the page; the report arrives by email |

  The consequence needs a source too. Follow the code far enough to know it, or ask.
- **No identifiers, unless the reader sees them on screen.** File, class and table names go
  below.
- **Keep the numbers.** "Up to 5 minutes" is plainer than "eventually", not more technical.
- **Explain a term once, where it first appears, and then keep using it.** The reader will
  hear it in meetings.
- **Simple must still be true.** If you leave out an exception that could change a decision,
  say that there is one.
- **One analogy at most,** and say where it stops being true.

### Lower layer: for engineers

1. **One real case, end to end.** Follow a single request, job or event through the system
   with real names and realistic values. This teaches more than a list of components.
2. **The parts.** What each one owns, with its path. A table or a tree usually beats prose.
3. **Why it is this way.** The constraint, the choice, and what was rejected. Take it from the
   commit, the ADR or the user. If nobody recorded the reason, say that instead of inferring
   one.
4. **How it fails.** What happens when each dependency is slow, down or wrong.
5. **Where to look.** Logs, dashboards, and the file to open first.

If the top layer gave a part a plain name ("the assistant"), open this layer by tying it to
the real one.

Link to a value that changes often instead of copying it. For a system overview, give the
date or commit you checked it against.

## Check the layers against each other

- Every claim in the top layer is supported below, and the two never disagree.
- Someone who reads only the top layer can repeat it in a meeting without being wrong.
- An engineer who skips the top layer misses no technical fact.
