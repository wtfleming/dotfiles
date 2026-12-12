# Comparison

The reader has to pick. Tell them which option suits which situation, and show enough for
them to disagree.

## Compare like with like

1. List the facts under each option: a value, a limit, a price, a measured result, a stated
   absence. "Much faster" is not a fact.
2. Group them into criteria, each one thing the reader decides on.
3. **Keep a criterion only if every option has a fact for it.** Otherwise look the fact up. If
   it cannot be found, take the criterion out of the comparison and mention the fact where you
   describe that option.
4. If fewer than two criteria are left, say which facts are missing instead of writing the
   comparison.

Compare the same unit, billing period, version and workload. When those differ, say so and
name no winner. Give both figures instead of only the difference. Name whose benchmark it is:
a vendor's result is the vendor's claim.

Prices, limits and features go out of date, so give the link and the date you read it.

## Order

1. **Title:** "A vs B", plus the reader or the use if there is one.
2. **Opening:** the choice, then the short answer: which option suits whom.
3. **Summary table:** a column per option, a row per criterion, facts only.
4. **A section per criterion.** Its first sentence says who should pick which and gives the
   fact that decides it. If the options are equal, say that and move on. The heading names the
   criterion, not the winner.
5. **What each is like to live with,** only for facts or experience that no criterion used.
6. **Verdict:** one "Choose X if" line per option, each resting on criteria from above.

> ## Writes from several machines
>
> Pick Postgres if more than one machine writes to the database: it is a server that all of
> them connect to. SQLite is a file, and it allows one writer at a time.

## When it supports a decision at work

- Include "keep what we have" as an option, with its real costs.
- Put any hard requirement first. An option that fails it needs one line, not a column.
- Say how hard each choice is to undo.
- If the user has already chosen, write it as a recommendation with its reasons. A staged
  contest misleads the reader.
- Give the strongest honest case for each option you reject.
