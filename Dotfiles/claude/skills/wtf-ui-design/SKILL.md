---
name: wtf-ui-design
description: >-
  Design and build the look of a web page or app screen, or redesign or critique one that exists:
  landing pages, marketing sites, portfolios, docs, sign-up flows, settings and other product screens.
  Gathers the real facts, shows three different first screens to pick from, builds the chosen one,
  measures the rendered page and has a fresh reviewer name its biggest problem. Use when asked to
  design, build, restyle or judge a page or screen: "design a landing page for", "build me a site
  for", "make this page look better", "redesign this", "this looks AI-generated", "critique this
  page", "/wtf-ui-design". NOT for a dashboard or any screen that is mostly data
  (wtf-dashboard-design), a single chart (dataviz), the shape of code (wtf-design-review), or UI code
  changed with no question of how it should look.
---

# UI design

A good page could only belong to its subject. A generated one would suit any product in the category once the
name is swapped. This skill gets to the first kind by deciding from facts, choosing between directions that
really differ, and letting someone else judge the result.

The user's words win, then the project's design system, then this file. Use this in place of the
`frontend-design` skill, not with it.

`SKILL.md` holds what is true of any screen. Everything about the web (what each kind of page is built around,
type, colour, forms, the checker) is in [references/web.md](references/web.md): read it before step 3. For a
screen that is not on the web, such as a game's HUD or menus, steps 1 to 5 still apply, but there is no reference
or checker for it yet. Say so.

## How much of this to run

| The job | What to run |
|---|---|
| **New** page or screen | Every step. With a design system from step 8 already there, start from that section. |
| **Small change** to an existing design | Read two neighbouring screens, make the change in their idiom, run the checker, look. No sketches, contract or critic. |
| **Redesign** | Agree the depth first: *polish* (same design, better made), *restyle* (same structure, new look) or *rebuild*. Write the keep list below. Polish skips steps 3 and 4. |
| **Critique** | Only the critique section at the end. Change nothing. |

**Keep list.** Before touching an existing page, list every link, form field, event handler, URL, analytics hook
and factual claim on it. Afterwards, check the new page against the list. Anything dropped is reported, with why.

## 1. Pick the mode

The mode says how bold the screen may be. One product has several: its landing page persuades and its settings
operate.

| Mode | Screens | Judged by | Where boldness goes |
|---|---|---|---|
| **Persuade** | landing, pricing, launch | does a stranger know what it is and want the next step? | composition, type, imagery, one signature |
| **Operate** | app screens, forms, settings | is the task quick and the state clear? | type, colour, density and one signature touch. Never the controls, which behave as people expect |
| **Read** | docs, articles, changelogs | can they find it, and stay with it? | typography and navigation |
| **Experience** | portfolio, exhibition, story, game | do they remember it? | anywhere, as long as the way forward stays obvious |

## 2. Gather the facts

Read what exists: the brief, README, `CLAUDE.md`, design docs, tokens, components, current screens, brand files,
real images. Then write two lists.

- **Have**, each with its source: what it is in one plain sentence, who it is for, the **one action** the screen
  exists for (what the visitor does, and the control that gets them there: "come along" by way of "add to
  calendar"), what they use today instead, what is true here and nowhere else, real numbers, names and quotes, the
  words its users use, what makes a visitor hesitate and the fact that answers it, an honest limit, the pictures
  that exist, and **how the page should feel** to the person reading it, in two or three plain words ("warm,
  unhurried"; "urgent, blunt"; "precise, expensive"). Where nobody says, work it out from who they are and where
  they read it. Then set its **strength**: quiet, firm or loud. A boxing gym, a protest and a games launch are loud;
  a hospice is quiet; a trading tool is firm. There is no default, and what the last page looked like is no reason.
- **Missing**: what the screen needs and nobody has given.

Ask about the missing ones once, in one message, and only those that would change the design: audience, action, real
material, existing brand, anything off limits, and two or three sites they like or can't stand, with why. With
nobody to ask, go on without them.

**Picture the reader before the page.** Name the one or two people most likely to open it, and for each: where they
are and what on, what just happened to send them here, what they already know, and what would lose them. It changes
what leads, not only the wording.

| | A diner in the mountains | An electrician |
|---|---|---|
| Who | mostly tourists, planning or already driving | mostly locals, often with something broken |
| Knows | nothing about the area | the towns, not whether to trust this firm |
| Leads with | what the place is, whether it is open, how to get there | the phone number, the towns covered, how soon someone can come |
| Never assumes | road nicknames, "the plaza", local distances | that they want a story |

Where two readers want different things, decide who comes first and give the other a clear way on.

**Then ask what the people behind it want said.** For a company, a club or a public body, write down what the owner
would want a visitor to leave believing, what the staff are proud of, and what either would wince at: a joke about
the trade, a cliche they have heard for years, a promise they then have to keep at the counter. Their own words are
the source: the brief, the About and jobs pages, what they give space to, what they do that nobody makes them do.
Anything you worked out rather than read is a guess, so mark it and ask. Show it with facts, not claims: "50,000 lbs
kept out of landfill", not "we care". When it competes with what the visitor came for, the visitor's answer goes
first and theirs close behind.

**A missing fact stays missing.** Its section shrinks or goes, and the final report lists it. Never invent a
customer, a figure, a quote, a logo, a price, an award or a person, and never build a form that pretends to have
sent something. A fact worked out from given ones (the next date of "first Saturday") is fine, and goes in the
report to confirm. So does any detail you chose for an illustration. Sample content inside a pictured product or an
app screen is fine when nobody could take it for a claim.

Done when there is one action and every claim you plan to make has a source.

## 3. Choose a direction

Skip this when the user has already fixed both the look and the layout.

1. **Rule out the defaults.** Write one line for the page you would build without thinking: its layout, type and
   colours, from the first screen to the footer. Write one for its predictable opposite, which is the next default.
   Neither is allowed, and neither is either one's skeleton in other colours.
   `~/.claude/reference/ui-slop-patterns.md` → *The generated look* lists the usual ones.
2. **Draw from the subject's own world**: its tools, materials, paperwork, places, signs, packaging, and what its
   audience reads and handles. "A tide table" is a source; "modern and clean" is not. Decide light or dark from
   where and when the screen is used, not from the category.
3. **Write three directions** that differ in composition, type, colour *and* what the first screen shows. Two that
   would look alike after swapping palettes are one direction. One that would suit a neighbouring trade as well
   needs pushing further. Where the project has a design system, its type and colour hold, and the three differ in
   composition and in what leads. All three have the feel from step 2. When nobody has fixed the strength, one
   direction is a step stronger than the others and one a step quieter, so the user chooses that too. On a
   *persuade* or *experience* page, one may use a small movement to show what the subject does, and at least one is
   still.
4. **Sketch the first screen of each**, in one throwaway file apiece in a scratch directory, with real words and
   real material and no lorem ipsum. On a page for strangers, each shows what the thing is before it asks for
   anything: a form, a price or a membership card does not lead. Leave out states and lower sections, but finish
   what carries the idea: a drawing done too simply gets a good idea turned down. Screenshot all three at one size,
   look at them, and redo any two that converged.
   Then look at each small and in grey. If what is left is a headline, a paragraph and a button beside a picture,
   the idea is only in the paint: redo it, letting the subject decide where things sit.
   Last, give each a three-second look. On a page for strangers, what it is and the one action must both be plain by
   then, and the action must stand out from everything round it. An idea that has to be read to be understood, or
   that fills the screen with small things, loses people however clever it is.
5. **Show the pictures first**, and the files where one moves, then one line on each idea. Do not say which is your
   favourite unless asked. Ask which is closest, and what they like and dislike in each: the dislikes are worth as
   much as the pick.
6. **If the answer is a mix, or a pick with real changes**, make that one new first screen and show it before building
   the rest. If none is close, ask what is wrong with all three and draw three more, once.

**Unattended** (nobody can answer, or the user said to decide): roll for it, and build what comes up. Choosing
yourself leads back to the safe one. Say in the report that it was rolled, and where the other
sketches are.

```bash
node -p '1 + Math.floor(Math.random() * 3)'
```

Done when one direction is picked, by the user or the roll.

## 4. Write the contract

About 20 lines, in the scratch directory, before the real build. Every later choice is checked against it.

- Who reads it, where, what they know already and what would lose them; what the people behind it want said; the mode,
  the one action, how it should feel and how strong it is
- The idea in one sentence, and the **signature**: the one new thing a visitor would describe to a friend. Everything
  round it is familiar and quiet: links, buttons, reading order and forms work as people expect. A second novelty
  has to earn its place, and when in doubt take one away
- Type: faces, sizes, weights. Colour: each one's role. Spacing and corner scale
- The first screen: what is on it, and what the eye meets first, second and third
- The other sections in order, each with the question it answers and how the idea shapes it. One that answers none
  goes. If they would stack as bands of colour, the idea stopped at the first screen
- The states this screen can be in
- The two ruled-out defaults, and the missing facts

## 5. Build

Use the project's stack and components. With neither, write plain HTML and CSS.

Write the words before the layout: the headline, the action and each section's point, from the facts in step 2.
Then build **the first screen only**, screenshot it beside the chosen sketch, and fix it until it keeps the
sketch's idea and is clearly better made. Lower sections copy its mistakes. Then build the rest, with every state
in the contract.

Below the first screen, plainer is right. Whoever scrolled is interested and now wants facts, so spend the effort on
order, spacing and easy reading, in the same type and colours. Not every section needs a picture or an idea.

Done when each section in the contract exists, every control works, and you have seen each state.

## 6. Check

1. **Measure.** Run the checker ([web.md](references/web.md) → *The checker*). Fix each finding, or write down why
   it is meant. "Not checked" is not a pass: look at those places yourself.
2. **Look** at every screenshot it saved, phone widths included. Compare them with the contract, not with your
   memory of the code.
3. **Get a fresh critic.** You cannot judge a page you just built. Dispatch one subagent with the brief, the
   contract, the screenshot paths (the checker's, and one of each state it cannot reach), and this:

   > You did not build this page. Look at every screenshot before you read the contract. Then answer in order. What
   > is this, who is it for, and what should they do next, from the first screen alone? What does the eye land on
   > first, and should it? What three words describe how it feels, and do they match the contract? Would this page
   > suit a neighbouring trade if the name were swapped? Could any shape be taken for something rude or unfortunate?
   > Read it as the person the contract names: what would they not know, and what do they need that comes too late?
   > Then read it as someone who works there: what would they be proud of, and what would make them wince? Is any
   > text hard to read where it sits? Which claims have no source in the brief? What three things would a blunt
   > client complain about? Then name the ONE change that would improve it most: where it is, what the reader
   > suffers, and what to do, using no fact the brief lacks. Leave out everything smaller. End with SHIP if that
   > change is optional, or FIX if it is not. You may not edit anything.

4. On **SHIP**, stop, and put the optional change and the three complaints in the report. Critics pass pages too
   easily. On **FIX**, copy the current version aside, make that one change, re-run the checker, and send new
   screenshots to a new critic. **Three rounds at most.** Keep the best version rather than the last: if a round
   made it worse, go back. If no subagent can be dispatched, say the page had no independent review.

## 7. Report

Short: the direction and who or what picked it, what the user must supply (the missing facts), what the checker
left unmeasured, and any problem the last critic raised that still stands. Give the path, or show the page. Where more
screens will follow, offer step 8.

## 8. Save the design system

When the user has approved a page and more screens will follow, offer this. Each project gets its own: never start one
from another project's. Take it from the page as built, not from the contract, and only what the page uses.

- **The values**, where the stack keeps them (a theme file, a Tailwind config), or else `tokens.css`: colours by role,
  type sizes and weights, spacing, corners, line weights, motion times. Each value once.
- **The components** the page has (button, link, field, table, header), each with its states, in the project's own
  form or else `components.css`. Nothing the page does not use.
- **`DESIGN.md`**, about a page, with these headings in this order, which other tools also read: Overview (the idea,
  how strong it is, where the signature may and may not appear), Colors, Typography, Layout, Shapes, Motion, Voice,
  Components, Do's and Don'ts. Say what each is for and point to the values; do not copy them. Link it from the
  project's `CLAUDE.md`, or nothing will read it.

- **How another page opens.** The first page's opening is usually its own, so the next one needs a header and a way
  to begin. Build those parts and look at them on a stub page with the next page's real words. A part that is
  described but not built is a guess. Check that the parts work away from where the first page put them, and that no
  two rules fight, such as "one very large line" and two large sizes side by side.

Then make the approved page use those files, and check that it looks the same as before.

**The next screen** starts here. Read `DESIGN.md` and the values first. The look is settled, so the sketches in step 3
differ only in composition and what leads. A screen with one obvious layout needs no sketches. Use the saved values: a
new colour or size is added to the system and reported, never slipped into the page. The signature is quieter on a
working screen than on the landing page. Give the critic a screenshot of an approved page and ask whether both belong
to one place, and whether the new one is only a copy.

## Critique

Screenshot the page with the checker and judge the pictures **before** reading its findings, which otherwise
become the whole critique. Then answer:

1. **Verdict** in one plain line.
2. **What works**, two to four specifics worth keeping.
3. **Problems by harm**: says something false or misleading → a stranger cannot tell what it is or what to do →
   the task is hard or a state is missing → the eye goes to the wrong place → it could be anyone's page → polish.
   Each names the element, what the reader suffers and the fix. Stop at about seven.
4. **Measured** findings from the checker in their own list, apart from opinion, with what was not checked.

Offer to fix it, starting from the top.
