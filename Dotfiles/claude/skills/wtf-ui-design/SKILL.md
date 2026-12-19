---
name: wtf-ui-design
description: >-
  Design and build the look of a web page or app screen, or redesign or critique one that exists:
  landing pages, marketing sites, portfolios, docs, sign-up flows, settings and other product screens.
  Gathers the real facts, shows three different first screens to pick from, builds the chosen one,
  measures the rendered page and has a fresh reviewer name its biggest problem. Also researches how
  other products solve one control or interaction, and recommends one way. Use when asked to
  design, build, restyle or judge a page or screen: "design a landing page for", "build me a site
  for", "make this page look better", "redesign this", "this looks AI-generated", "critique this
  page", "how do the best apps do inline editing", "a 3D page that builds it as you scroll", "/wtf-ui-design". NOT for a dashboard or any screen that is mostly data
  (wtf-dashboard-design), a single chart (dataviz), the shape of code (wtf-design-review), or UI code
  changed with no question of how it should look.
---

# UI design

A good page could only belong to its subject. A generated one would suit any product in the category once the name
is swapped. This skill gets to the first kind by deciding from facts, choosing between directions that really
differ, and letting someone else judge the result.

The user's words win, then the project's design system, then this file. Use this in place of the `frontend-design`
skill, not with it.

`SKILL.md` holds what is true of any screen. Everything about the web (what each kind of page is built around, type,
colour, forms, the checker) is in [references/web.md](references/web.md): read it before step 3. Read the other
references only when a step sends you to one, such as [pictures.md](references/pictures.md) before choosing or
drawing a picture, or adding motion. For a screen that is not on the web, such as a game's HUD or menus, steps 1 to
5 still apply, but there is no reference or checker for it yet. Say so.

## How much of this to run

| The job | What to run |
|---|---|
| **New** page or screen | Every step. If the project has a `DESIGN.md`, read *The next screen* in [design-system.md](references/design-system.md) first. |
| **Small change** to an existing design | Read two neighbouring screens, make the change in their idiom, run the checker, look. No sketches, contract or critic. |
| **One control** other products have solved (a command menu, undo), or a question about how they do it | [controls.md](references/controls.md). It ends in one recommendation. Build it only if asked, as a small change. |
| **A 3D or illustrated scene the reader scrolls through**, when the user asks for one | Every step, with [scroll-scene.md](references/scroll-scene.md) read before step 3. Its rules replace the limits on motion in pictures.md. |
| **Redesign** | Agree the depth first: *polish* (same design, better made), *restyle* (same structure, new look) or *rebuild*. Write the keep list below. Polish skips steps 3 and 4. |
| **Critique** | Only the last section of [review.md](references/review.md). Change nothing. |

**Keep list.** Before touching an existing page, list every link, form field, event handler, URL, analytics hook and
factual claim on it. Afterwards, check the new page against the list. Anything dropped is reported, with why.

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

**New page or rebuild: read [discovery.md](references/discovery.md)** and work out who reads it, what the people
behind it want said, and what similar sites have taught visitors to expect.

**A missing fact stays missing.** Its section shrinks or goes, and the final report lists it. Never invent a
customer, a figure, a quote, a logo, a price, an award or a person, and never build a form that pretends to have
sent something. A fact worked out from given ones (the next date of "first Saturday") is fine, and goes in the
report to confirm. So does any detail you chose for an illustration. Sample content inside a pictured product or an
app screen is fine when nobody could take it for a claim.

Done when there is one action and every claim you plan to make has a source.

## 3. Choose a direction

Skip this when the user has already fixed both the look and the layout.

1. **Settle the tone.** For a new look, make the tone board in [tone.md](references/tone.md) and show it first.
   Typeface and kind of picture decide whether a page reads as professional, warm or cute, whatever its layout.
2. **Rule out the defaults.** Write one line for the page you would build without thinking: its layout, type and
   colours, from the first screen to the footer. Write one for its predictable opposite, which is the next default.
   Neither is allowed, and neither is either one's skeleton in other colours.
   `~/.claude/reference/ui-slop-patterns.md` → *The generated look* lists the usual ones.
3. **Draw from the subject's own world**: its tools, materials, paperwork, places, signs, packaging, and what its
   audience reads and handles. "A tide table" is a source; "modern and clean" is not. Decide light or dark from
   where and when the screen is used, not from the category.
4. **Write three directions** that differ in composition, type, colour *and* what the first screen shows. Two that
   would look alike after swapping palettes are one direction. One that would suit a neighbouring trade as well
   needs pushing further. Where a design system or a tone board the user has picked from settles type and colour,
   those hold, and the three differ in composition and in what leads. All three have the feel from step 2. When
   nobody has fixed the strength, one direction is a step stronger than the others and one a step quieter, so the
   user chooses that too. On a *persuade* or *experience* page, one may use a small movement to show what the
   subject does, and at least one is still.
5. **Sketch the first screen of each**, in one throwaway file apiece in a scratch directory, with real words and
   real material and no lorem ipsum. On a page for strangers, each shows what the thing is before it asks for
   anything: a form, a price or a membership card does not lead. Leave out states and lower sections, but finish
   what carries the idea: a drawing done too simply gets a good idea turned down. On a page for strangers, sketch
   the phone too: the name, the action and the idea must all survive there. Screenshot all three at the same sizes,
   look at them, and redo any two that converged. Then look at each small and in grey. If what is left is a
   headline, a paragraph and a button beside a picture, the idea is only in the paint: redo it, letting the subject
   decide where things sit. Last, give each a three-second look. On a page for strangers, what it is and the one
   action must both be plain by then, and the action must stand out from everything round it. An idea that has to be
   read to be understood, or that fills the screen with small things, loses people however clever it is.
6. **Show the pictures first**, and the files where one moves, then one line on each idea. Do not say which is your
   favourite unless asked. Ask which is closest, and what they like and dislike in each: the dislikes are worth as
   much as the pick.
7. **If the answer is a mix, or a pick with real changes**, make that one new first screen and show it before
   building the rest. If none is close, ask what is wrong with all three and draw three more, once.

**Unattended** (nobody can answer, or the user said to decide): roll for it, and build what comes up. Choosing
yourself leads back to the safe one. Say in the report that it was rolled, and where the other sketches are.

```bash
node -p '1 + Math.floor(Math.random() * 3)'
```

Done when one direction is picked, by the user or the roll.

## 4. Write the contract

About 20 lines, in the scratch directory, before the real build. Every later choice is checked against it.

- Who reads it, where, what they know already and what would lose them; what the people behind it want said; the
  mode, the one action, how it should feel and how strong it is
- The idea in one sentence, and the **signature**: the one new thing a visitor would describe to a friend.
  Everything round it is familiar and quiet: links, buttons, reading order and forms work as people expect. A second
  novelty has to earn its place, and when in doubt take one away
- Type: faces, sizes, weights. Colour: each one's role. Spacing and corner scale
- The first screen: what is on it, and what the eye meets first, second and third
- The other sections in order, each with the question it answers and how the idea shapes it. One that answers none
  goes. If they would stack as bands of colour, the idea stopped at the first screen
- The states this screen can be in, and what happens after the action: the confirmation, the unanswered call
- The two ruled-out defaults, and the missing facts

## 5. Build

Use the project's stack and components. With neither, write plain HTML and CSS. For opening hours, a next session or an
"add to calendar" button, use the tested logic in [recipes.md](references/recipes.md) rather than writing it again.

Write the words before the layout: the headline, the action and each section's point, from the facts in step 2. Then
build **the first screen only**, screenshot it beside the chosen sketch, and fix it until it keeps the sketch's idea
and is clearly better made. Lower sections copy its mistakes. Then build the rest, with every state in the contract.

Below the first screen, plainer is right. Whoever scrolled is interested and now wants facts, so spend the effort on
order, spacing and easy reading, in the same type and colours. Not every section needs a picture or an idea.

Done when each section in the contract exists, every control works, and you have seen each state.

## 6. Check

1. **Measure.** Run the checker ([web.md](references/web.md) → *The checker*). Fix each finding, or write down why
   it is meant. "Not checked" is not a pass: look at those places yourself.
2. **Look** at every screenshot it saved, phone widths included. Compare them with the contract, not with your
   memory of the code.
3. **Have it judged by someone else**, as [review.md](references/review.md) says: the critic for every new page, and
   the errand and the line-up when strangers will use it.

## 7. Report

Short: the direction and who or what picked it, what the user must supply (the missing facts, and a shot list for
photos), what will go out of date and how to change it (hours, prices, the next date), what the checker left
unmeasured, and any problem the last critic raised that still stands. Give the path, or show the page. Where more
screens will follow, offer to save the design system ([design-system.md](references/design-system.md)).
