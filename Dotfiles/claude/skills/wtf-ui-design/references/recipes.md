# Recipes: how it works, not how it looks

Tested logic for things that are easy to get wrong. Use it as it is, and design the look and write the words fresh for
each site. Markup or styling never goes in here: shared looks are how sites end up alike.

| The page needs | Use |
|---|---|
| Open now, closed days, holidays, "opens Thursday at 8" | `openState` |
| The next class, session or service, and "add to calendar" | `nextSession`, `calendarFile` |

All in [times.mjs](../recipes/times.mjs), with no dependencies. Copy the file into the project and import it. For a page
that must open straight from disk, paste it into a `<script type="module">` and drop the word `export`.

```js
const HOURS = { zone: 'America/New_York', week: { thu: [['08:00', '18:00']], fri: [['08:00', '18:00']] },
  closures: [{ from: '2026-12-09', to: '2026-12-16' }] };
openState(new Date('2026-12-10T15:00Z'), HOURS); // { open: false, opens: { date: '2026-12-17', time: '08:00', daysAway: 7 }, closure: {…} }
```

- **Two periods in a day** (lunch and dinner) are two entries for that day. Two that touch count as one. Hours that run past midnight are not handled.
- **Closures are one list**, where the owner can find it. Read it from the page or a data file, and use the same list for
  both functions and for the structured data.
- **Everything on the page reads one result.** Compute it once, then write every sign, button and colour from it, so no two
  can disagree.
- **Words are yours.** Say the weekday when `daysAway` is 6 or less, and the date when it is more or a closure is why. A
  `null` means nothing in the next year: say so plainly.
- **Keep it fresh.** Run it again every 15 seconds or so and when the tab is shown again (`visibilitychange`).
- **Without JavaScript** the HTML already holds the regular hours and the dated closures, and never says "open now".
- **Show the zone** when visitors may be elsewhere. The times are the business's, whatever the visitor's clock says.

Test the finished page, not only the recipe: a fixed clock just before and at each opening, closing and session, on a
closed day, at both ends of a closure, and from a distant time zone.

To add a recipe, wait until a second site needs the same logic. Add its tests to `Dotfiles/claude/tests/ui-design-smoke.sh`
in the dotfiles repo.
