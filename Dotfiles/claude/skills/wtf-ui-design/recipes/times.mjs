// Opening hours and the next session, worked out in the business's time zone. Returns facts, never words.
// How to use it: references/recipes.md. Dates are 'YYYY-MM-DD' and times 'HH:MM', 24-hour, in that zone.

const DAYS = ['sun', 'mon', 'tue', 'wed', 'thu', 'fri', 'sat'];
const addDays = (date, n) => new Date(Date.parse(date) + n * 864e5).toISOString().slice(0, 10);
const weekday = (date) => DAYS[new Date(date).getUTCDay()];
const padded = (time) => time.padStart(5, '0'); // '9:00' is read as '09:00', since times are compared as text
const closureOn = (date, closures = []) => closures.find((c) => c.from <= date && date <= (c.to ?? c.from));

/** The calendar date and clock time at `now` in `zone`. */
export function localTime(now, zone) {
  if (!zone) throw new Error("zone is missing: without it the times would be the visitor's"); // Intl's default
  const parts = new Intl.DateTimeFormat('en-GB', {
    timeZone: zone, hourCycle: 'h23', year: 'numeric', month: '2-digit', day: '2-digit', hour: '2-digit', minute: '2-digit',
  }).formatToParts(now);
  const p = Object.fromEntries(parts.map((x) => [x.type, x.value]));
  return { date: `${p.year}-${p.month}-${p.day}`, time: `${p.hour}:${p.minute}` };
}

/** One day's periods in order, with those that touch or overlap made into one. */
function inOrder(periods = []) {
  const merged = [];
  for (const [from, to] of periods.map((p) => p.map(padded)).sort(([a], [b]) => a.localeCompare(b))) {
    const last = merged.at(-1);
    if (last && from <= last[1]) { if (to > last[1]) last[1] = to; } else merged.push([from, to]);
  }
  return merged;
}

/**
 * Open or shut, and when that changes.
 * week: { mon: [['08:00', '18:00']], ... }, a missing day is shut. closures: [{ from, to }], both days included.
 * Open: { open: true, closes }. Shut: { open: false, opens: { date, time, daysAway } or null, closure if one is why }.
 * One is why when it cancels hours the business would have kept.
 */
export function openState(now, { zone, week, closures }) {
  const { date: today, time } = localTime(now, zone);
  let closure;
  for (let daysAway = 0; daysAway <= 366; daysAway++) {
    const date = addDays(today, daysAway), shut = closureOn(date, closures);
    const [next] = inOrder(week[weekday(date)]).filter(([, to]) => daysAway > 0 || time < to);
    if (!next) continue;
    if (shut) { closure ??= shut; continue; }
    const [from, to] = next;
    if (daysAway === 0 && time >= from) return { open: true, closes: to };
    return { open: false, opens: { date, time: from, daysAway }, closure };
  }
  return { open: false, opens: null, closure };
}

/** The next session to start: the session with its date and daysAway, or null. sessions: [{ day: 'mon', start: '18:00', ... }] */
export function nextSession(now, { zone, sessions, closures }) {
  const { date: today, time } = localTime(now, zone);
  const byStart = sessions.map((s) => ({ ...s, start: padded(s.start) })).sort((a, b) => a.start.localeCompare(b.start));
  for (let daysAway = 0; daysAway <= 366; daysAway++) {
    const date = addDays(today, daysAway);
    if (closureOn(date, closures)) continue;
    const session = byStart.find((s) => s.day === weekday(date) && (daysAway > 0 || s.start > time));
    if (session) return { ...session, date, daysAway };
  }
  return null;
}

/** The instant a local date and time happens in `zone`. Where a clock change skips or repeats it, this counts on from
 * before the change, as calendars do: a repeated time is the first of the two. */
export function instant(date, time, zone) {
  const wanted = Date.parse(`${date}T${padded(time)}Z`);
  const clockAt = (at) => {
    const seen = localTime(at, zone);
    return Date.parse(`${seen.date}T${seen.time}Z`);
  };
  // What the clock was ahead of UTC by a day before, and a day after: they differ only round a change.
  const [before, after] = [wanted - 864e5, wanted + 864e5].map((at) => wanted - (clockAt(at) - at));
  return new Date(clockAt(before) !== wanted && clockAt(after) === wanted ? after : before);
}

/** A calendar file for one event. Give it to a link as 'data:text/calendar;charset=utf-8,' + encodeURIComponent(file). */
export function calendarFile({ id, date, start, minutes, zone, title, place, notes = '' }, now = new Date()) {
  const stamp = (d) => new Date(d).toISOString().replace(/[-:]|\.\d+/g, '');
  const text = (s) => s.replace(/[\\;,]/g, '\\$&').replace(/\r\n|\r|\n/g, '\\n'); // escapes \ ; and , then line breaks
  const begins = instant(date, start, zone);
  return [
    'BEGIN:VCALENDAR', 'VERSION:2.0', 'PRODID:-//wtf-ui-design//times//EN', 'BEGIN:VEVENT',
    `UID:${id}-${date}`, `DTSTAMP:${stamp(now)}`, `DTSTART:${stamp(begins)}`, `DTEND:${stamp(+begins + minutes * 6e4)}`,
    `SUMMARY:${text(title)}`, `LOCATION:${text(place)}`, `DESCRIPTION:${text(notes)}`, 'END:VEVENT', 'END:VCALENDAR', '',
  ].map(fold).join('\r\n');
}

// The format allows 75 bytes a line; a longer one continues after a space.
function fold(line) {
  let out = '', bytes = 0;
  for (const c of line) {
    const size = new TextEncoder().encode(c).length;
    if (bytes + size > 74) { out += '\r\n '; bytes = 1; }
    out += c; bytes += size;
  }
  return out;
}
