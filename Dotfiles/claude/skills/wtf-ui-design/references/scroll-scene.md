# A scene the reader scrolls through

Only when the user asks for one: a 3D or illustrated scene that holds the window while scrolling moves it on. It is
heavy to build and to load, and it moves a lot, so never offer it as the default.

## Find the one event

Take an object from the subject's world and ask what it physically does: a lid lifts, a plan unfolds, a match lights.
That event is the page. It is driven by the scroll, runs backwards when the reader goes back, behaves like its
material, and shows what the subject does or sells. Say it in one sentence before writing code.

Then list the steps inside it that a visitor should understand, in the order they are really done. For each, write what
the hand or tool does to which part, and what visibly changes. **Show the work, not only before and after**: the key
turns and the wobble shrinks a little each time, where "crooked" then "straight" tells nobody how. A count, a needle or
a line that moves with the work helps people follow it. Leave no step that is only stated in the words.

Where people misunderstand the job, show what they think it is first, in the scene, and then what it really is.

Scenes change because something happens: the camera goes through an opening, an object passes the lens, a light goes
out. Never by fading one picture into another.

## Plan it as shots

Write a table with one row per step: where the camera is, what it looks at, the lens, what has
changed in the scene, the words, and which empty part of the picture they sit in. Then write a second table for the
phone. A wide shot pulled back until it fits makes everything tiny, so show one thing at a time with the words above or
below it.

- The work sets the length. Give a quick step about one window of scrolling, and one with work to watch two or three,
  with its words up while the work goes on. Cut any stretch where half a window of scrolling changes nothing, and any
  step that repeats the last.
- The camera holds still while there are words to read. Between steps, never show an empty room: something is always
  worth looking at.
- Nothing passes behind or in front of words while they are up.
- The first stop says what this is and shows the subject lit. The event starts within the first window of scrolling.
- The last stop leaves the thing truly finished, with every part it needs to be used, and the one action beside it.
  Then the page carries on as an ordinary page.

On the phone, where most people will see it:

- About twelve windows of scrolling for the whole page. Merge or drop steps until it fits, starting with any
  two that look alike.
- The action stays in reach all the way down, in a bar that nothing scrolls through.
- Words never cover the subject, and no stop leaves a blank band where the words were.
- Frame every move as well as every stop: no cropped subject, and no edge of the floor or wall showing.

## Build in this order

1. **The plain page.** Real HTML with the headline, every caption, the facts and links, styled and good enough to ship.
   It is what people see with no JavaScript, no WebGL, or a slow connection.
2. **The event in grey**, with no textures or lighting. Look at it at each stop. If it is dull in grey, change the
   event and not the paint.
3. **The camera**, stop to stop, on wide and phone.
4. **Light and materials.**
5. **Words over the scene.** Move the same HTML into place instead of writing it a second time in a script. A caption
   that is not showing takes no taps (`pointer-events: none`), and when a link in one gets focus, scroll to its stop.

## Make it look real

- Light comes from something: a window, a lamp, a flame. One or two lights cast shadows, and the rest only fill.
- Metal and glass show their surroundings, so without an environment map they are grey plastic. three.js has
  `RoomEnvironment` with `PMREMGenerator`. In a dark scene use two or three bright panels of your own at low strength.
- Round every edge a little, vary the roughness across a surface, and put a soft dark contact shadow where things stand.
- Tone map with AgX or ACES, and mark colour textures as sRGB.
- Build the true parts at their true sizes. Wrong construction is what people in the trade see first.

## The loop

- A tall wrapper with a `position: sticky; top: 0; height: 100lvh` stage inside, and the words and the action within its
  top `100svh`. A phone's toolbars fold away as the reader scrolls, and a shorter stage then leaves a strip below it.
- Read the scroll position, and never take over the wheel.
- Ease towards the target by time, not by frame: `p += (target - p) * (1 - Math.exp(-6 * dt))`. Jump straight there
  on the first frame, so a reload half way down is right.
- Stop the loop when the stage leaves the window, and start it again with an `IntersectionObserver`. Stop drawing too once
  the scene has reached its target and nothing in it moves by itself, until the next scroll or resize.
- With `prefers-reduced-motion`, round the target to the nearest stop and do not ease.
- Pixel ratio 2 at most, 1.5 on a phone. Draw fewer pixels when frames come slowly.

## The scene is an upgrade

Show the plain page first. Load the library with `import()` inside `try`, build the scene, draw its first frame, and
only then swap it in. A plain `import` at the top cannot be caught. Give it about four seconds, or until the reader
scrolls, whichever is first. After that the plain page stays for good, because swapping under someone who is reading
loses their place. On `webglcontextlost`, go back to the plain page. Pin the library's version.

Each time the plain page stays or comes back, write one `console.warn` with the reason and any error's message. A caught
failure is silent otherwise, and the page looks finished.

## Check

Look at a screenshot of every stop and of the middle of every move, wide and phone. The checker takes one every half
window from the top, so take the exact stops yourself. Make sure its pictures show the scene: it cannot tell when the
plain page stayed, and reports on that instead. Then load the page with JavaScript off, and with the library's address
blocked. Look for a black or empty window, things passing through each other, a subject cut off on the phone, and an
event that nobody would notice.

Some of these ideas are adapted from Immersive Section by Oversight Supply
(<https://github.com/DanteboIz420/immersive-section-skill>), restated in this repo's words.
