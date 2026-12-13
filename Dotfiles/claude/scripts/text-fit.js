/* text-fit.js — find text that does not fit where it is drawn, in the rendered page.
 *
 * Loaded into a page (text-fit.sh injects it; Playwright can addScriptTag it), it defines
 * window.textFit(), which returns a list of findings, each with a ready-to-print message:
 *
 *   overflow  text that spills out of the box it sits in. In HTML that box is the nearest
 *             ancestor that paints a background or border, or clips; with none, the window,
 *             where the page's root clips as a film's frame does. In SVG it is the
 *             smallest painted shape among the <text>'s earlier siblings whose box holds
 *             the text's start, centre or end, else the <svg>. So a pill is
 *             <g><rect/><text/></g>. Geometry cannot tell a pill from a progress bar's
 *             fill, so a label over a bar that runs past the fill is reported too: a
 *             false alarm the screenshot settles, where a missed spill would go unseen.
 *   overlap   two pieces of text whose boxes cross.
 *
 * Boxes are bounding rectangles, so text inside a circle or a rounded corner is judged by
 * the shape's box, not its curve. Text that is hidden, fully transparent or clipped to a dot
 * for screen readers is skipped, and so is text running past an ancestor that truncates it
 * (text-overflow: ellipsis, line-clamp) or scrolls, since it is hidden there on purpose. Text
 * that fits inside such an ancestor is judged like any other. Canvas text is invisible here.
 */
(function () {
  const SLACK = 1;   // px of overhang that is antialiasing, not overflow
  const SHADOW = 3;  // px a drop shadow or outline sits from the text it copies
  const SHAPES = new Set(['rect', 'circle', 'ellipse', 'polygon', 'path']);

  function visible(el) {
    for (let e = el; e && e.nodeType === 1; e = e.parentElement || e.parentNode) {
      const cs = getComputedStyle(e);
      if (cs.display === 'none' || cs.visibility === 'hidden' || Number(cs.opacity) === 0) return false;
    }
    return !forReaders(el);
  }
  // Clipped to a dot, so only a screen reader gets it.
  function forReaders(el) {
    for (let e = el; e && e.nodeType === 1; e = e.parentElement || e.parentNode) {
      if (e.offsetWidth < 8 && e.offsetHeight < 8 && clips(getComputedStyle(e))) return true;
    }
    return false;
  }
  function label(s) { s = s.replace(/\s+/g, ' ').trim(); return s.length > 40 ? s.slice(0, 39) + '…' : s; }
  function where(el) {
    const parts = [];
    for (let e = el; e && e.nodeType === 1 && parts.length < 4; e = e.parentElement) {
      parts.unshift(e.tagName.toLowerCase() + (e.id ? '#' + e.id : '') +
        (typeof e.className === 'string' && e.className.trim() ? '.' + e.className.trim().split(/\s+/)[0] : ''));
      if (e.id) break;
    }
    return parts.join(' > ');
  }
  function overflow(text, at, by) {
    by = Math.round(by);
    return { kind: 'overflow', text: label(text), where: at, by, message: `"${label(text)}" spills ${by}px out of ${at}` };
  }
  function spill(inner, outer) {
    return Math.max(outer.left - inner.left, inner.right - outer.right,
      outer.top - inner.top, inner.bottom - outer.bottom);
  }
  function paints(cs) {
    const bg = cs.backgroundColor;
    const hasBg = (bg && bg !== 'transparent' && !/rgba\(.*,\s*0\)$/.test(bg)) || cs.backgroundImage !== 'none';
    const hasBorder = ['Top', 'Right', 'Bottom', 'Left'].some((s) =>
      parseFloat(cs['border' + s + 'Width']) > 0 && cs['border' + s + 'Style'] !== 'none');
    return hasBg || hasBorder;
  }
  const overflowOf = (cs) => [cs.overflowX, cs.overflowY];
  // display: contents has no box, so it clips nothing.
  function clips(cs) { return cs.display !== 'contents' && overflowOf(cs).some((o) => o === 'hidden' || o === 'clip'); }
  function scrolls(cs) { return overflowOf(cs).some((o) => o === 'auto' || o === 'scroll'); }
  function truncates(cs) { return cs.textOverflow === 'ellipsis' || (cs.webkitLineClamp && cs.webkitLineClamp !== 'none'); }

  window.textFit = function () {
    const findings = [];
    const pieces = [];   // {rects, text, el} for the overlap pass
    // A page whose root clips -- a film's frame -- shows only the window, so text with no
    // box of its own is judged against the window's edges.
    // Each direction counts alone: a page that clips only sideways still scrolls down.
    const [across, down] = ['overflowX', 'overflowY'].map((axis) =>
      [document.documentElement, document.body].some((e) => /^(hidden|clip)$/.test(getComputedStyle(e)[axis])));
    const frame = across || down ? {
      left: across ? 0 : -Infinity, right: across ? innerWidth : Infinity,
      top: down ? 0 : -Infinity, bottom: down ? innerHeight : Infinity,
    } : null;

    // HTML text nodes.
    const walker = document.createTreeWalker(document.body, NodeFilter.SHOW_TEXT);
    for (let n = walker.nextNode(); n; n = walker.nextNode()) {
      const el = n.parentElement;
      if (!n.textContent.trim() || !el || el.closest('svg, script, style, noscript, head') || !visible(el)) continue;
      const range = document.createRange(); range.selectNodeContents(n);
      const rects = [...range.getClientRects()].filter((r) => r.width > 0 && r.height > 0);
      if (!rects.length) continue;
      // The box is the nearest painted or clipping ancestor. Text running past a truncating
      // or scrolling ancestor is hidden there on purpose, for overlap as much as overflow.
      let box = null, skip = false;
      for (let a = el; a && a !== document.body && a !== document.documentElement; a = a.parentElement) {
        const cs = getComputedStyle(a);
        if ((truncates(cs) || scrolls(cs)) && Math.max(...rects.map((r) => spill(r, a.getBoundingClientRect()))) > SLACK) {
          skip = true; break;
        }
        if (!box && (paints(cs) || clips(cs))) box = a;
      }
      if (skip) continue;
      pieces.push({ rects, text: n.textContent, el });
      if (!(box || frame)) continue;
      const outer = box ? box.getBoundingClientRect() : frame;
      const by = Math.max(...rects.map((r) => spill(r, outer)));
      if (by > SLACK) findings.push(overflow(n.textContent, box ? where(box) : 'the frame', by));
    }

    // SVG text, judged against the shape drawn under it.
    for (const t of document.querySelectorAll('svg text')) {
      if (!t.textContent.trim() || !visible(t)) continue;
      const r = t.getBoundingClientRect();
      if (!r.width || !r.height) continue;
      pieces.push({ rects: [r], text: t.textContent, el: t });
      const cy = (r.top + r.bottom) / 2;
      const xs = [r.left + 1, (r.left + r.right) / 2, r.right - 1];   // start, centre, end
      let box = null, area = Infinity;
      for (let s = t.previousElementSibling; s; s = s.previousElementSibling) {
        if (!SHAPES.has(s.tagName.toLowerCase()) || !visible(s)) continue;
        const cs = getComputedStyle(s);
        if (cs.fill === 'none' && cs.stroke === 'none') continue;
        const b = s.getBoundingClientRect();
        if (cy < b.top || cy > b.bottom || !xs.some((x) => x >= b.left && x <= b.right)) continue;
        if (b.width * b.height < area) { box = s; area = b.width * b.height; }
      }
      const outer = (box || t.ownerSVGElement).getBoundingClientRect();
      const by = spill(r, outer);
      if (by > SLACK) findings.push(overflow(t.textContent, where(box || t.ownerSVGElement), by));
    }

    // Overlap: two pieces whose boxes cross across, and by over a quarter of the shorter
    // one's height, since tight line-height lets neighbouring lines' boxes touch. Same text
    // within SHADOW px of itself is a shadow or outline, drawn twice on purpose.
    for (let i = 0; i < pieces.length; i++) {
      for (let j = i + 1; j < pieces.length; j++) {
        const a = pieces[i], b = pieces[j];
        if (a.text.trim() === b.text.trim() &&
          Math.abs(a.rects[0].left - b.rects[0].left) <= SHADOW &&
          Math.abs(a.rects[0].top - b.rects[0].top) <= SHADOW) continue;
        const hit = a.rects.some((p) => b.rects.some((q) =>
          Math.min(p.right, q.right) - Math.max(p.left, q.left) > SLACK + 1 &&
          Math.min(p.bottom, q.bottom) - Math.max(p.top, q.top) > Math.min(p.height, q.height) / 4));
        if (hit) findings.push({ kind: 'overlap', text: label(a.text), with: label(b.text), where: where(a.el),
          message: `"${label(a.text)}" crosses "${label(b.text)}" in ${where(a.el)}` });
      }
    }
    return findings;
  };
  window.textFit.forReaders = forReaders;
})();
