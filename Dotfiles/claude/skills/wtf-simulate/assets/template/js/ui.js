/* ui.js: DOM panels, controls, narration.
 *
 * The canvas shows the mechanism; this file shows the numbers. Every widget
 * here reads Sim.state or calls Net directly — nothing is stored twice, so the
 * panel can never disagree with the map.
 */
(function (global) {
  'use strict';

  var Sim = global.Sim, World = global.World, Net = global.Net;

  var $ = function (id) { return document.getElementById(id); };

  var el = {};
  var activeDistrict = null;
  var activeStation = null;
  var pinnedDistrict = null;      // set when the reader clicks a district
  var lastPaint = 0;
  var flyTo = null;
  var sheetOpen = false;          // mobile bottom sheet
  var resumeAfterAbout = false;

  var STATION_LABEL = {
    resolve: 'DNS', connect: 'TCP', secure: 'TLS', edge: 'cache',
    origin: 'origin', records: 'database', transfer: 'transfer',
    render: 'paint', done: 'done'
  };

  /* ------------------------------------------------------------------ init */

  function init() {
    [
      'stage-chip', 'stage-tag', 'stage-name', 'stage-short', 'stage-body',
      'dwell', 'dwell-bar', 'dwell-hint',
      'wf-list', 'wf-hint', 'sum-ttfb', 'sum-total', 'sum-rt', 'sum-rounds',
      'sum-note', 'district-chips',
      'hud-phase', 'hud-trip', 'hud-elapsed', 'hud-state', 'hud-note',
      'inspector', 'btn-run', 'btn-play', 'play-glyph', 'btn-step', 'btn-reset',
      'speed', 'rtt', 'mbps', 'payload', 'dbq', 'server',
      'v-speed', 'v-rtt', 'v-mbps', 'v-payload', 'v-dbq', 'v-server',
      'tls13', 'edgehit', 'follow', 'labels',
      'btn-about', 'about', 'about-close', 'btn-panel', 'tooltip',
      'sheet-handle', 'btn-tune', 'dock', 'dock-tune'
    ].forEach(function (id) { el[id] = $(id); });

    buildChips();
    wire();
    applyResponsiveLabels();

    Sim.on(function (name, payload) {
      if (name === 'station') onStation(payload);
      if (name === 'reset') {
        activeDistrict = activeStation = null;
        setPin(null);
        writeCurrent();
        paint(true);
      }
    });
  }

  function buildChips() {
    World.districts.forEach(function (d) {
      var b = document.createElement('button');
      b.textContent = d.name;
      b.dataset.id = d.id;
      b.addEventListener('click', function () {
        if (pinnedDistrict === d.id) { unpin(); return; }
        showDistrict(d, true);
        flyTo = { x: d.x, y: d.y };
      });
      el['district-chips'].appendChild(b);
    });
  }

  function wire() {
    el['btn-run'].addEventListener('click', function () { Sim.run(); paint(true); });
    el['btn-play'].addEventListener('click', function () { Sim.toggle(); paint(true); });
    el['btn-step'].addEventListener('click', function () { Sim.step(); });
    /* Run keeps what you have already read; Reset starts the slow tour over. */
    el['btn-reset'].addEventListener('click', function () { Sim.replayTour(); Sim.run(); paint(true); });

    bindRange('speed', 'v-speed', function (v) { Sim.state.speed = v; return v.toFixed(2) + '×'; });
    bindRange('rtt', 'v-rtt', function (v) { Sim.state.rttMs = v; return v + ' ms'; });
    bindRange('mbps', 'v-mbps', function (v) { Sim.state.mbps = v; return v + ' Mbps'; });
    bindRange('payload', 'v-payload', function (v) { Sim.state.payloadKB = v; return v + ' KB'; });
    bindRange('dbq', 'v-dbq', function (v) { Sim.state.dbQueries = v | 0; return (v | 0) + ''; });
    bindRange('server', 'v-server', function (v) { Sim.state.serverMs = v; return v + ' ms'; });

    bindCheck('tls13', function (v) { Sim.state.tls13 = v; Sim.recharge(); paint(true); });
    bindCheck('edgehit', function (v) { Sim.state.edgeHit = v; Sim.recharge(); paint(true); });
    bindCheck('labels', function (v) { global.Renderer.setLabels(v); });

    el['btn-about'].addEventListener('click', openAbout);
    el['about-close'].addEventListener('click', function () { el.about.close(); });
    el.about.addEventListener('click', function (e) { if (e.target === el.about) el.about.close(); });
    el.about.addEventListener('close', afterAbout);   /* Escape closes it too */

    el['btn-panel'].addEventListener('click', function () {
      var hidden = el.inspector.classList.toggle('hidden');
      el['btn-panel'].setAttribute('aria-expanded', String(!hidden));
      applyResponsiveLabels();
    });
    window.addEventListener('resize', applyResponsiveLabels);

    /* mobile: the sheet expands to show the full write-up */
    el['sheet-handle'].addEventListener('click', function () { setSheet(!sheetOpen); });

    /* mobile: the sliders live behind the gear button */
    el['btn-tune'].addEventListener('click', function () {
      var open = el.dock.classList.toggle('tune-open');
      el['btn-tune'].setAttribute('aria-expanded', String(open));
      el['btn-tune'].title = open ? 'Hide settings' : 'Show settings';
    });
  }

  /* The tour waits behind the About window, and goes on only if it was going. */
  function openAbout(e) {
    /* closing gives focus back: after a mouse click, Space should go to the tour */
    if (e.detail) el['btn-about'].blur();
    el.about.showModal();
    resumeAfterAbout = !Sim.state.paused;
    Sim.pause();
    paint(true);
  }
  function afterAbout() {
    if (resumeAfterAbout) Sim.play();
    paint(true);
  }

  function isMobile() { return window.matchMedia('(max-width: 900px)').matches; }
  function reducedMotion() { return window.matchMedia('(prefers-reduced-motion: reduce)').matches; }

  /* A phone cannot fit "About & accuracy" and "Hide panel" side by side, but
     both actions still have to be reachable — in landscape, dismissing the
     sheet is the only way to get a usable canvas. */
  function applyResponsiveLabels() {
    var hidden = el.inspector.classList.contains('hidden');
    var narrow = isMobile();
    el['btn-panel'].textContent = narrow ? (hidden ? 'Panel' : 'Hide')
                                         : (hidden ? 'Show panel' : 'Hide panel');
    el['btn-about'].textContent = narrow ? 'About' : 'About & accuracy';
    /* name the actual key, but a phone has no Space bar */
    el['dwell-hint'].innerHTML = narrow
      ? 'reading stop: tap <b>❚❚</b> below to hold it here'
      : 'reading stop: press <kbd>Space</kbd> to hold it here';
  }

  function setSheet(open) {
    sheetOpen = open;
    el.inspector.classList.toggle('open', open);
    el['sheet-handle'].setAttribute('aria-expanded', String(open));
    if (open) el.inspector.scrollTop = 0;
  }

  function bindRange(id, out, fn) {
    var input = el[id];
    var apply = function () { el[out].textContent = fn(parseFloat(input.value)); };
    input.addEventListener('input', function () { apply(); Sim.recharge(); paint(true); });
    apply();
  }

  /* Applied once at start-up too: a browser can restore a box on Back. */
  function bindCheck(id, fn) {
    var apply = function () { fn(el[id].checked); };
    el[id].addEventListener('change', apply);
    apply();
  }

  /* -------------------------------------------------------------- narration */

  function onStation(station) {
    var id = station === 'done' ? null : (World.stationToDistrict[station] || station);
    activeDistrict = id;
    activeStation = station;
    /* a pinned write-up survives the end of the run, same as any station */
    if (!pinnedDistrict) writeCurrent();
    paint(true);
  }

  function setPin(id) {
    pinnedDistrict = id;
    Sim.state.hold = !!id;
  }

  function unpin() {
    if (!pinnedDistrict) return;
    setPin(null);
    writeCurrent();
    paint(true);
  }

  /* The card for where the van is now. */
  function writeCurrent() {
    if (activeStation === 'done') writeDone();
    else if (World.districtById[activeDistrict]) writeCard(World.districtById[activeDistrict], activeStation);
    else if (!activeStation) writeOpening();
  }

  function plainChip(text) {
    el['stage-chip'].textContent = text;
    el['stage-chip'].removeAttribute('style');
  }

  function writeOpening() {
    plainChip('start');
    el['stage-tag'].textContent = '';
    el['stage-name'].textContent = 'A new request sets off';
    el['stage-short'].textContent = 'A van leaves the browser desk carrying nothing but a URL, and comes back with a page.';
    el['stage-body'].textContent = '';
  }

  function writeCard(d, station) {
    el['stage-chip'].textContent = STATION_LABEL[station] || d.id;
    el['stage-chip'].style.color = d.color;
    el['stage-chip'].style.background = global.Iso.rgba(d.color, 0.14);
    el['stage-chip'].style.borderColor = global.Iso.rgba(d.color, 0.3);
    el['stage-tag'].textContent = d.tag;
    el['stage-name'].textContent = d.name;
    el['stage-short'].textContent = d.short;
    el['stage-body'].textContent = d.body;
  }

  function writeDone() {
    var s = Sim.state;
    plainChip('done');
    el['stage-tag'].textContent = s.requests + ' requests';
    el['stage-name'].textContent = 'Page loaded';
    el['stage-short'].textContent = 'The last request cost ' + Net.fmtMs(s.lastTotal) +
      ', against ' + Net.fmtMs(s.firstTotal) + ' for the first one.';
    if (s.inputsMoved) {
      el['stage-body'].textContent = 'You changed the settings during this run, so the two are not ' +
        'a fair comparison. Press Run again and leave the sliders alone to see what warm caches save.';
      return;
    }
    el['stage-body'].textContent = 'Nothing about the network changed between them. ' +
      'The difference is entirely ' + (s.startInputs.edgeHit ? 'DNS and the connection' : 'DNS, the connection and the cache') +
      ' being warm the second time — ' +
      'which is why a cold first visit is the only one worth measuring. Move a slider and press Run again.';
  }

  function showDistrict(d, pin) {
    setPin(pin ? d.id : null);
    writeCard(d, Sim.state.station);
    if (pin) {
      el['stage-chip'].textContent = 'pinned';
      el['stage-tag'].textContent = d.tag + (isMobile() ? ' · tap its name under Stations to resume' : ' · press Esc to resume');
      if (isMobile()) setSheet(true);
    }
    updateChips();
  }

  function updateChips() {
    var kids = el['district-chips'].children;
    for (var i = 0; i < kids.length; i++) {
      kids[i].classList.toggle('on', kids[i].dataset.id === (pinnedDistrict || activeDistrict));
    }
  }

  /* ------------------------------------------------------------------ paint */

  function paint(force) {
    var now = performance.now();
    if (!force && now - lastPaint < 90) return;
    lastPaint = now;

    var s = Sim.state;
    /* Always the live plan: paid bars prefer s.charged, so recomputing is
       safe, and a slider dragged mid-stop must move the un-charged bars
       now, not at the next station. */
    var plan = Sim.planNow();

    el['play-glyph'].textContent = s.paused || s.finished ? '▶' : '❚❚';

    el['hud-phase'].textContent = s.station ? (STATION_LABEL[s.station] || s.station) : 'idle';
    /* `requests` counts a trip as soon as it is painted, while the van is still at the desk */
    var painted = s.charged && s.charged.render != null;
    el['hud-trip'].textContent = (s.requests + (painted ? 0 : 1)) + ' / ' + s.maxRequests;
    el['hud-elapsed'].textContent = Net.fmtMs(s.elapsedMs);
    el['hud-state'].textContent = warmth(s);
    el['hud-note'].textContent = hudNote(s);

    var showing = s.reading && !s.hold && s.dwellTotal > 0 && s.dwellLeft > 0;
    el.dwell.hidden = !showing;
    if (showing) {
      el['dwell-bar'].style.width = (s.dwellLeft / s.dwellTotal * 100).toFixed(1) + '%';
    }

    paintWaterfall(s, plan);
    paintSummary(s, plan);
    updateChips();
  }

  function warmth(s) {
    var bits = [];
    if (s.warmDns) bits.push('DNS');
    if (s.reuse) bits.push('conn');
    if (s.warmEdge || s.edgeHit) bits.push('cache');
    return bits.length ? bits.join(' + ') + ' warm' : 'cold';
  }

  /* This request hits the cache although the Cache hit box is off. */
  function keptCopy(s) {
    return s.warmEdge && !s.edgeHit && (s.charged.edge == null || s.hitThisTrip);
  }

  function hudNote(s) {
    if (s.finished) return '';
    if (s.reading && s.hold) return '⏸ waiting here while a station is pinned';
    if (s.reading) return '⏸ holding here so you can read the panel';
    if (!s.running) return 'Press Run to send a request across the town.';
    if (s.station === 'edge' && keptCopy(s)) return '↩ cache hit: the depot kept a copy from an earlier request, so the van turns for home';
    if (s.station === 'edge' && s.hitThisTrip) return '↩ cache hit: the van turns for home without going inland';
    if (s.fastForward) return '⏩ warm request: the handshake stations cost nothing this time';
    if (s.tourDone) return '⏩ every district explained, running the rest at speed (drag Speed down to slow it)';
    /* same key-versus-button split as the dwell hint */
    if (s.paused && reducedMotion()) return isMobile()
      ? '⏸ reduced motion: tap ⇥ to move one station, ▶ to play'
      : '⏸ reduced motion: press S to move one station, Space to play';
    return '';
  }

  function paintWaterfall(s, plan) {
    var max = 1;
    plan.phases.forEach(function (p) { if (p.ms > max) max = p.ms; });

    el['wf-hint'].textContent = s.charged
      ? Object.keys(s.charged).length + ' of ' + plan.phases.length + ' paid'
      : 'projected';

    el['wf-list'].innerHTML = plan.phases.map(function (p) {
      var paid = s.charged && s.charged[p.id] != null;
      var live = s.station === p.id;
      var ms = paid ? s.charged[p.id] : p.ms;
      var zero = ms < 0.05;
      return '<div class="bar' + (paid ? ' paid' : '') + (live ? ' live' : '') + (zero ? ' cut' : '') + '"' +
        ' data-watch="' + p.id + '" data-value="' + ms + '" title="' + escapeHtml(p.note) + '">' +
        '<span class="lbl">' + escapeHtml(p.label) + '</span>' +
        '<span class="track"><span class="fill" style="width:' +
        (ms / max * 100).toFixed(1) + '%"></span></span>' +
        '<span class="val">' + (zero ? '—' : Net.fmtMs(ms)) + '</span></div>';
    }).join('');
  }

  function paintSummary(s, plan) {
    var trip = Sim.tripNow(plan);
    el['sum-ttfb'].textContent = Net.fmtMs(trip.ttfb);
    el['sum-total'].textContent = Net.fmtMs(trip.total);
    el['sum-rt'].textContent = plan.roundTrips.toFixed(1);
    el['sum-rounds'].textContent = plan.rounds;
    /* The one sentence worth taking away, chosen from what actually binds. */
    var note;
    if (plan.startupMs > plan.bandwidthMs) {
      note = 'Latency-bound: the response spends ' + Net.fmtMs(plan.startupMs) +
        ' opening the congestion window and only ' + Net.fmtMs(plan.bandwidthMs) +
        ' actually pushing bytes. More bandwidth would change nothing.';
    } else {
      note = 'Bandwidth-bound: ' + Net.fmtBytes(plan.wireBytes) + ' at ' + s.mbps +
        ' Mbps takes ' + Net.fmtMs(plan.bandwidthMs) + ', more than the ' +
        Net.fmtMs(plan.startupMs) + ' slow start costs. A fatter pipe would help here.';
    }
    note += ' Handshakes are ' + Math.round(plan.handshakeShare * 100) + '% of the network time.';
    if (Math.abs(trip.total - plan.total) > 0.5) {
      note += ' The round trips, rounds and this note are for the settings as they are now, not as they were when this trip began.';
    }
    if (keptCopy(s)) {
      note += ' Cache hit is off, but the depot kept a copy from an earlier request, so this one hits anyway. Press Run to start with an empty depot.';
    }
    el['sum-note'].textContent = note;
  }

  function escapeHtml(str) {
    return String(str).replace(/[&<>"']/g, function (c) {
      return { '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' }[c];
    });
  }

  /* ---------------------------------------------------------------- exports */

  global.UI = {
    init: init,
    paint: paint,
    run: function () { Sim.run(); paint(true); },
    resetAll: function () { Sim.replayTour(); Sim.run(); paint(true); },
    reducedMotion: reducedMotion,
    showDistrict: showDistrict,
    unpin: unpin,
    activeDistrict: function () { return pinnedDistrict || activeDistrict; },
    takeFlyTo: function () { var f = flyTo; flyTo = null; return f; },
    el: el
  };
})(window);
