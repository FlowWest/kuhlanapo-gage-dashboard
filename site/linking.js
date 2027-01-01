// The logic that ties the map and the plots together, with no Leaflet, uPlot or DOM so
// it can be tested in R's V8 (tests/testthat/test-site-linking.R): the one highlighted
// location (R14), the transect filter, which lines stay visible, the last reading each
// line's label sits at, and nudging labels apart (R16). map.js and plots.js do the
// drawing. Needs data.js loaded first (and mapdata.js, plotdata.js for what they feed).
(function (KN) {
  'use strict';

  function bad(message) { return new KN.DataError('format', message); }

  // A tiny observable holding one value (a location code, a transect letter, or null).
  // Listeners hear about changes only, so two views updating each other cannot loop.
  function makeState(validate) {
    var value = null, listeners = [];
    var self = {
      get: function () { return value; },
      set: function (v) {
        if (v === undefined) v = null;
        if (v !== null && validate) validate(v);
        if (v === value) return false;
        value = v;
        listeners.slice().forEach(function (fn) { fn(value); });
        return true;
      },
      clear: function () { return self.set(null); },
      subscribe: function (fn) {
        listeners.push(fn);
        return function () { var i = listeners.indexOf(fn); if (i >= 0) listeners.splice(i, 1); };
      }
    };
    return self;
  }

  // The shared "highlighted location" (R14): a location code such as PZ-B2 or lake_level,
  // or null. Hovering (or tapping) a map marker or a plot line sets it; leaving clears it.
  KN.createHighlight = function () { return makeState(null); };

  // How one location is shown while `active` is highlighted: untouched when nothing is,
  // emphasised when it is the one, dimmed otherwise.
  KN.highlightState = function (active, code) {
    if (active === null || active === undefined) return 'normal';
    return active === code ? 'highlight' : 'dim';
  };

  // The page's one highlight and one transect filter, shared by the map and the plots.
  // Made on first use, from the metadata, so the filter knows which transects exist.
  KN.shared = function (meta) {
    if (!KN.link) KN.link = { highlight: KN.createHighlight(), transect: KN.createTransectFilter(KN.transectIds(meta)) };
    return KN.link;
  };

  // ---- transects --------------------------------------------------------------

  // A transect is the piezometers whose code shares a letter: PZ-A1 to A3 and so on.
  var PIEZO = /^PZ-([A-Z])(\d+)$/;

  KN.transectOf = function (code) {
    var m = PIEZO.exec(String(code));
    return m ? m[1] : null;
  };

  function byNumber(a, b) { return Number(PIEZO.exec(a)[2]) - Number(PIEZO.exec(b)[2]); }

  KN.transectIds = function (meta) {
    var seen = {};
    meta.locations.forEach(function (l) { var t = KN.transectOf(l.code); if (t) seen[t] = true; });
    return Object.keys(seen).sort();
  };

  KN.transectCodes = function (meta, id) {
    return meta.locations.map(function (l) { return l.code; })
      .filter(function (c) { return KN.transectOf(c) === id; })
      .sort(byNumber);
  };

  // One line per transect through its piezometers, in order, from the map's own marker
  // specs so it can never drift from where the markers are. A transect with fewer than
  // two points on this map makes no line.
  KN.transectLines = function (specs) {
    var groups = {};
    specs.forEach(function (s) {
      var id = KN.transectOf(s.code);
      if (id) (groups[id] = groups[id] || []).push(s);
    });
    return Object.keys(groups).sort().map(function (id) {
      var g = groups[id].slice().sort(function (a, b) { return byNumber(a.code, b.code); });
      return { id: id, label: 'Transect ' + id,
               codes: g.map(function (s) { return s.code; }),
               points: g.map(function (s) { return [s.lat, s.lon]; }) };
    }).filter(function (l) { return l.points.length >= 2; });
  };

  // The transect filter: one letter or null (all). Choosing the one already chosen clears
  // it. Given the ids the record has, it refuses any other.
  KN.createTransectFilter = function (ids) {
    var state = makeState(function (v) {
      if (typeof v !== 'string' || (ids && ids.indexOf(v) < 0)) throw bad('no transect ' + v);
    });
    state.toggle = function (id) { return state.set(state.get() === id ? null : id); };
    return state;
  };

  // Which lines of a plot are shown: every one, unless a transect is chosen on the
  // groundwater plot, when it is that transect's piezometers and the lake band. The stage
  // gages are never filtered.
  KN.visibleCodes = function (spec, transectId) {
    return spec.series.map(function (s) { return s.code; }).filter(function (code) {
      if (!transectId || spec.kind !== 'groundwater') return true;
      var t = KN.transectOf(code);
      return t === null || t === transectId;
    });
  };

  // ---- end-of-line labels -----------------------------------------------------

  // Each line's last reading at or before `end`: where its label sits. A line with no
  // reading yet (a window ending before the record starts) has no label.
  KN.endReadings = function (spec, end) {
    var t = spec.data[0], out = [];
    var last = -1;
    for (var k = 0; k < t.length; k++) { if (t[k] <= end) last = k; else break; }
    if (last < 0) return out;
    spec.series.forEach(function (s, i) {
      var a = spec.data[i + 1];
      for (var k = last; k >= 0; k--) {
        if (typeof a[k] === 'number' && isFinite(a[k])) { out.push({ code: s.code, value: a[k], time: t[k] }); return; }
      }
    });
    return out;
  };

  // Spread label positions (pixels, top to bottom) so neighbours are at least `gap`
  // apart, keeping their order, centred on where they wanted to be and inside
  // [top, bottom]. A null stays null. Returns a new array in the input's order. If the
  // labels cannot all fit with the full gap, the gap shrinks so they fit.
  KN.nudgeLabels = function (ys, gap, top, bottom) {
    var items = [];
    ys.forEach(function (y, i) { if (typeof y === 'number' && isFinite(y)) items.push({ i: i, y: y }); });
    var out = ys.map(function () { return null; });
    if (items.length === 0) return out;
    items.sort(function (a, b) { return a.y - b.y || a.i - b.i; });
    var g = gap;
    if (items.length > 1 && (items.length - 1) * g > bottom - top) g = Math.max(0, (bottom - top) / (items.length - 1));

    function place(c) {
      var k = c.items.length, sum = 0;
      c.items.forEach(function (it) { sum += it.y; });
      var start = sum / k - (k - 1) * g / 2;
      var span = (k - 1) * g;
      if (start + span > bottom) start = bottom - span;
      if (start < top) start = top;
      c.start = start;
    }
    var clusters = items.map(function (it) { var c = { items: [it] }; place(c); return c; });
    var merged = true;
    while (merged) {
      merged = false;
      for (var j = 1; j < clusters.length; j++) {
        var p = clusters[j - 1], c = clusters[j];
        if (p.start + p.items.length * g > c.start + 1e-9 && g > 0) {
          p.items = p.items.concat(c.items);
          place(p);
          clusters.splice(j, 1);
          merged = true;
          break;
        }
      }
    }
    clusters.forEach(function (c) {
      c.items.forEach(function (it, n) { out[it.i] = c.start + n * g; });
    });
    return out;
  };
})(KN);
