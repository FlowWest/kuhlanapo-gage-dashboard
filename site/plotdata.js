// The plots' logic, with no uPlot and no DOM so it can be tested in R's V8
// (tests/testthat/test-site-plots.R): time windows and presets (R11-R13), which series
// each plot draws and how (R3-R5), the value axes and the hover values. plots.js does
// the drawing. Needs data.js loaded first.
(function (KN) {
  'use strict';

  function bad(message) { return new KN.DataError('format', message); }

  var KINDS = {
    streamgages: { category: 'Stage Gage' },
    groundwater: { category: 'Piezometer' }
  };
  var PRESET_KEYS = ['1d', '7d', '30d', '12m', 'wytd', 'all'];
  // Short labels for the buttons, the full names for hovering and screen readers (R13).
  var PRESET_LABELS = { '1d': '1d', '7d': '7d', '30d': '30d', '12m': '12m', wytd: 'Water year', all: 'All data' };
  var PRESET_TITLES = { '1d': 'Last day', '7d': 'Last 7 days', '30d': 'Last 30 days', '12m': 'Last 12 months',
                        wytd: 'Water Year to Date', all: 'All Data' };

  var LAKE_COLOR = '#aab2bb';
  var LINE_WIDTH = 1.6;

  function kindOf(kind) {
    if (!KINDS[kind]) throw bad('unknown plot ' + kind);
    return KINDS[kind];
  }

  function seconds(iso) {
    var ms = Date.parse(iso);
    if (isNaN(ms)) throw bad('not a time: ' + iso);
    return ms / 1000;
  }

  // The visible window as epoch seconds: the plot's default, or one of the six presets.
  // Every window ends at that plot's own latest reading (R11-R13); the starts come from
  // the metadata, where the writer has already applied the display start.
  KN.windowRange = function (meta, kind, key) {
    kindOf(kind);
    var w = meta[kind].windows;
    var start;
    if (key === 'default') start = w.default_start;
    else if (PRESET_KEYS.indexOf(key) >= 0) start = w.presets[key];
    else throw bad('unknown window ' + key);
    return { start: seconds(start), end: seconds(w.end) };
  };

  // The six buttons in order; the one whose window is the plot's default is pressed.
  KN.presetButtons = function (meta, kind) {
    kindOf(kind);
    var def = KN.windowRange(meta, kind, 'default').start;
    var pressed = false;   // presets can share a start (e.g. 12m and all, early on): press only the first
    return PRESET_KEYS.map(function (key) {
      var start = KN.windowRange(meta, kind, key).start;
      var active = !pressed && start === def;
      if (active) pressed = true;
      return { key: key, label: PRESET_LABELS[key], title: PRESET_TITLES[key], start: start, active: active };
    });
  };

  function isNum(v) { return typeof v === 'number' && isFinite(v); }

  // A sensor's own cadence is not a gap. The extract is on a 15-minute grid, but a sensor
  // may be read less often (MC-02 is hourly, so 3 of 4 slots are null), and the same
  // sensor can change between the two. `readingGaps` lists the slots that have a reading
  // and, for each distance to the next one, the distance that is normal around there (the
  // median of the 5 nearest distances, so a lone outage does not count as normal).
  function readingGaps(values) {
    var at = [], dist = [], allow = [];
    for (var i = 0; i < values.length; i++) if (isNum(values[i])) at.push(i);
    for (var j = 1; j < at.length; j++) dist.push(at[j] - at[j - 1]);
    for (var k = 0; k < dist.length; k++) {
      var near = dist.slice(Math.max(0, k - 2), k + 3).sort(function (a, b) { return a - b; });
      allow.push(near[Math.floor(near.length / 2)]);
    }
    return { at: at, dist: dist, allow: allow };
  }
  KN.readingGaps = readingGaps;

  // The values to draw: the nulls between two readings no further apart than is normal
  // there are the sensor's own spacing, so the line is joined through them; a longer gap is
  // an outage and stays a gap (R5). Never extends past the first or last reading, and does
  // not change its input.
  KN.drawSeries = function (values) {
    var g = readingGaps(values), out = values.slice();
    for (var j = 0; j < g.dist.length; j++) {
      if (g.dist[j] > 1 && g.dist[j] <= g.allow[j]) {
        var a = g.at[j], b = g.at[j + 1];
        for (var k = a + 1; k < b; k++) out[k] = values[a] + (values[b] - values[a]) * (k - a) / (b - a);
      }
    }
    return out;
  };

  // The reading to show at slot idx: its own, or the nearest one (the earlier on a tie)
  // that is closer than the normal distance between readings there, or null. Uses the
  // lists from readingGaps (worked out once per series, not per hover).
  function readingAt(values, idx, g) {
    if (isNum(values[idx])) return values[idx];
    var at = g.at, n = at.length;
    if (n === 0) return null;
    var lo = 0, hi = n;                       // first reading after idx
    while (lo < hi) { var mid = (lo + hi) >> 1; if (at[mid] < idx) lo = mid + 1; else hi = mid; }
    var after = lo < n ? at[lo] : null, before = lo > 0 ? at[lo - 1] : null;
    var allow = 1;
    if (before !== null && after !== null) allow = g.allow[lo - 1];
    else if (g.allow.length) allow = before !== null ? g.allow[g.allow.length - 1] : g.allow[0];
    var db = before !== null ? idx - before : Infinity, da = after !== null ? after - idx : Infinity;
    if (db <= da) return db < allow ? values[before] : null;
    return da < allow ? values[after] : null;
  }

  // Everything the drawing needs for one plot: the aligned data (times, then one array
  // per series in a fixed order), how to draw each series, and the axis labels.
  // `data` keeps the readings as extracted (gaps are nulls, a dry gage is zero, not a gap);
  // `draw` is what is drawn: the same, except that an hourly sensor's own spacing is joined
  // up while outages stay gaps (R5).
  KN.plotSpec = function (meta, extract, kind) {
    var def = kindOf(kind);
    // by code, so the order does not depend on how the metadata happens to list them
    var locs = meta.locations.filter(function (l) { return l.category === def.category; })
      .sort(function (a, b) { return a.code < b.code ? -1 : a.code > b.code ? 1 : 0; });
    var series = [], data = [extract.t], draw = [extract.t], gaps = [];

    function add(code, label, color, fill) {
      if (!extract.series[code]) throw bad('extract has no series ' + code);
      data.push(extract.series[code]);
      draw.push(KN.drawSeries(extract.series[code]));
      gaps.push(readingGaps(extract.series[code]));
      series.push({ code: code, label: label, color: color, width: LINE_WIDTH,
                    spanGaps: false, points: false, fill: !!fill });
    }
    locs.forEach(function (l) { add(l.code, l.code, l.color, false); });
    if (kind === 'groundwater') add('lake_level', meta.lake_level.label, LAKE_COLOR, true);

    var axes = kind === 'streamgages'
      ? { left: 'Depth (' + meta.units.depth + ')' }
      : { left: 'Groundwater elevation (' + meta.datum.label + ')',
          right: 'Elevation (' + meta.datum.secondary_label + ')' };
    return { kind: kind, data: data, draw: draw, gaps: gaps, series: series, axes: axes,
             unit: kind === 'streamgages' ? meta.units.depth : meta.datum.label };
  };

  // Depth never goes below zero, and there is always room above the highest reading,
  // so a dry stream shows as a flat line on zero rather than a scaled-up wobble.
  KN.depthRange = function (min, max) {
    var top = typeof max === 'number' && isFinite(max) ? max * 1.1 : 0;
    return [0, Math.max(top, 0.5)];
  };

  // Rumsey elevation (the local datum) is NAVD88 minus a constant offset.
  KN.toRumsey = function (meta, navd88) { return navd88 - meta.datum.rumsey_offset_ft; };
  KN.fromRumsey = function (meta, rumsey) { return rumsey + meta.datum.rumsey_offset_ft; };

  // Index of the reading nearest to time x in an increasing array of times (null if none).
  KN.nearestIndex = function (t, x) {
    var n = t.length;
    if (n === 0) return null;
    var lo = 0, hi = n - 1;
    while (hi - lo > 1) {
      var mid = (lo + hi) >> 1;
      if (t[mid] <= x) lo = mid; else hi = mid;
    }
    if (x <= t[lo]) return lo;
    if (x >= t[hi]) return hi;
    return (x - t[lo]) <= (t[hi] - x) ? lo : hi;
  };

  // What the hover shows at reading `idx`: a row per series with its colour and value.
  KN.tooltipRows = function (spec, idx) {
    return spec.series.map(function (s, i) {
      var v = readingAt(spec.data[i + 1], idx, spec.gaps[i]);
      var text = (typeof v === 'number' && isFinite(v)) ? v.toFixed(2) + ' ' + spec.unit : 'no data';
      return { code: s.code, label: s.label, color: s.color, text: text };
    });
  };
})(KN);
