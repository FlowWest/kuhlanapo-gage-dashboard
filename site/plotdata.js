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

  // Everything the drawing needs for one plot: the aligned data (times, then one array
  // per series in a fixed order), how to draw each series, and the axis labels.
  // Gaps stay nulls and are never bridged (R5); a dry gage is zero, not a gap.
  KN.plotSpec = function (meta, extract, kind) {
    var def = kindOf(kind);
    // by code, so the order does not depend on how the metadata happens to list them
    var locs = meta.locations.filter(function (l) { return l.category === def.category; })
      .sort(function (a, b) { return a.code < b.code ? -1 : a.code > b.code ? 1 : 0; });
    var series = [], data = [extract.t];

    function add(code, label, color, fill) {
      if (!extract.series[code]) throw bad('extract has no series ' + code);
      data.push(extract.series[code]);
      series.push({ code: code, label: label, color: color, width: LINE_WIDTH,
                    spanGaps: false, points: false, fill: !!fill });
    }
    locs.forEach(function (l) { add(l.code, l.code, l.color, false); });
    if (kind === 'groundwater') add('lake_level', meta.lake_level.label, LAKE_COLOR, true);

    var axes = kind === 'streamgages'
      ? { left: 'Depth (' + meta.units.depth + ')' }
      : { left: 'Groundwater elevation (' + meta.datum.label + ')',
          right: 'Elevation (' + meta.datum.secondary_label + ')' };
    return { kind: kind, data: data, series: series, axes: axes,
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
      var v = spec.data[i + 1][idx];
      var text = (typeof v === 'number' && isFinite(v)) ? v.toFixed(2) + ' ' + spec.unit : 'no data';
      return { code: s.code, label: s.label, color: s.color, text: text };
    });
  };
})(KN);
