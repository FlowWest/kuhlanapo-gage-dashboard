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
  var PRESET_KEYS = ['1d', '7d', '30d', '12m', 'all'];
  // Short labels for the buttons, the full names for hovering and screen readers (R13).
  var PRESET_LABELS = { '1d': '1d', '7d': '7d', '30d': '30d', '12m': '12m', all: 'All data' };
  var PRESET_TITLES = { '1d': 'Last day', '7d': 'Last 7 days', '30d': 'Last 30 days', '12m': 'Last 12 months',
                        all: 'All Data' };
  var MONTHS = ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec'];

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

  function waterYear(meta, kind, key) {
    var list = meta[kind].windows.water_years;
    for (var i = 0; i < list.length; i++) if ('wy' + list[i].wy === key) return list[i];
    return null;
  }

  // The visible window as epoch seconds: the plot's default, one of the presets, or a
  // water year ('wy2026'). The presets and the default end at that plot's own latest
  // reading (R11-R13); a finished water year ends on the next 1 October. The starts
  // come from the metadata, where the writer has already applied the display start.
  KN.windowRange = function (meta, kind, key) {
    kindOf(kind);
    var w = meta[kind].windows;
    var wy = /^wy\d+$/.test(key) ? waterYear(meta, kind, key) : null;
    if (wy) return { start: seconds(wy.start), end: seconds(wy.end) };
    var start;
    if (key === 'default') start = w.default_start;
    else if (PRESET_KEYS.indexOf(key) >= 0) start = w.presets[key];
    else throw bad('unknown window ' + key);
    return { start: seconds(start), end: seconds(w.end) };
  };

  // "Dec 5, 2025" from an ISO time in Pacific time (read from the text, so it needs no Intl).
  function dateText(iso) {
    var p = /^(\d{4})-(\d\d)-(\d\d)/.exec(iso);
    if (!p) throw bad('not a time: ' + iso);
    return MONTHS[Number(p[2]) - 1] + ' ' + Number(p[3]) + ', ' + p[1];
  }

  KN.dateText = dateText;

  // What a water year button is called in full: which year, running to date if it is not
  // over, and where the data starts if the record began partway through it.
  function waterYearTitle(y) {
    var n = y.wy;
    var toDate = y.end.slice(0, 10) < n + '-10-01';
    var clipped = y.start.slice(0, 10) > (n - 1) + '-10-01';
    return 'Water Year ' + n + (toDate ? ' to date' : '') + ' (Oct 1, ' + (n - 1) + ' \u2013 Sep 30, ' + n + ')' +
      (clipped ? '; data starts ' + dateText(y.start) : '');
  }

  // The buttons in order (1d, 7d, 30d, 12m, a water year each, All data); the one whose
  // window is the plot's default is pressed.
  KN.presetButtons = function (meta, kind) {
    kindOf(kind);
    var def = KN.windowRange(meta, kind, 'default');
    var buttons = PRESET_KEYS.slice(0, 4).map(function (key) {
      return { key: key, label: PRESET_LABELS[key], title: PRESET_TITLES[key] };
    });
    meta[kind].windows.water_years.forEach(function (y) {
      buttons.push({ key: 'wy' + y.wy, label: 'WY' + y.wy, title: waterYearTitle(y) });
    });
    buttons.push({ key: 'all', label: PRESET_LABELS.all, title: PRESET_TITLES.all });

    var pressed = false;   // windows can coincide (e.g. 12m and all, early on): press only the first
    return buttons.map(function (b) {
      var r = KN.windowRange(meta, kind, b.key);
      b.start = r.start;
      b.active = !pressed && r.start === def.start && r.end === def.end;
      if (b.active) pressed = true;
      return b;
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
  // `only` (optional) is a list of the codes that are shown; the others get no row.
  KN.tooltipRows = function (spec, idx, only) {
    var rows = [];
    spec.series.forEach(function (s, i) {
      if (only && only.indexOf(s.code) < 0) return;
      var v = readingAt(spec.data[i + 1], idx, spec.gaps[i]);
      var text = (typeof v === 'number' && isFinite(v)) ? v.toFixed(2) + ' ' + spec.unit : 'no data';
      rows.push({ code: s.code, label: s.label, color: s.color, text: text });
    });
    return rows;
  };
})(KN);
