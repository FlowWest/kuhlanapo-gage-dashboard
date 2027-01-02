// The words on the page, with no DOM so they can be tested in R's V8
// (tests/testthat/test-site-notes.R): the fixed captions from captions.html (R8), each
// plot's one-line "data through" note (R7) and the text alternative for each plot.
// notes.js puts them on the page. Needs data.js, plotdata.js and linking.js loaded first.
(function (KN) {
  'use strict';

  function bad(message) { return new KN.DataError('format', message); }

  var PLOTS = ['streamgages', 'groundwater'];
  var ENTITIES = { '&amp;': '&', '&lt;': '<', '&gt;': '>', '&quot;': '"', '&#39;': "'", '&apos;': "'",
                   '&nbsp;': '\u00a0', '&rsquo;': '\u2019', '&lsquo;': '\u2018', '&ldquo;': '\u201c',
                   '&rdquo;': '\u201d', '&ndash;': '\u2013', '&mdash;': '\u2014' };

  // One caption per plot from the captions file: <p data-caption="streamgages">text</p>.
  // Plain text only (no markup), every plot present once, no other names.
  KN.parseCaptions = function (html) {
    var re = /<p\s+data-caption="([^"]*)"\s*>([\s\S]*?)<\/p>/g, out = {}, m;
    // comments in the file (the note to editors) are not captions
    var text = String(html || '').replace(/<!--[\s\S]*?-->/g, '');
    while ((m = re.exec(text)) !== null) {
      var key = m[1];
      if (PLOTS.indexOf(key) < 0) throw bad('unknown caption ' + key);
      if (out[key] !== undefined) throw bad('caption repeated: ' + key);
      var raw = m[2];
      if (/[<>]/.test(raw)) throw bad('markup in the ' + key + ' caption');
      var plain = raw.replace(/\s+/g, ' ').trim().replace(/&[#a-z0-9]+;/gi, function (e) {
        return ENTITIES[e] !== undefined ? ENTITIES[e] : e;
      });
      if (!plain) throw bad('empty ' + key + ' caption');
      out[key] = plain;
    }
    PLOTS.forEach(function (k) { if (out[k] === undefined) throw bad('no caption for ' + k); });
    return out;
  };

  // One short line per plot: the date, in Pacific time, of its latest reading and how the data
  // arrives (R7): "Streamgage data through Dec 30, 2026 (telemetered)" and "Piezometer data
  // through Nov 4, 2026 (field download)", the second being why it can be weeks behind.
  var THROUGH = { streamgages: ['Streamgage data through ', ' (telemetered)'],
                  groundwater: ['Piezometer data through ', ' (field download)'] };
  KN.dataThrough = function (meta, kind) {
    if (!THROUGH.hasOwnProperty(kind)) throw bad('unknown plot ' + kind);
    return THROUGH[kind][0] + KN.dateText(meta[kind].data_through) + THROUGH[kind][1];
  };

  // The text alternative for a plot (for screen readers): what it shows, the window shown
  // and each visible line's latest reading in that window. `range` is { from, to, end }:
  // the window's two dates as text, and its end as epoch seconds. Needs linking.js.
  KN.plotDescription = function (spec, range, visible) {
    var groundwater = spec.kind === 'groundwater';
    var head = 'Line chart, ' + (groundwater ? 'Groundwater' : 'Streamgages') + ': ' +
      (groundwater ? 'groundwater elevation in ' : 'water depth in ') + spec.unit + ', ' + range.from + ' to ' + range.to + '.';
    var label = {};
    spec.series.forEach(function (s) { label[s.code] = s.code === 'lake_level' ? s.label : s.code; });
    var reads = KN.endReadings(spec, range.end).filter(function (r) { return visible.indexOf(r.code) >= 0; });
    if (reads.length === 0) return head + ' No readings in this window yet.';
    return head + ' Latest readings: ' + reads.map(function (r) {
      return label[r.code] + ' ' + r.value.toFixed(2) + ' ' + spec.unit;
    }).join('; ') + '.';
  };
})(KN);
