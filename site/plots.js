// Draws the page's time-series plots with uPlot: one per declared panel (streamgages,
// groundwater), with window buttons and a hover that shows every location's value.
// What to draw (windows, series, axes, hover values) is decided in plotdata.js, which is
// tested; this file is the drawing. Times are shown in Pacific time (R9).
(function () {
  'use strict';

  var ZONE = 'America/Los_Angeles';
  var KINDS = ['streamgages', 'groundwater'];
  KN.plots = {};

  function tzDate(ts) { return uPlot.tzDate(new Date(ts * 1e3), ZONE); }

  var hoverTime = (typeof Intl !== 'undefined' && Intl.DateTimeFormat)
    ? new Intl.DateTimeFormat('en-US', { timeZone: ZONE, weekday: 'short', month: 'short', day: 'numeric',
                                         year: 'numeric', hour: 'numeric', minute: '2-digit', timeZoneName: 'short' })
    : null;
  function formatTime(sec) {
    return hoverTime ? hoverTime.format(new Date(sec * 1e3)) : new Date(sec * 1e3).toISOString();
  }

  var dayFormat = (typeof Intl !== 'undefined' && Intl.DateTimeFormat)
    ? new Intl.DateTimeFormat('en-US', { timeZone: ZONE, month: 'short', day: 'numeric', year: 'numeric' })
    : null;
  function dayText(sec) {
    return dayFormat ? dayFormat.format(new Date(sec * 1e3)) : new Date(sec * 1e3).toISOString().slice(0, 10);
  }

  function message(el, text) {
    el.innerHTML = '';
    var p = document.createElement('p');
    p.className = 'placeholder';
    p.textContent = text;
    el.appendChild(p);
  }

  // The order lines are painted in (later ones on top): the lake band first, then the
  // locations with the highest latest reading, so a low or dry one (MC-02 at 0.4 ft beside
  // MC-03 at 5 ft, or all three at zero) is not hidden under the others.
  function paintOrder(spec) {
    function latest(i) {
      var a = spec.data[i + 1];
      for (var k = a.length - 1; k >= 0; k--) if (typeof a[k] === 'number') return a[k];
      return -Infinity;
    }
    var idx = spec.series.map(function (s, i) { return i; });
    idx.sort(function (a, b) {
      var fa = spec.series[a].fill ? 1 : 0, fb = spec.series[b].fill ? 1 : 0;
      if (fa !== fb) return fb - fa;
      return latest(b) - latest(a) || a - b;
    });
    return idx;
  }

  function seriesOptions(spec, order) {
    var s = [{}];
    order.map(function (i) { return spec.series[i]; }).forEach(function (d) {
      s.push({
        label: d.label,
        stroke: d.color,
        width: d.width,
        spanGaps: d.spanGaps,
        points: { show: d.points },
        fill: d.fill ? d.color + '33' : undefined,
        scale: 'y'
      });
    });
    return s;
  }

  function axisOptions(meta, spec) {
    var font = '12px system-ui, sans-serif';
    var common = { font: font, labelFont: font, stroke: '#5f6b76', ticks: { stroke: '#d9dee3', width: 1 },
                   grid: { stroke: '#e8ecef', width: 1 } };
    var axes = [
      Object.assign({ scale: 'x' }, common, { space: 70 }),
      Object.assign({ scale: 'y', label: spec.axes.left, labelSize: 18, size: 54 }, common)
    ];
    if (spec.axes.right) {
      axes.push(Object.assign({ scale: 'r', side: 1, label: spec.axes.right, labelSize: 18, size: 54 }, common,
                              { grid: { show: false } }));
    }
    return axes;
  }

  function scaleOptions(meta, spec, win) {
    var scales = { x: { time: true, min: win.start, max: win.end } };
    if (spec.kind === 'streamgages') {
      scales.y = { range: function (u, min, max) { return KN.depthRange(min, max); } };
    } else {
      scales.y = {};
      // Rumsey elevation is a second reading of the same axis, offset by the datum
      scales.r = { from: 'y', range: function (u, min, max) {
        return [KN.toRumsey(meta, min), KN.toRumsey(meta, max)];
      } };
    }
    return scales;
  }

  // The hover: a vertical line (uPlot's cursor) and a small box with the time and the
  // value at every location.
  function tooltipPlugin(spec, box, link) {
    var tip = document.createElement('div');
    tip.className = 'plot-tip';
    tip.hidden = true;
    box.appendChild(tip);
    var last = '';

    function render(u, idx) {
      var rows = KN.tooltipRows(spec, idx, KN.visibleCodes(spec, link.transect.get()));
      var html = '<div class="plot-tip-time"></div>';
      tip.innerHTML = html;
      tip.firstChild.textContent = formatTime(spec.data[0][idx]);
      rows.forEach(function (r) {
        var row = document.createElement('div');
        row.className = 'plot-tip-row';
        var sw = document.createElement('span');
        sw.className = 'plot-tip-swatch';
        sw.style.background = r.color;
        var name = document.createElement('span');
        name.className = 'plot-tip-name';
        name.textContent = r.label;
        var val = document.createElement('span');
        val.className = 'plot-tip-value';
        val.textContent = r.text;
        row.appendChild(sw); row.appendChild(name); row.appendChild(val);
        tip.appendChild(row);
      });
    }

    return { hooks: {
      setCursor: function (u) {
        var left = u.cursor.left;
        if (left == null || left < 0) { tip.hidden = true; last = ''; return; }
        var idx = KN.nearestIndex(spec.data[0], u.posToVal(left, 'x'));
        if (idx == null) { tip.hidden = true; return; }
        var key = idx + '|' + link.transect.get();
        if (key !== last) { render(u, idx); last = key; }
        tip.hidden = false;
        // beside the cursor, flipped to the other side near the right edge, kept inside the box
        var w = tip.offsetWidth, h = tip.offsetHeight;
        var x = left + u.bbox.left / (window.devicePixelRatio || 1) + 14;
        if (x + w > box.clientWidth - 4) x = x - w - 28;
        var y = (u.cursor.top || 0) + 8;
        if (y + h > box.clientHeight - 4) y = Math.max(4, box.clientHeight - h - 4);
        tip.style.transform = 'translate(' + Math.max(4, x) + 'px,' + y + 'px)';
      }
    } };
  }

  function buildPresets(host, meta, kind, setWindow) {
    host.innerHTML = '';
    host.setAttribute('role', 'group');
    host.setAttribute('aria-label', 'Time window');
    var buttons = KN.presetButtons(meta, kind).map(function (p) {
      var b = document.createElement('button');
      b.type = 'button';
      b.className = 'preset';
      b.textContent = p.label;
      b.title = p.title;
      b.setAttribute('aria-label', p.title);
      b.setAttribute('data-key', p.key);
      b.setAttribute('aria-pressed', p.active ? 'true' : 'false');
      b.addEventListener('click', function () {
        buttons.forEach(function (o) { o.setAttribute('aria-pressed', o === b ? 'true' : 'false'); });
        setWindow(p.key);
      });
      host.appendChild(b);
      return b;
    });
  }

  // The transect chips: All, A, B, C. They do what clicking a transect line on the map
  // does, so the filter also works by keyboard and on a touch screen.
  function buildTransects(host, meta, link) {
    host.innerHTML = '';
    host.setAttribute('role', 'group');
    host.setAttribute('aria-label', 'Show one transect');
    var title = document.createElement('span');
    title.className = 'transects-title';
    title.textContent = 'Transect';
    host.appendChild(title);
    var chips = [{ id: null, label: 'All' }].concat(KN.transectIds(meta).map(function (id) { return { id: id, label: id }; }))
      .map(function (c) {
        var b = document.createElement('button');
        b.type = 'button';
        b.className = 'preset';
        b.textContent = c.label;
        b.title = c.id ? 'Show only transect ' + c.id : 'Show every piezometer';
        b.setAttribute('aria-label', b.title);
        b.addEventListener('click', function () { link.transect.set(c.id); });
        host.appendChild(b);
        return { id: c.id, el: b };
      });
    function sync(id) {
      chips.forEach(function (c) { c.el.setAttribute('aria-pressed', c.id === id ? 'true' : 'false'); });
    }
    link.transect.subscribe(sync);
    sync(link.transect.get());
  }

  var LABEL_GAP = 13;                           // least spacing between end-of-line labels, px
  var LABEL_SPACE = 62;                         // room kept right of the plot for the labels, px

  function draw(kind, meta, extract) {
    var panel = document.getElementById('panel-' + kind);
    var box = panel.querySelector('.plot-canvas');
    var host = document.querySelector('.presets[data-for="' + kind + '"]');
    var chipHost = document.querySelector('.transects[data-for="' + kind + '"]');
    var spec, win, link;
    try {
      spec = KN.plotSpec(meta, extract, kind);
      win = KN.windowRange(meta, kind, 'default');
      link = KN.shared(meta);
    } catch (e) {
      if (window.console && console.error) console.error('plot not drawn:', kind, e && e.message);
      message(box, 'This plot could not be shown.');
      return;
    }
    box.innerHTML = '';
    var order = paintOrder(spec);
    var uIndex = {}, codeAt = {}, baseWidth = {}, labels = {}, applying = false;
    order.forEach(function (i, n) { uIndex[spec.series[i].code] = n + 1; codeAt[n + 1] = spec.series[i].code; });
    spec.series.forEach(function (s) { baseWidth[s.code] = s.width; });

    // one label per line, at the end of the line (R16); positions are set in layoutLabels
    spec.series.forEach(function (s) {
      var el = document.createElement('div');
      el.className = 'plot-label';
      el.hidden = true;
      var dot = document.createElement('i');
      dot.style.background = s.color;
      var txt = document.createElement('span');
      txt.textContent = s.code === 'lake_level' ? s.label : s.code;
      el.appendChild(dot); el.appendChild(txt);
      el.addEventListener('mouseenter', function () { link.highlight.set(s.code); });
      el.addEventListener('mouseleave', function () { link.highlight.clear(); });
      box.appendChild(el);
      labels[s.code] = el;
    });

    var u;
    // place each visible line's label beside the end of the line, nudged apart
    function layoutLabels() {
      if (!u || !u.bbox) return;
      var dpr = window.devicePixelRatio || 1;
      var top = u.bbox.top / dpr, h = u.bbox.height / dpr;
      // past the right-hand (Rumsey) axis and its title, when the plot has one
      var axisW = spec.axes.right ? 78 : 0;          // its tick numbers (54) and title (18), and a gap
      var x = u.bbox.left / dpr + u.bbox.width / dpr + axisW + 6;
      var visible = KN.visibleCodes(spec, link.transect.get());
      var reads = KN.endReadings(spec, u.scales.x.max).filter(function (r) { return visible.indexOf(r.code) >= 0; });
      var ys = reads.map(function (r) {
        var y = u.valToPos(r.value, 'y');
        return (y >= -2 && y <= h + 2) ? y : null;
      });
      var placed = KN.nudgeLabels(ys, LABEL_GAP, 6, Math.max(6, h - 6));
      var shown = {};
      reads.forEach(function (r, n) {
        if (placed[n] === null) return;
        var el = labels[r.code];
        el.hidden = false;
        el.style.transform = 'translate(' + x + 'px,' + (top + placed[n] - 5) + 'px)';
        shown[r.code] = true;
      });
      Object.keys(labels).forEach(function (c) { if (!shown[c]) labels[c].hidden = true; });
    }

    // the line under the cursor (or under the mouse on a label) becomes the page's
    // highlighted location, and the reverse (R14)
    // the text alternative for screen readers: what the plot shows right now
    box.setAttribute('role', 'img');
    var lastDescription = '';
    function describe() {
      if (!u || !u.scales.x) return;
      var text = KN.plotDescription(spec, { from: dayText(u.scales.x.min), to: dayText(u.scales.x.max), end: u.scales.x.max },
                                    KN.visibleCodes(spec, link.transect.get()));
      if (text !== lastDescription) { box.setAttribute('aria-label', text); lastDescription = text; }
    }

    var linkPlugin = { hooks: {
      draw: function () { layoutLabels(); describe(); },
      setSeries: function (uu, i, o) {
        if (applying || !o || !o.focus) return;
        link.highlight.set(i == null ? null : (codeAt[i] || null));
      }
    } };

    u = new uPlot({
      width: Math.max(box.clientWidth, 100),
      height: Math.max(box.clientHeight, 100),
      tzDate: tzDate,
      legend: { show: false },
      cursor: { y: false, drag: { x: false, y: false }, points: { size: 7 }, focus: { prox: 24 } },
      focus: { alpha: 0.3 },
      select: { show: false },
      padding: [10, LABEL_SPACE + (spec.axes.right ? 24 : 0), 0, 0],
      scales: scaleOptions(meta, spec, win),
      axes: axisOptions(meta, spec),
      series: seriesOptions(spec, order),
      plugins: [tooltipPlugin(spec, box, link), linkPlugin]
    }, [spec.data[0]].concat(order.map(function (i) { return spec.draw[i + 1]; })), box);

    u.over.addEventListener('mouseleave', function () { link.highlight.clear(); });

    function applyHighlight(code) {
      applying = true;
      try {
        spec.series.forEach(function (s) {
          u.series[uIndex[s.code]].width = baseWidth[s.code] + (s.code === code ? 1.5 : 0);
        });
        u.setSeries(code && uIndex[code] ? uIndex[code] : null, { focus: true });
      } finally { applying = false; }
      var mine = !!(code && uIndex[code]);
      spec.series.forEach(function (s) {
        var el = labels[s.code];
        var st = mine ? KN.highlightState(code, s.code) : 'normal';
        el.classList.toggle('is-hi', st === 'highlight');
        el.classList.toggle('is-dim', st === 'dim');
      });
    }
    link.highlight.subscribe(applyHighlight);

    // the transect filter only applies to the groundwater plot; the stage gages stay as they are
    if (kind === 'groundwater') {
      link.transect.subscribe(function () {
        var visible = KN.visibleCodes(spec, link.transect.get());
        if (link.highlight.get() && visible.indexOf(link.highlight.get()) < 0) link.highlight.clear();
        spec.series.forEach(function (s) { u.setSeries(uIndex[s.code], { show: visible.indexOf(s.code) >= 0 }); });
        layoutLabels();
      });
      if (chipHost) buildTransects(chipHost, meta, link);
    }

    function fit() {
      var w = box.clientWidth, h = box.clientHeight;
      if (w < 40 || h < 40) return;          // hidden or mid-layout: keep the last size
      if (w !== u.width || h !== u.height) u.setSize({ width: w, height: h });
    }
    if (window.ResizeObserver) new ResizeObserver(fit).observe(box);
    else window.addEventListener('resize', fit);
    fit();

    if (host) {
      buildPresets(host, meta, kind, function (key) {
        var r = KN.windowRange(meta, kind, key);
        u.setScale('x', { min: r.start, max: r.end });
      });
    }
    KN.plots[kind] = { u: u, spec: spec };
  }

  document.addEventListener('kn:ready', function (e) {
    var d = e.detail;
    KINDS.forEach(function (kind) {
      if (d.panels.indexOf(kind) >= 0) draw(kind, d.data.meta, d.data[kind]);
    });
  });
})();
