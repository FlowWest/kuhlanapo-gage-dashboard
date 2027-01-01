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
  function tooltipPlugin(spec, box) {
    var tip = document.createElement('div');
    tip.className = 'plot-tip';
    tip.hidden = true;
    box.appendChild(tip);
    var last = -1;

    function render(u, idx) {
      var rows = KN.tooltipRows(spec, idx);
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
        if (left == null || left < 0) { tip.hidden = true; last = -1; return; }
        var idx = KN.nearestIndex(spec.data[0], u.posToVal(left, 'x'));
        if (idx == null) { tip.hidden = true; return; }
        if (idx !== last) { render(u, idx); last = idx; }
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

  function draw(kind, meta, extract) {
    var panel = document.getElementById('panel-' + kind);
    var box = panel.querySelector('.plot-canvas');
    var host = document.querySelector('.presets[data-for="' + kind + '"]');
    var spec, win;
    try {
      spec = KN.plotSpec(meta, extract, kind);
      win = KN.windowRange(meta, kind, 'default');
    } catch (e) {
      if (window.console && console.error) console.error('plot not drawn:', kind, e && e.message);
      message(box, 'This plot could not be shown.');
      return;
    }
    box.innerHTML = '';
    var order = paintOrder(spec);

    var u = new uPlot({
      width: Math.max(box.clientWidth, 100),
      height: Math.max(box.clientHeight, 100),
      tzDate: tzDate,
      legend: { show: false },
      cursor: { y: false, drag: { x: false, y: false }, points: { size: 7 } },
      select: { show: false },
      padding: [10, 10, 0, 0],
      scales: scaleOptions(meta, spec, win),
      axes: axisOptions(meta, spec),
      series: seriesOptions(spec, order),
      plugins: [tooltipPlugin(spec, box)]
    }, [spec.data[0]].concat(order.map(function (i) { return spec.draw[i + 1]; })), box);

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
