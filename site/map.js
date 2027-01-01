// Draws the map with Leaflet: the basemap, the preserve boundary, the stream lines and
// the locations this page shows. What to draw (markers, framing, stream weights) is
// decided in mapdata.js, which is tested; this file is the drawing. If the layers cannot
// be loaded the map panel says so briefly and the rest of the page carries on.
(function () {
  'use strict';

  // Esri World Light Gray Canvas, as in the existing map app. The terms of use are to
  // be confirmed before go-live (plan.md, Risks).
  var TILE_URL = 'https://server.arcgisonline.com/ArcGIS/rest/services/Canvas/World_Light_Gray_Base/MapServer/tile/{z}/{y}/{x}';
  var TILE_ATTRIBUTION = 'Tiles &copy; Esri &mdash; Esri, DeLorme, NAVTEQ';

  var SHAPES = {
    circle:   '<circle cx="9" cy="9" r="6" />',
    triangle: '<polygon points="9,2 16.5,15 1.5,15" />'
  };

  function markerIcon(spec) {
    var svg = '<svg width="18" height="18" viewBox="0 0 18 18" aria-hidden="true" ' +
      'style="fill:' + spec.color + ';stroke:#fff;stroke-width:1.6;stroke-linejoin:round">' +
      SHAPES[spec.shape] + '</svg>';
    return L.divIcon({ className: 'kn-marker', html: svg, iconSize: [18, 18], iconAnchor: [9, 9] });
  }

  // Labels go on the side away from the neighbouring transect so they overlap less;
  // PZ-C3 sits on the west edge of the frame, so its label goes above it.
  function labelDirection(spec) {
    if (spec.code === 'PZ-C3') return 'top';
    return /^(PZ-A|MC-02)/.test(spec.code) ? 'right' : 'left';
  }
  function labelOffset(direction) {
    return direction === 'top' ? [0, -8] : [direction === 'right' ? 8 : -8, 0];
  }

  function message(el, text) {
    el.innerHTML = '';
    var p = document.createElement('p');
    p.className = 'placeholder';
    p.textContent = text;
    el.appendChild(p);
  }

  function draw(el, meta, geo, layers) {
    el.innerHTML = '';
    var specs = KN.markerSpecs(meta, geo, layers);
    var map = L.map(el, {
      minZoom: 12,
      maxZoom: 17,
      zoomSnap: 0.25,
      scrollWheelZoom: false,                 // an embedded map must not capture page scrolling
      dragging: !L.Browser.mobile,            // one-finger drags scroll the page on a phone
      attributionControl: false               // added below: just the tile credit, no Leaflet flag, to save room
    });
    L.control.attribution({ prefix: false }).addAttribution(TILE_ATTRIBUTION).addTo(map);
    KN.map = map;                             // for the linking code (T16) and for checks
    L.tileLayer(TILE_URL, { attribution: TILE_ATTRIBUTION, maxZoom: 17, maxNativeZoom: 16 }).addTo(map);

    L.geoJSON(geo.boundary, {
      interactive: false,
      style: { color: '#d97706', weight: 2, fillColor: '#d97706', fillOpacity: 0.08, dashArray: '6 4' }
    }).addTo(map);

    ['casing', 'core'].forEach(function (part) {
      L.geoJSON(geo.streams, {
        interactive: false,
        style: function (f) {
          var s = KN.streamStyle(f.properties && f.properties.name)[part];
          return { color: s.color, weight: s.weight, opacity: s.opacity, lineCap: 'round', lineJoin: 'round' };
        }
      }).addTo(map);
    });

    var link = KN.shared(meta);
    // a touch screen has no hover: a tap highlights a location and a tap elsewhere clears it
    var touchOnly = !!(window.matchMedia && window.matchMedia('(hover: none)').matches);

    // a line through each transect's piezometers, with a wide invisible band to click;
    // clicking one filters the groundwater plot to it (and the chips do the same)
    var transects = {};
    KN.transectLines(specs).forEach(function (t) {
      // Vector layers are added as a group: added one by one before the map has a view, a
      // path asks for the renderer early and is drawn before the renderer is ready.
      var line = L.polyline(t.points, { color: '#6b7280', weight: 2, opacity: 0.75, dashArray: '2 5', lineCap: 'round', interactive: false });
      var hit = L.polyline(t.points, { color: '#000', weight: 18, opacity: 0, className: 'kn-transect-hit' });
      L.layerGroup([line, hit]).addTo(map);
      var end = t.points[t.anchor];
      L.marker(end, { icon: L.divIcon({ className: 'kn-none', html: '', iconSize: [0, 0] }), interactive: false, keyboard: false })
        .bindTooltip(t.label, { permanent: true, direction: 'bottom', offset: [0, 8], className: 'kn-transect' }).addTo(map);
      hit.bindTooltip('Show only ' + t.label, { sticky: true });
      hit.on('click', function (e) { L.DomEvent.stopPropagation(e); link.transect.toggle(t.id); });
      transects[t.id] = line;
    });
    function styleTransects(chosen) {
      Object.keys(transects).forEach(function (id) {
        transects[id].setStyle(chosen === id ? { color: '#111827', weight: 3, opacity: 1, dashArray: null }
                                             : { color: '#6b7280', weight: 2, opacity: chosen ? 0.35 : 0.75, dashArray: '2 5' });
      });
    }

    var markers = {};
    specs.forEach(function (spec) {
      var m = L.marker([spec.lat, spec.lon], { icon: markerIcon(spec), keyboard: false, title: spec.name })
        .bindTooltip(spec.label, { permanent: true, direction: labelDirection(spec), offset: labelOffset(labelDirection(spec)), className: 'kn-label' })
        .addTo(map);
      markers[spec.code] = m;
      if (!touchOnly) {
        m.on('mouseover', function () { link.highlight.set(spec.code); });
        m.on('mouseout', function () { link.highlight.clear(); });
      }
      m.on('click', function (e) {
        L.DomEvent.stopPropagation(e);
        if (touchOnly) link.highlight.set(link.highlight.get() === spec.code ? null : spec.code);
      });
    });
    map.on('click', function () { link.highlight.clear(); });
    KN.markers = markers;                     // for checks in a browser

    // one look per state on the marker and its code label (R14): emphasised, dimmed, or
    // faded because another transect is chosen
    function styleMarkers() {
      var active = link.highlight.get(), chosen = link.transect.get();
      Object.keys(markers).forEach(function (code) {
        var m = markers[code], st = KN.highlightState(active, code);
        var on = KN.transectsOf(code);
        var out = !!(chosen && on.length && on.indexOf(chosen) < 0);
        var els = [m.getElement(), m.getTooltip() && m.getTooltip().getElement()];
        els.forEach(function (el) {
          if (!el) return;
          el.classList.toggle('is-hi', st === 'highlight');
          el.classList.toggle('is-dim', st === 'dim' && !out);
          el.classList.toggle('is-out', out);
        });
      });
    }
    link.highlight.subscribe(styleMarkers);
    link.transect.subscribe(function (id) { styleTransects(id); styleMarkers(); });
    window.setTimeout(styleMarkers, 0);

    // frame the default area of interest; the panel is sized by CSS, so refit once the
    // layout is final and whenever the embed is resized (ignoring a collapsed container)
    function refit() {
      if (el.clientWidth < 40 || el.clientHeight < 40) return;
      map.invalidateSize();
      map.fitBounds(KN.DEFAULT_AOI, { animate: false });
    }
    refit();
    window.setTimeout(refit, 0);
    window.addEventListener('resize', refit);
  }

  document.addEventListener('kn:ready', function (e) {
    if (e.detail.panels.indexOf('map') < 0) return;
    var el = document.getElementById('map');
    try {
      var layers = KN.parseLayers(document.body.getAttribute('data-map-layers'));
      KN.loadGeo(KN.geoFilesNeeded(layers), KN.makeFetchJson('data/', 'geo/'), function (err, geo) {
        if (err) {
          if (window.console && console.error) console.error('map not shown:', err.kind, err.message);
          message(el, 'The map could not be loaded.');
          return;
        }
        try { draw(el, e.detail.data.meta, geo, layers); }
        catch (drawErr) {
          if (window.console && console.error) console.error('map not shown:', drawErr);
          message(el, 'The map could not be loaded.');
        }
      });
    } catch (e2) {
      message(el, 'The map could not be loaded.');
    }
  });
})();
