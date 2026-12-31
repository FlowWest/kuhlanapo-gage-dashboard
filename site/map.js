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

  // Labels go on the side away from the neighbouring transect so they overlap less.
  function labelDirection(spec) {
    return /^(PZ-A|MC-02)/.test(spec.code) ? 'right' : 'left';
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

    specs.forEach(function (spec) {
      L.marker([spec.lat, spec.lon], { icon: markerIcon(spec), keyboard: false, title: spec.name })
        .bindTooltip(spec.label, { permanent: true, direction: labelDirection(spec), offset: [labelDirection(spec) === 'right' ? 8 : -8, 0], className: 'kn-label' })
        .addTo(map);
    });

    // frame the markers; the panel is sized by CSS, so refit once the layout is final
    // and whenever the embed is resized (ignoring a collapsed, zero-size container)
    var bounds = KN.mapBounds(specs);
    function refit() {
      if (el.clientWidth < 40 || el.clientHeight < 40) return;
      map.invalidateSize();
      // room at the bottom so the tile credit never covers a marker or its label
      map.fitBounds(bounds, { animate: false, paddingBottomRight: [0, 22] });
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
