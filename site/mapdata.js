// The map's logic, with no Leaflet and no DOM so it can be tested in R's V8
// (tests/testthat/test-site-map.R): which markers a page shows, how the map is framed
// and how the streams are styled. map.js draws it. Needs data.js loaded first.
(function (KN) {
  'use strict';

  function bad(message) { return new KN.DataError('format', message); }

  // A marker shape per kind of location (R15); the colour is the location's own from
  // the metadata, the same as its line in the plots.
  var LAYERS = {
    gages:        { category: 'Stage Gage',  shape: 'triangle' },
    piezometers:  { category: 'Piezometer', shape: 'circle' }
  };

  // One marker per point of each requested layer, joined to the metadata by code.
  // Refused if a point has no metadata, or a location of that kind has no point:
  // a map that quietly drops a location would mislead.
  KN.markerSpecs = function (meta, geo, layers) {
    var byCode = {};
    meta.locations.forEach(function (l) { byCode[l.code] = l; });
    var specs = [];
    layers.forEach(function (layer) {
      var def = LAYERS[layer];
      if (!def) throw bad('unknown map layer ' + layer);
      if (!geo[layer]) throw bad('layer ' + layer + ' not loaded');
      var seen = {};
      geo[layer].features.forEach(function (f) {
        var code = f.properties && f.properties.code;
        var loc = byCode[code];
        if (!loc) throw bad('point ' + code + ' has no metadata');
        if (loc.category !== def.category) throw bad('point ' + code + ' is not a ' + def.category);
        var c = f.geometry && f.geometry.coordinates;
        if (!f.geometry || f.geometry.type !== 'Point' || !c || typeof c[0] !== 'number' || typeof c[1] !== 'number') {
          throw bad('point ' + code + ' has no coordinates');
        }
        seen[code] = true;
        specs.push({ code: code, label: code, name: loc.label, category: loc.category,
                     color: loc.color, shape: def.shape, lon: c[0], lat: c[1] });
      });
      meta.locations.forEach(function (l) {
        if (l.category === def.category && !seen[l.code]) throw bad('location ' + l.code + ' has no point');
      });
    });
    return specs;
  };

  // The default area of interest, [[south, west], [north, east]], chosen by the product
  // owner and used by every page's map so the maps agree. It is square, to fill the square
  // map: the preserve's full width (west and east edges of the boundary) and the northern
  // 1.4 km of it, which holds every gage and piezometer with room for their labels. The
  // boundary and streams are drawn and show where they fall inside it; the preserve is
  // 2 km long, so the southern tail of the stream runs out of frame.
  KN.DEFAULT_AOI = [[39.0169, -122.9150], [39.0296, -122.8988]];

  // Streams are a dark casing under a lighter core, as in the existing map app, heavier
  // for the main channels so the bifurcation reads at a glance.
  var STREAM_WEIGHTS = [          // [name contains, casing, core]
    ['Mainstem',          7, 5],
    ['West Branch',       5, 3],
    ['Canal',             5, 3],
    ['Historical',        5, 3],
    ['Secondary Channel', 4, 2]
  ];
  KN.streamStyle = function (name) {
    var casing = 3, core = 1;
    STREAM_WEIGHTS.some(function (w) {
      if (String(name || '').indexOf(w[0]) >= 0) { casing = w[1]; core = w[2]; return true; }
      return false;
    });
    return {
      casing: { color: '#1e3a8a', weight: casing, opacity: 0.9 },
      core:   { color: '#60a5fa', weight: core,   opacity: 0.9 }
    };
  };
})(KN);
