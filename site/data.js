// The page's data layer: which files a page needs, parsing and checking them, the
// plain-language error message, and the loader. Plain functions with no DOM, so
// tests/testthat/test-site-data.R can run them in R's V8 against the extracts the R
// writer (pipeline/extracts.R) really produces. app.js does the DOM and the fetching.
//
// Extract format (see pipeline/extracts.R): {"t": [epoch seconds...], "series":
// {"MC-01": [...]}} with `null` for a gap; meta.json holds labels, colours, units,
// datum, data-through dates and window bounds.

var KN = (function () {
  'use strict';

  var PANELS = ['map', 'streamgages', 'groundwater'];
  var PRESETS = ['1d', '7d', '30d', '12m', 'all'];

  // kind: 'network' (a file would not load) or 'format' (it loaded but is not what
  // the page expects). Only the kind and a short note are kept, never shown to people.
  function DataError(kind, message) {
    this.name = 'DataError';
    this.kind = kind;
    this.message = message || kind;
  }
  DataError.prototype = Object.create(Error.prototype);
  DataError.prototype.constructor = DataError;

  function bad(message) { return new DataError('format', message); }

  // The panels a page declares in its data-panels attribute.
  function parsePanels(text) {
    if (typeof text !== 'string' || !text.trim()) throw bad('no panels declared');
    var out = [];
    text.trim().split(/\s+/).forEach(function (p) {
      if (PANELS.indexOf(p) < 0) throw bad('unknown panel ' + p);
      if (out.indexOf(p) < 0) out.push(p);
    });
    return out;
  }

  // The metadata always, plus only the extracts the page's plots use.
  function filesNeeded(panels) {
    var files = ['meta.json'];
    if (panels.indexOf('streamgages') >= 0) files.push('streamgages.json');
    if (panels.indexOf('groundwater') >= 0) files.push('groundwater.json');
    return files;
  }

  function isObject(x) { return x !== null && typeof x === 'object' && !Array.isArray(x); }
  function isString(x) { return typeof x === 'string' && x.length > 0; }
  function isNumber(x) { return typeof x === 'number' && isFinite(x); }

  function checkWindows(w, what) {
    if (!isObject(w) || !isString(w.end) || !isString(w.default_start) || !isObject(w.presets)) {
      throw bad(what + ' windows missing');
    }
    PRESETS.forEach(function (k) {
      if (!isString(w.presets[k])) throw bad(what + ' preset ' + k + ' missing');
    });
    if (!Array.isArray(w.water_years) || w.water_years.length === 0) throw bad(what + ' water years missing');
    w.water_years.forEach(function (y) {
      if (!isObject(y) || !isNumber(y.wy) || !isString(y.start) || !isString(y.end)) {
        throw bad(what + ' water year incomplete');
      }
    });
  }

  function parseMeta(m) {
    if (!isObject(m)) throw bad('metadata is not an object');
    ['generated_at', 'timezone', 'display_start'].forEach(function (k) {
      if (!isString(m[k])) throw bad('metadata ' + k + ' missing');
    });
    if (!isObject(m.units) || !isObject(m.datum) || !isNumber(m.datum.rumsey_offset_ft)) {
      throw bad('metadata units or datum missing');
    }
    if (!Array.isArray(m.locations) || m.locations.length === 0) throw bad('no locations');
    m.locations.forEach(function (l) {
      if (!isObject(l) || !isString(l.code) || !isString(l.label) || !isString(l.category) || !isString(l.color)) {
        throw bad('a location is incomplete');
      }
    });
    ['streamgages', 'groundwater'].forEach(function (k) {
      if (!isObject(m[k]) || !isString(m[k].data_through)) throw bad('metadata ' + k + ' missing');
      checkWindows(m[k].windows, k);
    });
    return m;
  }

  // Times strictly increasing; every series the same length as the times; values are
  // numbers or null (a gap). Anything else is refused rather than half drawn.
  function parseExtract(x) {
    if (!isObject(x) || !Array.isArray(x.t) || !isObject(x.series)) throw bad('extract is not {t, series}');
    var t = x.t, n = t.length;
    if (n === 0) throw bad('extract is empty');
    for (var i = 0; i < n; i++) {
      if (!isNumber(t[i])) throw bad('a time is not a number');
      if (i > 0 && t[i] <= t[i - 1]) throw bad('times are not increasing');
    }
    var codes = Object.keys(x.series);
    if (codes.length === 0) throw bad('extract has no series');
    codes.forEach(function (code) {
      var v = x.series[code];
      if (!Array.isArray(v) || v.length !== n) throw bad('series ' + code + ' has the wrong length');
      for (var j = 0; j < n; j++) {
        if (v[j] !== null && !isNumber(v[j])) throw bad('series ' + code + ' has a value that is not a number');
      }
    });
    return x;
  }

  // The one thing a visitor sees when data cannot be shown (R20): short and plain,
  // no file names, status codes or technical words.
  function errorMessage(err) {
    if (err && err.kind === 'network') {
      return 'The latest data could not be loaded right now. Please try again in a little while.';
    }
    if (err && err.kind === 'format') {
      return 'The data looks incomplete right now, so the charts are hidden. Please try again later.';
    }
    return 'Something went wrong showing the data. Please try again in a little while.';
  }

  // The map's layers: the page declares which location layers it shows in its
  // data-map-layers attribute. The boundary and the stream lines are on every map.
  var LAYER_NAMES = ['gages', 'piezometers'];

  function parseLayers(text) {
    if (typeof text !== 'string' || !text.trim()) throw bad('no map layers declared');
    var out = [];
    text.trim().split(/\s+/).forEach(function (l) {
      if (LAYER_NAMES.indexOf(l) < 0) throw bad('unknown map layer ' + l);
      if (out.indexOf(l) < 0) out.push(l);
    });
    return out;
  }

  function geoFilesNeeded(layers) {
    return ['boundary.geojson', 'streams.geojson'].concat(layers.map(function (l) { return l + '.geojson'; }));
  }

  function parseGeo(x) {
    if (!isObject(x) || x.type !== 'FeatureCollection' || !Array.isArray(x.features) || x.features.length === 0) {
      throw bad('not a GeoJSON feature collection');
    }
    x.features.forEach(function (f) {
      if (!isObject(f) || !isObject(f.geometry) || !isString(f.geometry.type) || !Array.isArray(f.geometry.coordinates)) {
        throw bad('a GeoJSON feature has no geometry');
      }
    });
    return x;
  }

  // Fetch every file with `fetchJson(file, callback(err, json))`, parse each with
  // parse(key, json), and call done(err) once on the first failure or
  // done(null, {key: parsed}) when all have arrived. Callbacks (not promises) keep it
  // testable outside a browser.
  function loadFiles(files, fetchJson, parse, done) {
    var results = {}, pending = files.length, finished = false;
    function finish(err, data) {
      if (finished) return;
      finished = true;
      if (err) done(err); else done(null, data);
    }
    files.forEach(function (file) {
      fetchJson(file, function (err, json) {
        if (finished) return;
        if (err) { finish(err instanceof DataError ? err : new DataError('network', String(err && err.message || err))); return; }
        var key = file.replace(/\.(geo)?json$/, '');
        try {
          results[key] = parse(key, json);
        } catch (e) {
          finish(e instanceof DataError ? e : bad(String(e && e.message || e)));
          return;
        }
        pending -= 1;
        if (pending === 0) finish(null, results);
      });
    });
  }

  // The extracts: done(null, {meta, streamgages, groundwater}) (only those requested).
  function loadData(files, fetchJson, done) {
    loadFiles(files, fetchJson, function (key, json) {
      return key === 'meta' ? parseMeta(json) : parseExtract(json);
    }, done);
  }

  // The map layers: done(null, {boundary, streams, gages, piezometers}) (only those requested).
  function loadGeo(files, fetchJson, done) {
    loadFiles(files, fetchJson, function (key, json) { return parseGeo(json); }, done);
  }

  // Browser only: a fetchJson for the loaders. Generated extracts are under dataPath,
  // the committed GeoJSON layers under geoPath. Anything that goes wrong is a DataError.
  function makeFetchJson(dataPath, geoPath) {
    return function (file, callback) {
      var url = (/\.geojson$/.test(file) ? geoPath : dataPath) + file;
      fetch(url).then(function (resp) {
        if (!resp.ok) throw new DataError('network', 'HTTP ' + resp.status + ' for ' + file);
        return resp.json().catch(function () { throw new DataError('format', file + ' is not JSON'); });
      }).then(function (json) {
        callback(null, json);
      }, function (err) {
        callback(err instanceof DataError ? err : new DataError('network', String(err && err.message || err)));
      });
    };
  }

  return {
    parseLayers: parseLayers,
    geoFilesNeeded: geoFilesNeeded,
    parseGeo: parseGeo,
    loadGeo: loadGeo,
    makeFetchJson: makeFetchJson,
    DataError: DataError,
    parsePanels: parsePanels,
    filesNeeded: filesNeeded,
    parseMeta: parseMeta,
    parseExtract: parseExtract,
    errorMessage: errorMessage,
    loadData: loadData
  };
})();
