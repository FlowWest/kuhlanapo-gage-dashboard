# The page's map (R2, R15, R16): the GeoJSON layers moved into site/geo/ as the
# single source, which markers each page shows, how they are styled and framed.
# The pure logic is in site/mapdata.js (run here in R's V8, fed the real metadata
# from pipeline/extracts.R and the real GeoJSON); the Leaflet drawing in site/map.js
# was checked in headless Chrome.

if (!nzchar(Sys.getenv("CI"))) skip_if_not_installed("V8")

suppressMessages({
  library(dplyr); library(tidyr); library(lubridate); library(janitor)
})
source(test_path("../../global.R"), local = FALSE)
source(test_path("../../pipeline/clean.R"), local = FALSE)
source(test_path("../../pipeline/extracts.R"), local = FALSE)

geo_dir <- test_path("../../site/geo")
geo_txt <- function(f) paste(readLines(file.path(geo_dir, f), warn = FALSE), collapse = "")
geo_json <- function(f) jsonlite::fromJSON(file.path(geo_dir, f), simplifyVector = FALSE)

fx <- function(f) readRDS(test_path("fixtures", f))
cleaned <- build_cleaned(prep_hydrovu(fx("raw_gage_slice.rds")), fx("lake_level_slice.rds"))
out_dir <- withr::local_tempdir()
invisible(write_extracts(cleaned, out_dir, generated_at = as.POSIXct("2026-07-26 08:10", tz = "America/Los_Angeles")))

ct <- V8::v8()
ct$source(test_path("../../site/data.js"))
ct$source(test_path("../../site/mapdata.js"))
ct$assign("META_TXT", paste(readLines(file.path(out_dir, "meta.json"), warn = FALSE), collapse = ""))
for (f in c("boundary", "streams", "gages", "piezometers")) ct$assign(toupper(f), geo_txt(paste0(f, ".geojson")))

js <- function(expr) {
  ct$assign("EXPR", expr)
  ct$eval("(function(){ try { return JSON.stringify({ok: eval(EXPR)}); } catch (e) { return JSON.stringify({err: String(e.message || e), kind: e.kind || null}); } })()") |>
    jsonlite::fromJSON(simplifyVector = FALSE)
}
ok <- function(expr) { r <- js(expr); if (!is.null(r$err)) stop(r$err); r$ok }

gage_codes  <- c("MC-01", "MC-02", "MC-03")
piezo_codes <- c("PZ-A1", "PZ-A2", "PZ-A3", "PZ-B1", "PZ-B2", "PZ-B3", "PZ-B4", "PZ-C1", "PZ-C2", "PZ-C3")

# ---- the layers in site/geo/ ---------------------------------------------------

test_that("the four layers are valid GeoJSON feature collections", {
  for (f in c("boundary", "streams", "gages", "piezometers")) {
    g <- geo_json(paste0(f, ".geojson"))
    expect_equal(g$type, "FeatureCollection", info = f)
    expect_true(length(g$features) > 0, info = f)
  }
  expect_equal(geo_json("boundary.geojson")$features[[1]]$geometry$type, "Polygon")
})

test_that("gages and piezometers carry the project's short codes, matching the site table", {
  codes <- function(f) vapply(geo_json(f)$features, function(x) x$properties$code, "")
  expect_setequal(codes("gages.geojson"), gage_codes)
  expect_setequal(codes("piezometers.geojson"), piezo_codes)
  expect_true(all(c(gage_codes, piezo_codes) %in% as.character(sites$code)))
})

test_that("the points are on the preserve, near Clear Lake's south shore", {
  for (f in c("gages.geojson", "piezometers.geojson")) {
    for (ft in geo_json(f)$features) {
      xy <- unlist(ft$geometry$coordinates)
      expect_true(xy[1] > -122.93 && xy[1] < -122.89, info = ft$properties$code)
      expect_true(xy[2] > 39.01 && xy[2] < 39.03, info = ft$properties$code)
    }
  }
})

test_that("the streams include the mainstem, West Branch, Secondary Channel and canal", {
  nm <- vapply(geo_json("streams.geojson")$features, function(x) x$properties$name, "")
  expect_true(all(c("Manning Creek Mainstem", "Manning Creek West Branch", "Secondary Channel", "Dredged Canal") %in% nm))
})

test_that("the layers are small (they ship to every visitor)", {
  size <- sum(file.size(list.files(geo_dir, pattern = "\\.geojson$", full.names = TRUE)))
  expect_lt(size, 60 * 1024)
})

# ---- which layers a page shows --------------------------------------------------

test_that("a page's map layers are read from its attribute and refused if unknown", {
  expect_equal(unlist(ok("KN.parseLayers('gages piezometers')")), c("gages", "piezometers"))
  expect_equal(unlist(ok("KN.parseLayers(' gages ')")), "gages")
  expect_false(is.null(js("KN.parseLayers('streams')")$err))
  expect_false(is.null(js("KN.parseLayers('')")$err))
  expect_false(is.null(js("KN.parseLayers(null)")$err))
})

test_that("every map loads the boundary and the stream lines plus only its own locations", {
  expect_equal(unlist(ok("KN.geoFilesNeeded(['gages'])")), c("boundary.geojson", "streams.geojson", "gages.geojson"))
  expect_equal(unlist(ok("KN.geoFilesNeeded(['piezometers'])")), c("boundary.geojson", "streams.geojson", "piezometers.geojson"))
  expect_equal(unlist(ok("KN.geoFilesNeeded(['gages','piezometers'])")),
               c("boundary.geojson", "streams.geojson", "gages.geojson", "piezometers.geojson"))
})

# ---- markers ------------------------------------------------------------------------

markers <- function(layers) {
  ok(sprintf("(function(){ var meta = KN.parseMeta(JSON.parse(META_TXT));
    var geo = {gages: KN.parseGeo(JSON.parse(GAGES)), piezometers: KN.parseGeo(JSON.parse(PIEZOMETERS))};
    return KN.markerSpecs(meta, geo, %s); })()", jsonlite::toJSON(layers)))
}

test_that("the stage map has the 3 gages, the piezometer map the 10 piezometers, the combined map all 13", {
  g <- markers("gages"); p <- markers("piezometers"); both <- markers(c("gages", "piezometers"))
  expect_setequal(vapply(g, function(m) m$code, ""), gage_codes)
  expect_setequal(vapply(p, function(m) m$code, ""), piezo_codes)
  expect_length(both, 13)
})

test_that("each marker carries its code as its label, the standard colour, and a shape by kind (R15, R16)", {
  both <- markers(c("gages", "piezometers"))
  colors <- c(site_colors, piezo_colors)
  for (m in both) {
    expect_equal(m$label, m$code)
    expect_equal(tolower(m$color), tolower(unname(colors[m$code])), info = m$code)
    expect_true(is.numeric(m$lat) && is.numeric(m$lon), info = m$code)
  }
  shape <- function(cat) unique(vapply(Filter(function(m) m$category == cat, both), function(m) m$shape, ""))
  expect_length(shape("Stage Gage"), 1)
  expect_length(shape("Piezometer"), 1)
  expect_false(identical(shape("Stage Gage"), shape("Piezometer")))
})

test_that("a point with no matching metadata, or a location with no point, is refused", {
  r <- js("(function(){ var meta = KN.parseMeta(JSON.parse(META_TXT)); var g = KN.parseGeo(JSON.parse(GAGES));
    g.features[0].properties.code = 'MC-99'; return KN.markerSpecs(meta, {gages: g}, ['gages']); })()")
  expect_equal(r$kind, "format")
  r <- js("(function(){ var meta = KN.parseMeta(JSON.parse(META_TXT)); var g = KN.parseGeo(JSON.parse(GAGES));
    g.features.pop(); return KN.markerSpecs(meta, {gages: g}, ['gages']); })()")
  expect_equal(r$kind, "format")
})

test_that("malformed GeoJSON is refused", {
  for (e in c("KN.parseGeo({type:'Feature'})", "KN.parseGeo({type:'FeatureCollection', features: []})",
              "KN.parseGeo('nope')", "KN.parseGeo(null)")) {
    expect_equal(js(e)$kind, "format", info = e)
  }
})

# ---- framing and styling ------------------------------------------------------------

test_that("each map is framed on its own markers, with room around them (the preserve is 2 km long, the gages 0.4 km)", {
  frame <- function(layers) {
    ok(sprintf("(function(){ var meta = KN.parseMeta(JSON.parse(META_TXT));
      var geo = {gages: KN.parseGeo(JSON.parse(GAGES)), piezometers: KN.parseGeo(JSON.parse(PIEZOMETERS))};
      var specs = KN.markerSpecs(meta, geo, %s);
      return {bounds: KN.mapBounds(specs), specs: specs}; })()", jsonlite::toJSON(layers)))
  }
  span <- function(b) c(lat = b$bounds[[2]][[1]] - b$bounds[[1]][[1]], lon = b$bounds[[2]][[2]] - b$bounds[[1]][[2]])
  for (layers in list("gages", "piezometers", c("gages", "piezometers"))) {
    b <- frame(layers)
    sw <- unlist(b$bounds[[1]]); ne <- unlist(b$bounds[[2]])   # [lat, lon]
    expect_true(sw[1] < ne[1] && sw[2] < ne[2])
    lats <- vapply(b$specs, function(m) m$lat, 0); lons <- vapply(b$specs, function(m) m$lon, 0)
    expect_true(all(lats > sw[1] & lats < ne[1] & lons > sw[2] & lons < ne[2]), info = paste(layers, collapse = " "))
    # padded: strictly more than the markers' own extent
    expect_gt(ne[1] - sw[1], diff(range(lats)))
    expect_gt(ne[2] - sw[2], diff(range(lons)))
  }
  # the stage map is tighter than the piezometer map, which is tighter than the preserve (0.018 degrees N-S)
  expect_lt(span(frame("gages"))[["lat"]], span(frame("piezometers"))[["lat"]])
  expect_lt(span(frame("piezometers"))[["lat"]], 0.018)
  # one marker alone still gets a sensible window
  one <- ok("KN.mapBounds([{lat: 39.02, lon: -122.9}])")
  expect_gt(one[[2]][[1]] - one[[1]][[1]], 0.001)
})

test_that("streams are drawn as a dark casing under a lighter core, heavier for the main channels", {
  s <- function(name) ok(sprintf("KN.streamStyle(%s)", jsonlite::toJSON(name, auto_unbox = TRUE)))
  main <- s("Manning Creek Mainstem"); sec <- s("Secondary Channel"); other <- s("Something Else")
  for (x in list(main, sec, other)) {
    expect_gt(x$casing$weight, x$core$weight)
    expect_gt(x$core$weight, 0)
    expect_false(identical(x$casing$color, x$core$color))
  }
  expect_gt(main$casing$weight, sec$casing$weight)
  expect_gt(sec$casing$weight, other$casing$weight)
})

# ---- the loader for the static layers ---------------------------------------------------

test_that("the layers load through the same loader, once, with one error on a bad file", {
  r <- ok("(function(){ var calls = 0, out = null;
    var fake = function(file, cb) { var t = {'boundary.geojson': BOUNDARY, 'streams.geojson': STREAMS, 'gages.geojson': GAGES}[file]; cb(null, JSON.parse(t)); };
    KN.loadGeo(['boundary.geojson','streams.geojson','gages.geojson'], fake, function(err, data){ calls++; out = {err: err && err.kind, keys: data && Object.keys(data)}; });
    out.calls = calls; return out; })()")
  expect_null(r$err); expect_equal(r$calls, 1)
  expect_setequal(unlist(r$keys), c("boundary", "streams", "gages"))
  bad <- ok("(function(){ var calls = 0, out = null;
    var fake = function(file, cb) { cb(null, file === 'streams.geojson' ? {type: 'nope'} : JSON.parse(BOUNDARY)); };
    KN.loadGeo(['boundary.geojson','streams.geojson'], fake, function(err, data){ calls++; out = {kind: err.kind}; });
    out.calls = calls; return out; })()")
  expect_equal(bad$kind, "format"); expect_equal(bad$calls, 1)
})
