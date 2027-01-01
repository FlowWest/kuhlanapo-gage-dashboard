# Map-plot linking, end-of-line labels and the transect filter (R14-R16, spec "Public
# view: linking and labels"): the pure logic in site/linking.js (the shared highlighted
# location, the transect filter, which lines stay visible, label nudging), run here in
# R's V8 against the real metadata, extracts and map layers. The Leaflet and uPlot
# wiring in map.js and plots.js was checked in headless Chrome.

if (!nzchar(Sys.getenv("CI"))) skip_if_not_installed("V8")

suppressMessages({
  library(dplyr); library(tidyr); library(lubridate); library(janitor)
})
source(test_path("../../global.R"), local = FALSE)
source(test_path("../../pipeline/clean.R"), local = FALSE)
source(test_path("../../pipeline/extracts.R"), local = FALSE)

fx <- function(f) readRDS(test_path("fixtures", f))
cleaned <- build_cleaned(prep_hydrovu(fx("raw_gage_slice.rds")), fx("lake_level_slice.rds"))
out_dir <- withr::local_tempdir()
invisible(write_extracts(cleaned, out_dir, generated_at = as.POSIXct("2026-07-26 08:10", tz = "America/Los_Angeles")))
txt <- function(f) paste(readLines(file.path(out_dir, f), warn = FALSE), collapse = "")
geo_txt <- function(f) paste(readLines(test_path("../../site/geo", f), warn = FALSE), collapse = "")

ct <- V8::v8()
ct$source(test_path("../../site/data.js"))
ct$source(test_path("../../site/mapdata.js"))
ct$source(test_path("../../site/plotdata.js"))
ct$source(test_path("../../site/linking.js"))
ct$assign("META_TXT", txt("meta.json"))
ct$assign("STREAM_TXT", txt("streamgages.json"))
ct$assign("GW_TXT", txt("groundwater.json"))
ct$assign("PZ_TXT", geo_txt("piezometers.geojson"))
ct$assign("MC_TXT", geo_txt("gages.geojson"))
ct$eval("
var META = KN.parseMeta(JSON.parse(META_TXT));
var STREAM = KN.parseExtract(JSON.parse(STREAM_TXT));
var GW = KN.parseExtract(JSON.parse(GW_TXT));
var GEO = { piezometers: JSON.parse(PZ_TXT), gages: JSON.parse(MC_TXT) };
var GWSPEC = KN.plotSpec(META, GW, 'groundwater');
var STSPEC = KN.plotSpec(META, STREAM, 'streamgages');
")

js <- function(expr) {
  ct$assign("EXPR", expr)
  ct$eval("(function(){ try { return JSON.stringify({ok: eval(EXPR)}); } catch (e) { return JSON.stringify({err: String(e.message || e), kind: e.kind || null}); } })()") |>
    jsonlite::fromJSON(simplifyVector = FALSE)
}
ok <- function(expr) { r <- js(expr); if (!is.null(r$err)) stop(r$err); r$ok }

piezo_codes <- c("PZ-A1", "PZ-A2", "PZ-A3", "PZ-B1", "PZ-B2", "PZ-B3", "PZ-B4", "PZ-C1", "PZ-C2", "PZ-C3")
chr <- function(x) unlist(x)

# ---- the shared highlighted location (R14) -------------------------------------

test_that("one highlighted location at a time: set, replace, clear, and only changes are announced", {
  r <- ok("(function () {
    var h = KN.createHighlight(), seen = [];
    h.subscribe(function (c) { seen.push(c); });
    var start = h.get();
    h.set('PZ-A1'); h.set('PZ-A1');               // the same again is not a change
    h.set('MC-02');
    h.clear(); h.clear();                          // clearing twice announces once
    return { start: start, end: h.get(), seen: seen };
  })()")
  expect_null(r$start)
  expect_null(r$end)
  expect_equal(length(r$seen), 3)
  expect_equal(r$seen[[1]], "PZ-A1")
  expect_equal(r$seen[[2]], "MC-02")
  expect_null(r$seen[[3]])
})

test_that("a subscriber can stop listening", {
  n <- ok("(function () {
    var h = KN.createHighlight(), n = 0;
    var off = h.subscribe(function () { n++; });
    h.set('PZ-A1'); off(); h.set('PZ-B1');
    return n;
  })()")
  expect_equal(n, 1)
})

test_that("highlighting dims every other location and leaves all as they are when nothing is highlighted", {
  expect_equal(ok("KN.highlightState(null, 'PZ-A1')"), "normal")
  expect_equal(ok("KN.highlightState('PZ-A1', 'PZ-A1')"), "highlight")
  expect_equal(ok("KN.highlightState('PZ-A1', 'PZ-B2')"), "dim")
  expect_equal(ok("KN.highlightState('lake_level', 'PZ-B2')"), "dim")
})

# ---- transects (spec: linking and labels) ---------------------------------------

test_that("the transects are A, B and C, each with its piezometers in order along the line; C also takes in PZ-B2", {
  expect_equal(chr(ok("KN.transectIds(META)")), c("A", "B", "C"))
  expect_equal(chr(ok("KN.transectCodes(META, 'A')")), c("PZ-A1", "PZ-A2", "PZ-A3"))
  expect_equal(chr(ok("KN.transectCodes(META, 'B')")), c("PZ-B1", "PZ-B2", "PZ-B3", "PZ-B4"))
  # transect C runs west to east across the site and ends at PZ-B2, which is on transect B as well
  expect_equal(chr(ok("KN.transectCodes(META, 'C')")), c("PZ-C3", "PZ-C2", "PZ-C1", "PZ-B2"))
  expect_length(ok("KN.transectCodes(META, 'Z')"), 0)
  expect_equal(chr(ok("KN.transectsOf('PZ-B3')")), "B")
  expect_equal(chr(ok("KN.transectsOf('PZ-B2')")), c("B", "C"))        # on two transects
  expect_equal(chr(ok("KN.transectsOf('PZ-C1')")), "C")
  expect_length(ok("KN.transectsOf('MC-01')"), 0)
  expect_length(ok("KN.transectsOf('lake_level')"), 0)
})

test_that("each transect is a line through its piezometers, from the map's own marker positions", {
  lines <- ok("KN.transectLines(KN.markerSpecs(META, GEO, ['piezometers']))")
  expect_equal(vapply(lines, function(l) l$id, ""), c("A", "B", "C"))
  expect_equal(vapply(lines, function(l) l$label, ""), c("Transect A", "Transect B", "Transect C"))
  expect_equal(lapply(lines, function(l) chr(l$codes)),
               list(c("PZ-A1", "PZ-A2", "PZ-A3"), c("PZ-B1", "PZ-B2", "PZ-B3", "PZ-B4"), c("PZ-C3", "PZ-C2", "PZ-C1", "PZ-B2")))
  # the label sits at the end of the line away from the other transects: the south end of A and B, the west end of C
  expect_equal(vapply(lines, function(l) as.integer(l$anchor), 0L), c(2L, 3L, 0L))
  pz <- jsonlite::fromJSON(geo_txt("piezometers.geojson"), simplifyVector = FALSE)$features
  pos <- setNames(lapply(pz, function(f) rev(unlist(f$geometry$coordinates))), vapply(pz, function(f) f$properties$code, ""))
  for (l in lines) {
    expect_length(l$points, length(l$codes))
    for (i in seq_along(l$codes)) expect_equal(unlist(l$points[[i]]), pos[[l$codes[[i]]]], info = l$codes[[i]])   # [lat, lon]
  }
})

test_that("the gages map has no transect lines, and a single piezometer makes no line", {
  expect_length(ok("KN.transectLines(KN.markerSpecs(META, GEO, ['gages']))"), 0)
  expect_length(ok("KN.transectLines(KN.markerSpecs(META, GEO, ['piezometers']).filter(function (s) { return s.code !== 'PZ-A2' && s.code !== 'PZ-A3'; }))"), 2)
})

test_that("the transect filter holds one choice, choosing it again clears it, and All clears it", {
  r <- ok("(function () {
    var f = KN.createTransectFilter(), seen = [];
    f.subscribe(function (id) { seen.push(id); });
    var a = f.get();
    f.toggle('B'); var b = f.get();
    f.toggle('B'); var c = f.get();        // again: back to all
    f.toggle('A'); f.toggle('C');          // choosing another switches
    var d = f.get();
    f.set(null); var e = f.get();          // the All button
    return { a: a, b: b, c: c, d: d, e: e, seen: seen };
  })()")
  expect_null(r$a)
  expect_equal(r$b, "B")
  expect_null(r$c)
  expect_equal(r$d, "C")
  expect_null(r$e)
  expect_equal(length(r$seen), 5)          # B, none, A, C, none: a repeat is not announced
})

test_that("a transect filter refuses an id the record does not have", {
  expect_false(is.null(js("KN.createTransectFilter(KN.transectIds(META)).set('Z')")$err))
})

test_that("a transect shows only its piezometers and the lake band, the stage gages are never filtered", {
  all_gw <- chr(ok("GWSPEC.series.map(function (s) { return s.code; })"))
  expect_setequal(all_gw, c(piezo_codes, "lake_level"))
  expect_setequal(chr(ok("KN.visibleCodes(GWSPEC, null)")), all_gw)
  expect_setequal(chr(ok("KN.visibleCodes(GWSPEC, 'B')")), c("PZ-B1", "PZ-B2", "PZ-B3", "PZ-B4", "lake_level"))
  expect_setequal(chr(ok("KN.visibleCodes(GWSPEC, 'A')")), c("PZ-A1", "PZ-A2", "PZ-A3", "lake_level"))
  expect_setequal(chr(ok("KN.visibleCodes(GWSPEC, 'C')")), c("PZ-C1", "PZ-C2", "PZ-C3", "PZ-B2", "lake_level"))   # PZ-B2 is on both B and C
  expect_setequal(chr(ok("KN.visibleCodes(STSPEC, 'B')")), c("MC-01", "MC-02", "MC-03"))
  expect_setequal(chr(ok("KN.visibleCodes(STSPEC, null)")), c("MC-01", "MC-02", "MC-03"))
})

test_that("the hover box lists only the lines that are shown", {
  rows <- ok("KN.tooltipRows(GWSPEC, GWSPEC.data[0].length - 1, KN.visibleCodes(GWSPEC, 'C'))")
  expect_setequal(vapply(rows, function(r) r$code, ""), c("PZ-C1", "PZ-C2", "PZ-C3", "PZ-B2", "lake_level"))
  every <- ok("KN.tooltipRows(GWSPEC, GWSPEC.data[0].length - 1)")
  expect_length(every, 11)
})

# ---- end-of-line labels (R16) ---------------------------------------------------

test_that("a line's label sits at its last reading inside the window", {
  r <- ok("(function () {
    var w = KN.windowRange(META, 'groundwater', 'default');
    return KN.endReadings(GWSPEC, w.end);
  })()")
  got <- vapply(r, function(x) x$code, "")
  # a line with no reading at all in the fixture (a piezometer that was dry or not yet
  # logged) has no label; every label that is drawn has a number
  expect_true(all(got %in% c(piezo_codes, "lake_level")))
  expect_true("lake_level" %in% got)
  expect_gt(length(got), 1)
  expect_false(any(duplicated(got)))
  for (x in r) expect_true(is.numeric(x$value), info = x$code)
  # a window that ends before anything was logged has nothing to label
  none <- ok("KN.endReadings(GWSPEC, GWSPEC.data[0][0] - 1)")
  expect_length(none, 0)
})

test_that("the last reading skips trailing gaps, and a window end between readings takes the earlier one", {
  r <- ok("(function () {
    var spec = { kind: 'streamgages', data: [[0, 900, 1800, 2700], [1, 2, null, null], [5, null, 7, 8]],
                 series: [{ code: 'A' }, { code: 'B' }] };
    return { whole: KN.endReadings(spec, 2700), mid: KN.endReadings(spec, 1000) };
  })()")
  whole <- setNames(vapply(r$whole, function(x) x$value, 0), vapply(r$whole, function(x) x$code, ""))
  expect_equal(whole[["A"]], 2)
  expect_equal(whole[["B"]], 8)
  mid <- setNames(vapply(r$mid, function(x) x$value, 0), vapply(r$mid, function(x) x$code, ""))
  expect_equal(mid[["A"]], 2)
  expect_equal(mid[["B"]], 5)
})

test_that("nudging separates labels that would overlap, keeps their order, and stays inside the plot", {
  apart <- chr(ok("KN.nudgeLabels([10, 40, 90], 14, 0, 200)"))
  expect_equal(apart, c(10, 40, 90))                                   # already apart: untouched
  crowded <- chr(ok("KN.nudgeLabels([100, 101, 102, 103], 14, 0, 300)"))
  expect_true(all(diff(crowded) >= 14 - 1e-9))
  expect_equal(mean(crowded), mean(c(100, 101, 102, 103)), tolerance = 1e-6)   # centred on where they were
  # input order is kept: the results line up with the inputs
  shuffled <- chr(ok("KN.nudgeLabels([103, 100, 102, 101], 14, 0, 300)"))
  expect_equal(order(shuffled), order(c(103, 100, 102, 101)))
  top <- chr(ok("KN.nudgeLabels([2, 3, 4], 14, 0, 300)"))
  expect_gte(min(top), 0)
  expect_true(all(diff(top) >= 14 - 1e-9))
  bottom <- chr(ok("KN.nudgeLabels([296, 297, 298], 14, 0, 300)"))
  expect_lte(max(bottom), 300)
  expect_true(all(diff(bottom) >= 14 - 1e-9))
})

test_that("nudging leaves labels with no reading alone and cannot fit more than the space allows", {
  r <- ok("KN.nudgeLabels([50, null, 52], 14, 0, 200)")
  expect_null(r[[2]])
  expect_gte(abs(r[[1]] - r[[3]]), 14 - 1e-9)
  cramped <- chr(ok("KN.nudgeLabels([5, 6, 7, 8], 14, 0, 30)"))      # 4 labels need 42 px; only 30 are there
  expect_gte(min(cramped), 0)
  expect_lte(max(cramped), 30)
  expect_equal(ok("KN.nudgeLabels([], 14, 0, 100)") |> length(), 0)
})

test_that("nudging does not change its input", {
  same <- ok("(function () { var a = [100, 101, 102]; KN.nudgeLabels(a, 14, 0, 300); return a; })()")
  expect_equal(chr(same), c(100, 101, 102))
})
