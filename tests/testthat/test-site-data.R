# The page's data layer (R3-R5, R20): parsing the extracts, working out which files a
# page needs, the plain error message and the loader. The logic is in site/data.js,
# plain functions with no DOM, run here in R's V8 and fed the extracts the real
# writer produces, so the R writer and the JS reader cannot drift apart.

# CI must run these; a machine without V8 may skip them.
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
json <- function(f) paste(readLines(file.path(out_dir, f), warn = FALSE), collapse = "")

ct <- V8::v8()
ct$source(test_path("../../site/data.js"))
ct$assign("META_TXT", json("meta.json"))
ct$assign("STREAM_TXT", json("streamgages.json"))
ct$assign("GW_TXT", json("groundwater.json"))

# Run `expr` in V8; returns the value, or the thrown error as list(error_kind, error_message).
js <- function(expr) {
  ct$assign("EXPR", expr)
  ct$eval("(function(){ try { return JSON.stringify({ok: eval(EXPR)}); } catch (e) { return JSON.stringify({err: String(e.message || e), kind: e.kind || null}); } })()") |>
    jsonlite::fromJSON(simplifyVector = FALSE)
}
ok <- function(expr) { r <- js(expr); if (!is.null(r$err)) stop(r$err); r$ok }

# ---- which panels, which files ------------------------------------------------

test_that("a page's panels are read from its attribute, and unknown or empty ones are refused", {
  expect_equal(unlist(ok("KN.parsePanels('map streamgages')")), c("map", "streamgages"))
  expect_equal(unlist(ok("KN.parsePanels('  map   groundwater ')")), c("map", "groundwater"))
  expect_false(is.null(js("KN.parsePanels('map nonsense')")$err))
  expect_false(is.null(js("KN.parsePanels('')")$err))
  expect_false(is.null(js("KN.parsePanels(null)")$err))
})

test_that("each page requests the metadata plus only the extracts its plots need", {
  expect_equal(unlist(ok("KN.filesNeeded(['map','streamgages'])")), c("meta.json", "streamgages.json"))
  expect_equal(unlist(ok("KN.filesNeeded(['map','groundwater'])")), c("meta.json", "groundwater.json"))
  expect_equal(unlist(ok("KN.filesNeeded(['map','streamgages','groundwater'])")),
               c("meta.json", "streamgages.json", "groundwater.json"))
})

# ---- the extracts as written by pipeline/extracts.R ---------------------------

test_that("the real metadata parses: 13 locations, both plots' windows, datum and units", {
  m <- ok("KN.parseMeta(JSON.parse(META_TXT))")
  expect_length(m$locations, 13)
  codes <- vapply(m$locations, function(l) l$code, "")
  expect_true(all(c("MC-01", "MC-03", "PZ-A1", "PZ-C3") %in% codes))
  expect_true(all(vapply(m$locations, function(l) grepl("^#", l$color), TRUE)))
  expect_named(m$streamgages$windows$presets, c("1d", "7d", "30d", "12m", "all"), ignore.order = TRUE)
  expect_named(m$groundwater$windows$presets, c("1d", "7d", "30d", "12m", "all"), ignore.order = TRUE)
  expect_gte(length(m$groundwater$windows$water_years), 1)
  expect_equal(m$datum$rumsey_offset_ft, 1320.74)
  expect_equal(m$timezone, "America/Los_Angeles")
})

test_that("metadata missing something a page needs is refused as a format error", {
  r <- js("(function(){ var m = JSON.parse(META_TXT); delete m.groundwater; return KN.parseMeta(m); })()")
  expect_equal(r$kind, "format")
  r <- js("(function(){ var m = JSON.parse(META_TXT); m.locations = []; return KN.parseMeta(m); })()")
  expect_equal(r$kind, "format")
  r <- js("KN.parseMeta(null)")
  expect_equal(r$kind, "format")
  r <- js("(function(){ var m = JSON.parse(META_TXT); delete m.groundwater.windows.water_years; return KN.parseMeta(m); })()")
  expect_equal(r$kind, "format")
  r <- js("(function(){ var m = JSON.parse(META_TXT); m.streamgages.windows.water_years = [{wy: 'x'}]; return KN.parseMeta(m); })()")
  expect_equal(r$kind, "format")
})

test_that("the real extracts parse, keeping gaps as nulls", {
  s <- ok("(function(){ var x = KN.parseExtract(JSON.parse(STREAM_TXT)); return {n: x.t.length, codes: Object.keys(x.series), ragged: Object.keys(x.series).some(function(k){return x.series[k].length !== x.t.length;})}; })()")
  expect_gt(s$n, 100)
  expect_setequal(unlist(s$codes), c("MC-01", "MC-02", "MC-03"))
  expect_false(s$ragged)
  g <- ok("(function(){ var x = KN.parseExtract(JSON.parse(GW_TXT)); return Object.keys(x.series); })()")
  expect_true(all(c("PZ-A1", "PZ-C3", "lake_level") %in% unlist(g)))
  # a null stays a null, a number stays a number
  expect_true(ok("KN.parseExtract({t:[1,2,3], series:{a:[1,null,3]}}).series.a[1] === null"))
})

test_that("a malformed extract is refused rather than half drawn", {
  bad <- c(
    "KN.parseExtract({t:[1,2,3], series:{a:[1,2]}})",        # ragged
    "KN.parseExtract({t:[3,2,1], series:{a:[1,2,3]}})",      # not increasing
    "KN.parseExtract({t:[], series:{a:[]}})",                # empty
    "KN.parseExtract({t:[1,2], series:{}})",                 # no series
    "KN.parseExtract({t:[1,2], series:{a:[1,'x']}})",        # a string value
    "KN.parseExtract({t:[1,'b'], series:{a:[1,2]}})",        # a string time
    "KN.parseExtract({series:{a:[1,2]}})",                   # no times
    "KN.parseExtract('<html>not json</html>')"               # not an object
  )
  for (e in bad) expect_equal(js(e)$kind, "format", info = e)
})

# ---- the error message (R20) -------------------------------------------------

test_that("the error message is short, plain and never shows internals", {
  for (e in c("new KN.DataError('network', 'HTTP 404 for data/meta.json')",
              "new KN.DataError('format', 'series length mismatch')",
              "new TypeError('x is undefined')",
              "'a string'", "null")) {
    msg <- ok(sprintf("KN.errorMessage(%s)", e))
    expect_type(msg, "character")
    expect_gt(nchar(msg), 20)
    expect_lt(nchar(msg), 140)
    expect_false(grepl("http|\\.json|undefined|TypeError|Error:|null|404", msg, ignore.case = TRUE), info = e)
  }
})

# ---- the loader (callbacks, so it can be tested without a browser) -----------

test_that("the loader hands back parsed data once everything arrived", {
  r <- ok("(function(){
    var out = null, calls = 0;
    var fake = function(file, cb) {
      var txt = {'meta.json': META_TXT, 'streamgages.json': STREAM_TXT}[file];
      cb(null, JSON.parse(txt));
    };
    KN.loadData(['meta.json','streamgages.json'], fake, function(err, data){ calls++; out = {err: err && err.kind, keys: data && Object.keys(data), locs: data && data.meta.locations.length}; });
    out.calls = calls; return out; })()")
  expect_null(r$err)
  expect_equal(r$calls, 1)
  expect_setequal(unlist(r$keys), c("meta", "streamgages"))
  expect_equal(r$locs, 13)
})

test_that("a failed or malformed fetch gives one error, once, and no data", {
  net <- ok("(function(){
    var calls = 0, out = null;
    var fake = function(file, cb) { cb(file === 'meta.json' ? null : new KN.DataError('network', 'HTTP 404'), file === 'meta.json' ? JSON.parse(META_TXT) : null); };
    KN.loadData(['meta.json','streamgages.json','groundwater.json'], fake, function(err, data){ calls++; out = {kind: err.kind, hasData: data !== undefined && data !== null}; });
    out.calls = calls; return out; })()")
  expect_equal(net$kind, "network"); expect_equal(net$calls, 1); expect_false(net$hasData)
  fmt <- ok("(function(){
    var calls = 0, out = null;
    var fake = function(file, cb) { cb(null, file === 'meta.json' ? {nonsense: true} : JSON.parse(STREAM_TXT)); };
    KN.loadData(['meta.json','streamgages.json'], fake, function(err, data){ calls++; out = {kind: err.kind}; });
    out.calls = calls; return out; })()")
  expect_equal(fmt$kind, "format"); expect_equal(fmt$calls, 1)
})
