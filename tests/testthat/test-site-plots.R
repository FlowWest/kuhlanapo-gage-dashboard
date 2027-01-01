# The page's two time-series plots (R3-R6, R9, R11-R13): the pure logic in
# site/plotdata.js (time windows and presets, the series each plot draws and how,
# the value axes, hover values), run here in R's V8 against the real metadata and
# extracts written by pipeline/extracts.R. The uPlot drawing in site/plots.js was
# checked in headless Chrome.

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

ct <- V8::v8()
ct$source(test_path("../../site/data.js"))
ct$source(test_path("../../site/plotdata.js"))
ct$assign("META_TXT", txt("meta.json"))
ct$assign("STREAM_TXT", txt("streamgages.json"))
ct$assign("GW_TXT", txt("groundwater.json"))
ct$eval("var META = KN.parseMeta(JSON.parse(META_TXT)); var STREAM = KN.parseExtract(JSON.parse(STREAM_TXT)); var GW = KN.parseExtract(JSON.parse(GW_TXT));")

js <- function(expr) {
  ct$assign("EXPR", expr)
  ct$eval("(function(){ try { return JSON.stringify({ok: eval(EXPR)}); } catch (e) { return JSON.stringify({err: String(e.message || e), kind: e.kind || null}); } })()") |>
    jsonlite::fromJSON(simplifyVector = FALSE)
}
ok <- function(expr) { r <- js(expr); if (!is.null(r$err)) stop(r$err); r$ok }

meta <- jsonlite::fromJSON(txt("meta.json"), simplifyVector = FALSE)
epoch <- function(iso) as.numeric(as.POSIXct(sub("([+-]\\d\\d):(\\d\\d)$", "\\1\\2", iso), format = "%Y-%m-%dT%H:%M:%S%z", tz = "UTC"))
gage_codes  <- c("MC-01", "MC-02", "MC-03")
piezo_codes <- c("PZ-A1", "PZ-A2", "PZ-A3", "PZ-B1", "PZ-B2", "PZ-B3", "PZ-B4", "PZ-C1", "PZ-C2", "PZ-C3")

# ---- time windows (R11-R13) ----------------------------------------------------

test_that("each plot's default window is the one the metadata gives, ending at its own latest reading", {
  for (kind in c("streamgages", "groundwater")) {
    w <- ok(sprintf("KN.windowRange(META, '%s', 'default')", kind))
    expect_equal(w$start, epoch(meta[[kind]]$windows$default_start), info = kind)
    expect_equal(w$end,   epoch(meta[[kind]]$windows$end), info = kind)
    expect_equal(w$end,   epoch(meta[[kind]]$data_through), info = kind)
    expect_lt(w$start, w$end)
  }
})

test_that("the five presets each start where the metadata says and end at that plot's latest reading", {
  for (kind in c("streamgages", "groundwater")) {
    for (key in c("1d", "7d", "30d", "12m", "all")) {
      w <- ok(sprintf("KN.windowRange(META, '%s', '%s')", kind, key))
      expect_equal(w$start, epoch(meta[[kind]]$windows$presets[[key]]), info = paste(kind, key))
      expect_equal(w$end, epoch(meta[[kind]]$data_through), info = paste(kind, key))
    }
  }
  expect_false(is.null(js("KN.windowRange(META, 'streamgages', 'nonsense')")$err))
  expect_false(is.null(js("KN.windowRange(META, 'streamgages', 'wy1999')")$err))   # a year the record does not have
  expect_false(is.null(js("KN.windowRange(META, 'nonsense', 'default')")$err))
})

test_that("each water year is a window with its own start and end", {
  for (kind in c("streamgages", "groundwater")) {
    for (y in meta[[kind]]$windows$water_years) {
      w <- ok(sprintf("KN.windowRange(META, '%s', 'wy%d')", kind, y$wy))
      expect_equal(w$start, epoch(y$start), info = paste(kind, y$wy))
      expect_equal(w$end,   epoch(y$end),   info = paste(kind, y$wy))
      expect_lt(w$start, w$end)
    }
  }
})

# two water years, the first begun before the record and finished, the second still running
wy_meta <- "(function(){ var m = JSON.parse(JSON.stringify(META)); ['streamgages', 'groundwater'].forEach(function (k) {
    m[k].windows.water_years = [
      {wy: 2026, start: '2025-12-05T08:00:00-08:00', end: '2026-10-01T00:00:00-07:00'},
      {wy: 2027, start: '2026-10-01T00:00:00-07:00', end: m[k].windows.end}]; }); return m; })()"

test_that("the buttons are 1d, 7d, 30d, 12m, one per water year, then All data, with the default window's one pressed", {
  ct$eval(sprintf("var WYM = %s;", wy_meta))
  b <- ok("KN.presetButtons(WYM, 'streamgages')")
  expect_equal(vapply(b, function(x) x$key, ""), c("1d", "7d", "30d", "12m", "wy2026", "wy2027", "all"))
  expect_equal(vapply(b, function(x) x$label, ""), c("1d", "7d", "30d", "12m", "WY2026", "WY2027", "All data"))
  expect_true(all(nzchar(vapply(b, function(x) x$title, ""))))
  titles <- vapply(b, function(x) x$title, "")
  expect_equal(titles[7], "All Data")
  # a finished year that began before the record says where the data starts; the running year says "to date"
  expect_equal(titles[5], "Water Year 2026 (Oct 1, 2025 \u2013 Sep 30, 2026); data starts Dec 5, 2025")
  expect_equal(titles[6], "Water Year 2027 to date (Oct 1, 2026 \u2013 Sep 30, 2027)")
  expect_lte(sum(vapply(b, function(x) isTRUE(x$active), TRUE)), 1)

  # the real metadata gives a button per water year it lists, in order
  real <- ok("KN.presetButtons(META, 'groundwater')")
  n_wy <- length(meta$groundwater$windows$water_years)
  expect_length(real, 5 + n_wy)
  expect_equal(vapply(real, function(x) x$key, "")[5:(4 + n_wy)], sprintf("wy%d", vapply(meta$groundwater$windows$water_years, function(y) y$wy, 1)))
  expect_lte(sum(vapply(real, function(x) isTRUE(x$active), TRUE)), 1)

  # a water year window is not the default just because it starts where the default does
  same_start <- ok("(function(){ var m = JSON.parse(JSON.stringify(WYM)); m.streamgages.windows.default_start = '2025-12-05T08:00:00-08:00'; m.streamgages.windows.presets['12m'] = '2025-12-05T08:00:00-08:00';
    return KN.presetButtons(m, 'streamgages').filter(function(x){return x.active;}).map(function(x){return x.key;}); })()")
  expect_equal(unlist(same_start), "12m")
  only_wy <- ok("(function(){ var m = JSON.parse(JSON.stringify(WYM)); m.streamgages.windows.default_start = '2025-12-05T08:00:00-08:00'; m.streamgages.windows.presets['12m'] = '2026-01-01T00:00:00-08:00'; m.streamgages.windows.presets.all = '2025-12-06T00:00:00-08:00';
    return KN.presetButtons(m, 'streamgages').filter(function(x){return x.active;}).map(function(x){return x.key;}); })()")
  expect_length(only_wy, 0)     # WY2026 starts there but ends on 1 Oct, not at the latest reading

  # a default that is the 30-day window presses 30d; one that matches no preset presses none
  p30 <- ok("(function(){ var m = JSON.parse(JSON.stringify(META)); m.streamgages.windows.default_start = m.streamgages.windows.presets['30d'];
    return KN.presetButtons(m, 'streamgages').filter(function(x){return x.active;}).map(function(x){return x.key;}); })()")
  expect_equal(unlist(p30), "30d")
  none <- ok("(function(){ var m = JSON.parse(JSON.stringify(META)); m.streamgages.windows.default_start = '2020-01-01T00:00:00-08:00';
    return KN.presetButtons(m, 'streamgages').filter(function(x){return x.active;}).length; })()")
  expect_equal(none, 0)
})

# ---- what each plot draws (R3-R5) -----------------------------------------------

test_that("the streamgage plot has the 3 gages in the metadata's order with their own colours, depth in feet", {
  p <- ok("KN.plotSpec(META, STREAM, 'streamgages')")
  expect_equal(vapply(p$series, function(s) s$code, ""), gage_codes)
  colors <- c(site_colors, piezo_colors)
  for (s in p$series) expect_equal(tolower(s$color), tolower(unname(colors[s$code])), info = s$code)
  expect_length(p$data, 1 + 3)                       # times, then one array per gage
  expect_equal(length(p$data[[1]]), length(p$data[[2]]))
  expect_match(p$axes$left, "Depth \\(ft\\)")
  expect_null(p$axes$right)
})

test_that("the groundwater plot has the 10 piezometers then the lake level, on NAVD88 with a Rumsey axis on the right", {
  p <- ok("KN.plotSpec(META, GW, 'groundwater')")
  codes <- vapply(p$series, function(s) s$code, "")
  expect_equal(codes, c(piezo_codes, "lake_level"))
  lake <- p$series[[11]]
  expect_match(lake$label, "Clear Lake")
  expect_true(isTRUE(lake$fill))                      # the lake level is a band
  expect_false(any(vapply(p$series[1:10], function(s) isTRUE(s$fill), TRUE)))
  expect_match(p$axes$left, "NAVD88")
  expect_match(p$axes$right, "Rumsey")
})

test_that("gaps stay gaps: nulls are kept and no series is drawn across them (R5)", {
  p <- ok("(function(){ var x = {t: [1,2,3,4], series: {'MC-01': [1,null,null,2], 'MC-02': [0,0,0,0], 'MC-03': [null,null,null,null]}};
    return KN.plotSpec(META, KN.parseExtract(x), 'streamgages'); })()")
  expect_null(p$data[[2]][[2]]); expect_null(p$data[[2]][[3]])
  expect_true(all(vapply(p$series, function(s) identical(s$spanGaps, FALSE), TRUE)))
  expect_true(all(vapply(p$series, function(s) identical(s$points, FALSE), TRUE)))   # no dots, just lines
  # dry is zero and stays zero, not a gap
  expect_equal(unlist(p$data[[3]]), c(0, 0, 0, 0))
})

test_that("an extract missing a location the metadata lists is refused rather than drawn short", {
  r <- js("(function(){ var x = JSON.parse(STREAM_TXT); delete x.series['MC-02']; return KN.plotSpec(META, KN.parseExtract(x), 'streamgages'); })()")
  expect_equal(r$kind, "format")
})

# ---- value axes -------------------------------------------------------------------------

test_that("the depth axis starts at zero and always has room above the highest value", {
  expect_equal(unlist(ok("KN.depthRange(0, 0)")), c(0, 0.5))
  r <- unlist(ok("KN.depthRange(0, 4)")); expect_equal(r[1], 0); expect_gt(r[2], 4)
  r <- unlist(ok("KN.depthRange(null, null)")); expect_equal(r, c(0, 0.5))
  r <- unlist(ok("KN.depthRange(0, 0.1)")); expect_equal(r, c(0, 0.5))
})

test_that("Rumsey elevation is NAVD88 minus the datum offset, and back", {
  expect_equal(ok("KN.toRumsey(META, 1320.74)"), 0)
  expect_equal(ok("KN.toRumsey(META, 1328.3)"), 1328.3 - 1320.74, tolerance = 1e-9)
  expect_equal(ok("KN.fromRumsey(META, KN.toRumsey(META, 1325.5))"), 1325.5, tolerance = 1e-9)
})

# ---- hovering ---------------------------------------------------------------------------

test_that("the hover finds the nearest reading, including at the ends and with no data", {
  expect_equal(ok("KN.nearestIndex([10, 20, 30, 40], 20)"), 1)
  expect_equal(ok("KN.nearestIndex([10, 20, 30, 40], 24)"), 1)
  expect_equal(ok("KN.nearestIndex([10, 20, 30, 40], 26)"), 2)
  expect_equal(ok("KN.nearestIndex([10, 20, 30, 40], -5)"), 0)
  expect_equal(ok("KN.nearestIndex([10, 20, 30, 40], 99)"), 3)
  expect_null(ok("KN.nearestIndex([], 5)"))
})

test_that("the hover rows give each location's code, colour and value to 2 decimals, or 'no data' for a gap", {
  rows <- ok("(function(){ var x = {t: [1,2], series: {'MC-01': [1.234, null], 'MC-02': [0, 0.005], 'MC-03': [2, 3]}};
    var p = KN.plotSpec(META, KN.parseExtract(x), 'streamgages');
    return {first: KN.tooltipRows(p, 0), second: KN.tooltipRows(p, 1)}; })()")
  expect_equal(vapply(rows$first, function(r) r$code, ""), gage_codes)
  expect_equal(vapply(rows$first, function(r) r$text, ""), c("1.23 ft", "0.00 ft", "2.00 ft"))
  expect_equal(vapply(rows$second, function(r) r$text, "")[1], "no data")
  expect_true(all(grepl("^#", vapply(rows$first, function(r) r$color, ""))))
  gw <- ok("(function(){ var p = KN.plotSpec(META, GW, 'groundwater'); return KN.tooltipRows(p, 0); })()")
  expect_equal(length(gw), 11)
  expect_match(gw[[11]]$text, "ft NAVD88|no data")
})

# ---- a series read less often than the 15-minute grid (R5) -------------------------------
# MC-02 is logged hourly, so on the 15-minute grid 3 of 4 slots are null. That is its
# cadence, not a gap: the line is drawn through it and the hover shows its nearest reading,
# while a real outage (missing readings beyond its cadence) stays a gap.

test_that("a sensor that changes from 15-minute to hourly readings is joined up where it is hourly", {
  # readings every slot for 8 slots, then every 4th slot; each reading's value is its slot number
  v <- unlist(ok("KN.drawSeries((function(){ var a = []; for (var i = 0; i < 24; i++) a.push((i < 8 || (i - 7) % 4 === 0) ? i : null); return a; })())"))
  expect_equal(v, 0:23)
  # and the reverse: hourly, then every slot
  w <- unlist(ok("KN.drawSeries((function(){ var a = []; for (var i = 0; i < 24; i++) a.push((i >= 16 || i % 4 === 0) ? i : null); return a; })())"))
  expect_equal(w, 0:23)
  # a single 15-minute reading missing from a 15-minute stretch is still a gap
  g <- ok("KN.drawSeries([0, 1, 2, null, 4, 5, 6, 7, 8, 9])")
  expect_true(is.null(g[[4]]))
})

test_that("short runs of nulls between readings are drawn through, outages are not", {
  v <- unlist(lapply(ok("KN.drawSeries([0, null, null, null, 4, null, null, null, 8, null, null, null, null, null, null, null, 16, null, null, null, 20])"), function(x) if (is.null(x)) NA else x))
  expect_equal(v[1:9], c(0, 1, 2, 3, 4, 5, 6, 7, 8))           # hourly readings joined
  expect_true(all(is.na(v[10:16])))                           # a missed reading's worth of nulls stays a gap
  expect_equal(v[17:21], c(16, 17, 18, 19, 20))
  # a 15-minute series with a hole keeps its hole; the ends are never extended
  w <- ok("KN.drawSeries([null, 1, 2, null, null, 3, 4, null])")
  expect_true(is.null(w[[1]])); expect_true(is.null(w[[4]])); expect_true(is.null(w[[5]])); expect_true(is.null(w[[8]]))
  # the input is not changed
  expect_equal(ok("(function(){ var a = [1, null, 3]; KN.drawSeries(a); return a; })()")[[2]], NULL)
})

test_that("the plot spec keeps the raw values and also gives the values to draw", {
  p <- ok("(function(){ var x = {t: [1,2,3,4,5,6,7,8,9], series: {'MC-01': [1,2,3,4,5,6,7,8,9], 'MC-02': [0,null,null,null,4,null,null,null,8], 'MC-03': [0,0,0,0,0,0,0,0,0]}};
    return KN.plotSpec(META, KN.parseExtract(x), 'streamgages'); })()")
  expect_equal(unlist(lapply(p$data[[3]], function(x) if (is.null(x)) NA else x)), c(0, NA, NA, NA, 4, NA, NA, NA, 8))
  expect_equal(unlist(p$draw[[3]]), c(0, 1, 2, 3, 4, 5, 6, 7, 8))
  expect_equal(length(p$draw), length(p$data))
  expect_equal(unlist(p$draw[[1]]), unlist(p$data[[1]]))        # the times
})

test_that("the hover shows an hourly series' nearest reading, and 'no data' only beyond its cadence", {
  r <- ok("(function(){ var x = {t: [1,2,3,4,5,6,7,8,9,10,11,12,13], series: {'MC-01': [1,1,1,1,1,1,1,1,1,1,1,1,1],
      'MC-02': [0.5,null,null,null,1.5,null,null,null,2.5,null,null,null,null], 'MC-03': [0,0,0,0,0,0,0,0,0,0,0,0,0]}};
    var p = KN.plotSpec(META, KN.parseExtract(x), 'streamgages');
    return [0, 1, 3, 6, 9, 11, 12].map(function (i) { return KN.tooltipRows(p, i)[1].text; }); })()")
  expect_equal(unlist(r), c("0.50 ft", "0.50 ft", "1.50 ft", "1.50 ft", "2.50 ft", "2.50 ft", "no data"))
})
