# Hardening the public pages (R17, R21, R39): a Content Security Policy in a meta tag
# that allows only the page's own files and the basemap tiles, no inline scripts or event
# handlers to make that policy workable, a text alternative for each plot (the pure part
# in site/notedata.js, run here in R's V8), a message for visitors without JavaScript, and
# a size budget for the page's own files. The load time was measured in headless Chrome
# (see the PR); there is no Lighthouse here (no Node).

if (!nzchar(Sys.getenv("CI"))) skip_if_not_installed("V8")

suppressMessages({
  library(dplyr); library(tidyr); library(lubridate); library(janitor)
})
source(test_path("../../global.R"), local = FALSE)
source(test_path("../../pipeline/clean.R"), local = FALSE)
source(test_path("../../pipeline/extracts.R"), local = FALSE)

site <- test_path("../../site")
pages <- c("index.html", "stage.html", "piezo.html")
read_site <- function(f) paste(readLines(file.path(site, f), warn = FALSE), collapse = "\n")
attr_of <- function(html, name) regmatches(html, regexec(sprintf("<body[^>]*%s=\"([^\"]*)\"", name), html))[[1]][2]

csp_of <- function(html) {
  m <- regmatches(html, regexec("<meta[^>]*http-equiv=\"Content-Security-Policy\"[^>]*content=\"([^\"]*)\"", html))[[1]]
  if (length(m) < 2) return(NULL)
  parts <- trimws(strsplit(m[2], ";")[[1]])
  parts <- parts[nzchar(parts)]
  setNames(lapply(strsplit(parts, "\\s+"), function(p) p[-1]), vapply(strsplit(parts, "\\s+"), `[`, "", 1))
}

# ---- Content Security Policy (R39) ----------------------------------------------

test_that("every page sets the same Content Security Policy in a meta tag", {
  pol <- lapply(pages, function(f) csp_of(read_site(f)))
  for (i in seq_along(pages)) expect_false(is.null(pol[[i]]), info = pages[i])
  expect_equal(pol[[2]], pol[[1]])
  expect_equal(pol[[3]], pol[[1]])
})

test_that("the policy allows only the page's own files and the basemap tiles", {
  p <- csp_of(read_site("index.html"))
  expect_equal(p[["default-src"]], "'self'")
  expect_equal(p[["script-src"]], "'self'")                      # no inline script, no eval
  expect_equal(p[["connect-src"]], "'self'")                     # the extracts, the geo files, the captions
  expect_equal(p[["object-src"]], "'none'")
  expect_equal(p[["base-uri"]], "'self'")
  expect_equal(p[["form-action"]], "'none'")
  expect_setequal(p[["img-src"]], c("'self'", "data:", "https://server.arcgisonline.com"))
  expect_true(all(p[["style-src"]] %in% c("'self'", "'unsafe-inline'")))   # the map and plot libraries set style attributes
  allowed <- unique(unlist(p))
  hosts <- allowed[grepl("^https?://", allowed)]
  expect_equal(hosts, "https://server.arcgisonline.com")        # the only outside address (R21)
  expect_false(any(c("script-src", "default-src") %in% names(p)[vapply(p, function(v) any(grepl("unsafe-(inline|eval)", v)), TRUE)]))
})

test_that("a meta tag cannot carry frame-ancestors, so the policy does not pretend to", {
  for (f in pages) expect_false(grepl("frame-ancestors", read_site(f), fixed = TRUE), info = f)
})

test_that("no page has an inline script or an inline event handler the policy would block", {
  for (f in pages) {
    html <- read_site(f)
    scripts <- regmatches(html, gregexpr("<script[^>]*>[^<]*</script>", html))[[1]]
    expect_true(all(grepl("src=\"", scripts, fixed = TRUE)), info = f)
    expect_true(all(grepl("<script[^>]*>\\s*</script>", scripts)), info = f)       # no code between the tags
    expect_false(grepl("\\son[a-z]+=\"", html), info = f)
    expect_false(grepl("javascript:", html, fixed = TRUE), info = f)
  }
})

test_that("the page code builds no script elements, evaluates no strings and writes no event-handler attributes", {
  for (f in c("app.js", "data.js", "mapdata.js", "map.js", "plotdata.js", "plots.js", "linking.js", "notedata.js", "notes.js")) {
    src <- read_site(f)
    expect_false(grepl("\\beval\\(|new Function\\(|document\\.write", src), info = f)
    expect_false(grepl("createElement\\(['\"]script", src), info = f)
    expect_false(grepl("setAttribute\\(['\"]on[a-z]+['\"]", src), info = f)
  }
})

# ---- a message without JavaScript, and a text alternative for the plots (R39, spec accessibility) ----

test_that("each page says what it needs when JavaScript is off", {
  for (f in pages) {
    html <- read_site(f)
    expect_match(html, "<noscript>[^<]*JavaScript[^<]*</noscript>", info = f)
    expect_match(html, "Open the full dashboard", fixed = TRUE, info = f)        # the link is still there
  }
})

fx <- function(f) readRDS(test_path("fixtures", f))
cleaned <- build_cleaned(prep_hydrovu(fx("raw_gage_slice.rds")), fx("lake_level_slice.rds"))
out_dir <- withr::local_tempdir()
invisible(write_extracts(cleaned, out_dir, generated_at = as.POSIXct("2026-07-26 08:10", tz = "America/Los_Angeles")))
txt <- function(f) paste(readLines(file.path(out_dir, f), warn = FALSE), collapse = "")

ct <- V8::v8()
for (f in c("data.js", "plotdata.js", "linking.js", "notedata.js")) ct$source(file.path(site, f))
ct$assign("META_TXT", txt("meta.json"))
ct$assign("STREAM_TXT", txt("streamgages.json"))
ct$assign("GW_TXT", txt("groundwater.json"))
ct$eval("
var META = KN.parseMeta(JSON.parse(META_TXT));
var STSPEC = KN.plotSpec(META, KN.parseExtract(JSON.parse(STREAM_TXT)), 'streamgages');
var GWSPEC = KN.plotSpec(META, KN.parseExtract(JSON.parse(GW_TXT)), 'groundwater');
var RANGE = { from: 'Jul 1, 2026', to: 'Jul 25, 2026', end: STSPEC.data[0][STSPEC.data[0].length - 1] };
")
js <- function(expr) {
  ct$assign("EXPR", expr)
  ct$eval("(function(){ try { return JSON.stringify({ok: eval(EXPR)}); } catch (e) { return JSON.stringify({err: String(e.message || e), kind: e.kind || null}); } })()") |>
    jsonlite::fromJSON(simplifyVector = FALSE)
}
ok <- function(expr) { r <- js(expr); if (!is.null(r$err)) stop(r$err); r$ok }

test_that("a plot's text alternative names the plot, the window, the units and every shown line with its latest value", {
  s <- ok("KN.plotDescription(STSPEC, RANGE, KN.visibleCodes(STSPEC, null))")
  expect_match(s, "Streamgages", fixed = TRUE)
  expect_match(s, "Jul 1, 2026", fixed = TRUE)
  expect_match(s, "Jul 25, 2026", fixed = TRUE)
  expect_match(s, "depth", ignore.case = TRUE)
  # a line with no reading yet in the fixture's slice (MC-02) is left out rather than invented
  for (code in c("MC-01", "MC-03")) expect_match(s, code, fixed = TRUE)
  expect_match(s, "[0-9]+\\.[0-9]{2} ft")
  g <- ok("KN.plotDescription(GWSPEC, RANGE, KN.visibleCodes(GWSPEC, null))")
  expect_match(g, "Groundwater", fixed = TRUE)
  expect_match(g, "NAVD88", fixed = TRUE)
  expect_match(g, "Clear Lake", fixed = TRUE)
})

test_that("the text alternative follows the transect filter and says where a line has no reading", {
  b <- ok("KN.plotDescription(GWSPEC, RANGE, KN.visibleCodes(GWSPEC, 'B'))")
  expect_match(b, "PZ-B2", fixed = TRUE)
  expect_false(grepl("PZ-A1", b, fixed = TRUE))
  expect_false(grepl("PZ-C3", b, fixed = TRUE))
  expect_match(b, "Clear Lake", fixed = TRUE)
  none <- ok("(function () { var r = { from: RANGE.from, to: RANGE.to, end: GWSPEC.data[0][0] - 1 }; return KN.plotDescription(GWSPEC, r, KN.visibleCodes(GWSPEC, null)); })()")
  expect_match(none, "no readings", ignore.case = TRUE)
})

# ---- size (R17) -----------------------------------------------------------------

test_that("the page's own files stay small: under 300 KB gzipped without the extracts", {
  files <- list.files(site, recursive = TRUE, full.names = TRUE)
  files <- files[!grepl("/data/", files)]                                # the extracts are generated and measured by write_extracts()
  gz <- vapply(files, function(f) length(memCompress(readBin(f, "raw", file.size(f)), "gzip")), 0)
  expect_lt(sum(gz), 300 * 1024)
  # and none of the page's own scripts has grown into something that should be split or checked
  own <- gz[basename(names(gz)) %in% c("app.js", "data.js", "mapdata.js", "map.js", "plotdata.js", "plots.js", "linking.js", "notedata.js", "notes.js", "style.css")]
  expect_lt(sum(own), 40 * 1024)
})
