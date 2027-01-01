# The words on the page (R7, R8, R10): the fixed plain-language captions in
# site/captions.html (switched off for now), each plot's one-line "data through" note
# (how the data arrives included) and the link to the full dashboard. The pure logic is in site/notedata.js,
# run here in R's V8 against the real metadata written by pipeline/extracts.R; notes.js
# puts it on the page.

if (!nzchar(Sys.getenv("CI"))) skip_if_not_installed("V8")

suppressMessages({
  library(dplyr); library(tidyr); library(lubridate); library(janitor)
})
source(test_path("../../global.R"), local = FALSE)
source(test_path("../../pipeline/clean.R"), local = FALSE)
source(test_path("../../pipeline/extracts.R"), local = FALSE)

site <- test_path("../../site")
fx <- function(f) readRDS(test_path("fixtures", f))
cleaned <- build_cleaned(prep_hydrovu(fx("raw_gage_slice.rds")), fx("lake_level_slice.rds"))
out_dir <- withr::local_tempdir()
invisible(write_extracts(cleaned, out_dir, generated_at = as.POSIXct("2026-07-26 08:10", tz = "America/Los_Angeles")))
txt <- function(f) paste(readLines(file.path(out_dir, f), warn = FALSE), collapse = "")
read_site <- function(f) paste(readLines(file.path(site, f), warn = FALSE), collapse = "\n")

ct <- V8::v8()
ct$source(file.path(site, "data.js"))
ct$source(file.path(site, "plotdata.js"))
ct$source(file.path(site, "notedata.js"))
ct$assign("META_TXT", txt("meta.json"))
ct$assign("CAPTIONS", read_site("captions.html"))
ct$eval("var META = KN.parseMeta(JSON.parse(META_TXT));")

js <- function(expr) {
  ct$assign("EXPR", expr)
  ct$eval("(function(){ try { return JSON.stringify({ok: eval(EXPR)}); } catch (e) { return JSON.stringify({err: String(e.message || e), kind: e.kind || null}); } })()") |>
    jsonlite::fromJSON(simplifyVector = FALSE)
}
ok <- function(expr) { r <- js(expr); if (!is.null(r$err)) stop(r$err); r$ok }

meta <- jsonlite::fromJSON(txt("meta.json"), simplifyVector = FALSE)
us_date <- function(iso) {
  d <- as.Date(substr(iso, 1, 10))
  paste0(format(d, "%b"), " ", as.integer(format(d, "%d")), ", ", format(d, "%Y"))
}

# ---- captions (R8) --------------------------------------------------------------

test_that("the captions file gives one plain-language caption per plot", {
  caps <- ok("KN.parseCaptions(CAPTIONS)")
  expect_setequal(names(caps), c("streamgages", "groundwater"))
  for (k in names(caps)) {
    expect_gt(nchar(caps[[k]]), 60)
    expect_lt(nchar(caps[[k]]), 650)          # short: a couple of sentences beside the plot
    expect_false(grepl("[<>]", caps[[k]]), info = k)
  }
})

test_that("the captions state each plot's takeaway from the intent", {
  caps <- ok("KN.parseCaptions(CAPTIONS)")
  s <- tolower(caps$streamgages)
  expect_match(s, "intermittent|part of the year|only part")
  expect_match(s, "split|bifurcation|branch")
  expect_match(s, "zero|dry")
  g <- tolower(caps$groundwater)
  expect_match(g, "rise")
  expect_match(g, "lake")
})

test_that("a captions file that is missing a plot, repeats one, names an unknown one or has markup is refused", {
  expect_false(is.null(js("KN.parseCaptions('<p data-caption=\"streamgages\">Only one.</p>')")$err))
  expect_false(is.null(js("KN.parseCaptions('<p data-caption=\"streamgages\">A.</p><p data-caption=\"streamgages\">B.</p><p data-caption=\"groundwater\">C.</p>')")$err))
  expect_false(is.null(js("KN.parseCaptions('<p data-caption=\"streamgages\">A.</p><p data-caption=\"groundwater\">B.</p><p data-caption=\"rainfall\">C.</p>')")$err))
  expect_false(is.null(js("KN.parseCaptions('<p data-caption=\"streamgages\">A <b>bold</b>.</p><p data-caption=\"groundwater\">B.</p>')")$err))
  expect_false(is.null(js("KN.parseCaptions('')")$err))
})

test_that("captions decode the few entities a hand-written file needs", {
  r <- ok("KN.parseCaptions('<p data-caption=\"streamgages\">Manning &amp; Creek&rsquo;s depth.</p><p data-caption=\"groundwater\">Lake&nbsp;level.</p>')")
  expect_equal(r$streamgages, "Manning & Creek\u2019s depth.")
  expect_equal(r$groundwater, "Lake\u00a0level.")
})

# ---- "Data through" (R7) ----------------------------------

test_that("each plot says the date its own data runs through, in Pacific time, and how it arrives", {
  how <- c(streamgages = "Streamgage data through %s (telemetered)", groundwater = "Piezometer data through %s (field download)")
  for (k in c("streamgages", "groundwater")) {
    expect_equal(ok(sprintf("KN.dataThrough(META, '%s')", k)), sprintf(how[[k]], us_date(meta[[k]]$data_through)), info = k)
  }
  expect_false(is.null(js("KN.dataThrough(META, 'rainfall')")$err))
})

test_that("the long field-download explanation is gone: the two short lines say it", {
  expect_true(is.null(ok("typeof KN.downloadNote === 'undefined' ? null : 1")))
  expect_false(grepl("downloadNote", read_site("notes.js"), fixed = TRUE))
})

test_that("the combined page has no plot headings in the notes, just the lines and the link", {
  html <- read_site("index.html")
  notes <- regmatches(html, regexpr("(?s)<section id=\"panel-notes\".*?</section>", html, perl = TRUE))
  expect_length(notes, 1)
  expect_false(grepl("<h2", notes, fixed = TRUE))
  expect_false(grepl("note-download", read_site("style.css"), fixed = TRUE))
})

# ---- the pages (R7, R8, R10) ----------------------------------------------------

pages <- c("index.html", "stage.html", "piezo.html")
attr_of <- function(html, name) regmatches(html, regexec(sprintf("<body[^>]*%s=\"([^\"]*)\"", name), html))[[1]][2]

test_that("each page has a notes block for each plot it shows, and none for a plot it lacks", {
  for (f in pages) {
    html <- read_site(f)
    declared <- strsplit(attr_of(html, "data-panels"), " ")[[1]]
    for (k in c("streamgages", "groundwater")) {
      n <- lengths(regmatches(html, gregexpr(sprintf("class=\"note\" data-for=\"%s\"", k), html, fixed = TRUE)))
      expect_equal(n, as.integer(k %in% declared), info = paste(f, k))
    }
  }
})

test_that("each page links to the full dashboard, opening in a new tab without handing over the opener (R10)", {
  url <- "https://flowwest.shinyapps.io/kuhlanapo-gage-dashboard/"
  for (f in pages) {
    html <- read_site(f)
    links <- regmatches(html, gregexpr("<a [^>]*>", html))[[1]]
    dash <- links[grepl(url, links, fixed = TRUE)]
    expect_length(dash, 1)
    expect_match(dash, "target=\"_blank\"", fixed = TRUE)
    expect_match(dash, "rel=\"noopener\"", fixed = TRUE)
    expect_match(dash, paste0("href=\"", url, "\""), fixed = TRUE)      # the plain address, no parameters
  }
})

test_that("that link is the only outside address in the page files, and the captions file has none", {
  for (f in pages) {
    html <- read_site(f)
    html <- gsub("<meta[^>]*Content-Security-Policy[^>]*>", "", html)      # the policy names the tile host; it is not an address the page follows
    urls <- regmatches(html, gregexpr("https?://[^\"' <>]+", html))[[1]]
    expect_equal(unique(urls), "https://flowwest.shinyapps.io/kuhlanapo-gage-dashboard/", info = f)
  }
  expect_false(grepl("https?://", read_site("captions.html")))
})

test_that("the pages load the note scripts and the notes code reaches no outside address", {
  for (f in pages) {
    html <- read_site(f)
    expect_match(html, "src=\"notedata.js\"", fixed = TRUE)
    expect_match(html, "src=\"notes.js\"", fixed = TRUE)
  }
  for (f in c("notedata.js", "notes.js")) expect_false(grepl("https?://", read_site(f)), info = f)
})

test_that("for now the pages show only 'Data through' and the dashboard link, not the captions", {
  code <- read_site("notes.js")
  expect_match(code, "SHOW_CAPTIONS = false", fixed = TRUE)      # one switch brings the captions back
  expect_match(code, "if (!SHOW_CAPTIONS) { fill(meta, null); return; }", fixed = TRUE)      # no fetch while it is off
})
