# The three pages of the public site (R1, R19, R21): separate HTML files that declare
# their panels and share one script, stylesheet and set of vendored libraries. No
# browser here; the layouts were checked in headless Chrome (see the PR).

site <- normalizePath(test_path("../../site"), winslash = "/", mustWork = FALSE)
pages <- c(index = "index.html", stage = "stage.html", piezo = "piezo.html")
read_page <- function(f) paste(readLines(file.path(site, f), warn = FALSE), collapse = "\n")
attr_of <- function(html, name) {
  m <- regmatches(html, regexec(sprintf("<body[^>]*\\b%s=\"([^\"]*)\"", name), html))[[1]]
  if (length(m) < 2) NA_character_ else m[2]
}

test_that("the three pages exist as separate files", {
  for (f in pages) expect_true(file.exists(file.path(site, f)), info = f)
})

test_that("each page declares its panels and layout: combined has both plots, stage and piezo one", {
  expect_equal(attr_of(read_page("index.html"), "data-panels"), "map streamgages groundwater")
  expect_equal(attr_of(read_page("index.html"), "data-layout"), "combined")
  expect_equal(attr_of(read_page("stage.html"), "data-panels"), "map streamgages")
  expect_equal(attr_of(read_page("stage.html"), "data-layout"), "single")
  expect_equal(attr_of(read_page("piezo.html"), "data-panels"), "map groundwater")
  expect_equal(attr_of(read_page("piezo.html"), "data-layout"), "single")
})

test_that("each page's map shows only its own locations: the combined map both layers, stage the gages, piezo the piezometers", {
  expect_equal(attr_of(read_page("index.html"), "data-map-layers"), "gages piezometers")
  expect_equal(attr_of(read_page("stage.html"), "data-map-layers"), "gages")
  expect_equal(attr_of(read_page("piezo.html"), "data-map-layers"), "piezometers")
})

test_that("each plot on a page has exactly one window control, and a page has none for a plot it lacks (R13)", {
  for (f in pages) {
    html <- read_page(f)
    declared <- strsplit(attr_of(html, "data-panels"), " ")[[1]]
    for (kind in c("streamgages", "groundwater")) {
      n <- lengths(regmatches(html, gregexpr(sprintf("class=\"presets\" data-for=\"%s\"", kind), html, fixed = TRUE)))
      expect_equal(n, as.integer(kind %in% declared), info = paste(f, kind))
    }
  }
})

test_that("the transect chips (All, A, B, C) are on the pages that have the groundwater plot, and nowhere else", {
  for (f in pages) {
    html <- read_page(f)
    declared <- strsplit(attr_of(html, "data-panels"), " ")[[1]]
    n <- lengths(regmatches(html, gregexpr("class=\"transects\" data-for=\"groundwater\"", html, fixed = TRUE)))
    expect_equal(n, as.integer("groundwater" %in% declared), info = f)
  }
})

test_that("each declared panel has its container in the page, and no others", {
  ids <- c(map = "panel-map", streamgages = "panel-streamgages", groundwater = "panel-groundwater")
  for (f in pages) {
    html <- read_page(f)
    declared <- strsplit(attr_of(html, "data-panels"), " ")[[1]]
    present <- names(ids)[vapply(ids, function(i) grepl(sprintf("id=\"%s\"", i), html, fixed = TRUE), TRUE)]
    expect_setequal(present, declared)
    expect_true(grepl("id=\"panel-controls\"", html, fixed = TRUE), info = f)
    expect_true(grepl("id=\"status\"", html, fixed = TRUE), info = f)
  }
})

test_that("the pages share one script set and stylesheet, so a layout is only a different file", {
  tags <- function(f) {
    h <- read_page(f)
    sort(c(regmatches(h, gregexpr("<script[^>]*src=\"[^\"]+\"", h))[[1]],
           regmatches(h, gregexpr("<link[^>]*href=\"[^\"]+\"", h))[[1]]))
  }
  expect_equal(tags("stage.html"), tags("index.html"))
  expect_equal(tags("piezo.html"), tags("index.html"))
  expect_true(any(grepl("data.js", tags("index.html"), fixed = TRUE)))
  expect_true(any(grepl("app.js", tags("index.html"), fixed = TRUE)))
  expect_true(any(grepl("mapdata.js", tags("index.html"), fixed = TRUE)))
  expect_true(any(grepl("map.js", tags("index.html"), fixed = TRUE)))
  expect_true(any(grepl("plotdata.js", tags("index.html"), fixed = TRUE)))
  expect_true(any(grepl("plots.js", tags("index.html"), fixed = TRUE)))
  expect_true(any(grepl("linking.js", tags("index.html"), fixed = TRUE)))
  expect_true(any(grepl("style.css", tags("index.html"), fixed = TRUE)))
})

test_that("every local file a page refers to exists, and nothing comes from a CDN (R21)", {
  for (f in pages) {
    h <- read_page(f)
    # what the page loads (scripts and stylesheets); the one link a visitor may follow, to
    # the full dashboard, is checked in test-site-notes.R
    refs <- c(regmatches(h, gregexpr("(?<=src=\")[^\"]+", h, perl = TRUE))[[1]],
              regmatches(h, gregexpr("(?<=<link )[^>]*", h, perl = TRUE))[[1]] |>
                (\(x) sub(".*href=\"([^\"]+)\".*", "\\1", x))())
    refs <- refs[!grepl("^#", refs)]
    expect_false(any(grepl("^(https?:)?//", refs)), info = f)
    for (r in refs) expect_true(file.exists(file.path(site, r)), info = paste(f, r))
  }
  for (f in c("app.js", "data.js", "mapdata.js", "plotdata.js", "plots.js", "linking.js", "notedata.js", "notes.js", "style.css")) {
    src <- paste(readLines(file.path(site, f), warn = FALSE), collapse = "\n")
    expect_false(grepl("https?://", src), info = f)
  }
})

test_that("the only outside address the page code uses is the basemap tile server (R21)", {
  src <- paste(readLines(file.path(site, "map.js"), warn = FALSE), collapse = "\n")
  urls <- regmatches(src, gregexpr("https?://[^/'\"` ]+", src))[[1]]
  expect_equal(unique(urls), "https://server.arcgisonline.com")
})

test_that("pages are responsive embeds: viewport meta, language and title", {
  for (f in pages) {
    h <- read_page(f)
    expect_true(grepl("name=\"viewport\"", h, fixed = TRUE), info = f)
    expect_true(grepl("<html lang=\"en\"", h, fixed = TRUE), info = f)
    expect_true(grepl("<title>[^<]+</title>", h), info = f)
  }
})

test_that("Leaflet and uPlot are vendored with their licences", {
  for (p in c("vendor/leaflet/leaflet.js", "vendor/leaflet/leaflet.css", "vendor/leaflet/LICENSE",
              "vendor/uplot/uPlot.iife.min.js", "vendor/uplot/uPlot.min.css", "vendor/uplot/LICENSE")) {
    expect_true(file.exists(file.path(site, p)), info = p)
  }
})

test_that("the page directory stays out of the Shiny bundle", {
  ig <- readLines(test_path("../../.rscignore"), warn = FALSE)
  expect_true("site" %in% trimws(ig))
})
