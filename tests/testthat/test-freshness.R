# Fetches degrade instead of failing: a source that cannot be reached leaves its
# stored data as it was, and the run only goes red when a source has fallen too far
# behind (pipeline/freshness.R, scripts/check_freshness.R).

suppressMessages({
  library(dplyr); library(lubridate)
})
source(test_path("../../pipeline/freshness.R"), local = FALSE)

pt <- function(x) format(as.POSIXct(x, tz = "UTC"), "%Y-%m-%d %H:%M", tz = "America/Los_Angeles")
now <- as.POSIXct("2026-12-29 18:00:00", tz = "UTC")

summ <- function(hydrovu = "2026-12-29 14:00:00", usgs = "2026-12-29 16:00:00", nldas = "2026-12-24 10:00:00") {
  list(latest_hydrovu = pt(hydrovu), latest_usgs = pt(usgs), latest_nldas = pt(nldas))
}

test_that("the limits are 24 h for HydroVu and USGS and 10 days for NLDAS, in one place", {
  expect_equal(FRESHNESS_MAX_AGE_H[["hydrovu"]], 24)
  expect_equal(FRESHNESS_MAX_AGE_H[["usgs"]], 24)
  expect_equal(FRESHNESS_MAX_AGE_H[["nldas"]], 240)
})

test_that("sources within their limits are fresh, including NLDAS five days behind", {
  expect_equal(check_freshness(summ(), now), character())
})

test_that("a stale source is named with how old it is and its limit", {
  out <- check_freshness(summ(hydrovu = "2026-12-28 12:00:00"), now)
  expect_length(out, 1L)
  expect_match(out, "hydrovu", ignore.case = TRUE)
  expect_match(out, "30 hours|30 h")
  expect_match(out, "24")
})

test_that("each stale source is reported, and NLDAS goes stale after ten days", {
  out <- check_freshness(summ(usgs = "2026-12-20 00:00:00", nldas = "2026-12-15 00:00:00"), now)
  expect_length(out, 2L)
  expect_true(any(grepl("usgs", out, ignore.case = TRUE)))
  expect_true(any(grepl("nldas", out, ignore.case = TRUE)))
})

test_that("a source with no date in the summary is not judged", {
  expect_equal(check_freshness(list(latest_hydrovu = pt("2026-12-29 14:00:00")), now), character())
  expect_equal(check_freshness(list(), now), character())
})

# ---- the script the workflow runs ------------------------------------------------

CHECK <- normalizePath(test_path("../../scripts/check_freshness.R"), winslash = "/", mustWork = FALSE)
RSCRIPT <- file.path(R.home("bin"), "Rscript")

run_check <- function(summary, notes = NULL) {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  jsonlite::write_json(summary, file.path(d, "run_summary.json"), auto_unbox = TRUE)
  if (!is.null(notes)) writeLines(notes, file.path(d, "notes.txt"))
  out <- withr::with_envvar(c(RUN_DIR = d, FRESHNESS_NOW = format(now, "%Y-%m-%d %H:%M:%S")),
    suppressWarnings(system2(RSCRIPT, c("--no-environ", shQuote(CHECK)), stdout = TRUE, stderr = TRUE)))
  list(status = if (is.null(attr(out, "status"))) 0L else attr(out, "status"), out = paste(out, collapse = "\n"))
}

test_that("check_freshness.R exits 0 when everything is fresh", {
  r <- run_check(summ())
  expect_equal(r$status, 0L, info = r$out)
})

test_that("check_freshness.R exits 1 and names the stale source", {
  r <- run_check(summ(hydrovu = "2026-12-20 00:00:00"))
  expect_equal(r$status, 1L)
  expect_match(r$out, "hydrovu", ignore.case = TRUE)
})

test_that("check_freshness.R shows the run's notes as warnings, without failing", {
  r <- run_check(summ(), notes = "hydrovu: 3 of 17 locations failed")
  expect_equal(r$status, 0L, info = r$out)
  expect_match(r$out, "3 of 17 locations failed")
})

test_that("check_freshness.R passes when there is no summary (nothing to judge)", {
  d <- withr::local_tempdir()
  out <- withr::with_envvar(c(RUN_DIR = d),
    suppressWarnings(system2(RSCRIPT, c("--no-environ", shQuote(CHECK)), stdout = TRUE, stderr = TRUE)))
  expect_null(attr(out, "status"))
})
