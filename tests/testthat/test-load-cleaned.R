# How the Shiny app reads the published data (R26, R27): one cleaned file and the
# precipitation file from the data-latest release, cached on disk. No network: the
# download is injected.

suppressMessages({
  library(dplyr); library(tidyr); library(lubridate); library(janitor)
})
source(test_path("../../global.R"), local = FALSE)
source(test_path("../../pipeline/clean.R"), local = FALSE)
source(test_path("../../pipeline/load_cleaned.R"), local = FALSE)

fx <- function(f) readRDS(test_path("fixtures", f))
raw    <- fx("raw_gage_slice.rds")
ll     <- fx("lake_level_slice.rds")
golden <- fx("golden_build_df_pivot.rds")
ts     <- prep_hydrovu(raw)
cleaned <- build_cleaned(ts, ll)

cleaned_file <- function(df = cleaned) {
  f <- withr::local_tempfile(fileext = ".rds", .local_envir = parent.frame())
  saveRDS(df, f)
  f
}

# ---- what the UI gets: the same structure as before -----------------------------

test_that("the default view gets what build_df_pivot() gave it before", {
  expect_equal(load_cleaned(cleaned_file()), golden$plain)
})

test_that("?smooth gets the smoothed columns in place of the originals", {
  expected <- use_smoothed(build_df_pivot(ts, ll, smooth = TRUE))
  got <- load_cleaned(cleaned_file(), smooth = TRUE)
  expect_equal(got, expected)
  expect_false(any(unname(SMOOTHED_COLUMNS) %in% names(got)))
})

test_that("the default view has none of the smoothed columns", {
  expect_false(any(unname(SMOOTHED_COLUMNS) %in% names(load_cleaned(cleaned_file()))))
})

# ---- the shared display start ---------------------------------------------------

test_that("nothing before the display start (2025-12-05 08:00 PT) is shown", {
  early <- ts |> filter(name == "2025SGMC01", parameter_name == "Depth") |> slice(1)
  early <- early[rep(1, 3), ] |>
    mutate(timestamp = as.POSIXct("2025-12-03 11:00", tz = "America/Los_Angeles") + (0:2) * 900,
           value = c(0.10, 0.11, 0.12))
  with_early <- build_cleaned(bind_rows(ts, early), ll)
  expect_true(any(with_early$timestamp < DISPLAY_START))           # in the published file...
  got <- load_cleaned(cleaned_file(with_early))
  expect_true(all(got$timestamp >= DISPLAY_START))                  # ...but not shown
})

test_that("the display start is exactly 2025-12-05 08:00 in Pacific time", {
  expect_equal(DISPLAY_START, as.POSIXct("2025-12-05 08:00", tz = "America/Los_Angeles"))
})

# ---- downloads that fail once are retried ---------------------------------------

# A fake download: each call takes the next outcome, "ok" (writes the file) or a
# message (an error, like a 404 while the asset is being replaced).
fake_download <- function(outcomes, content = "new") {
  calls <- 0L
  fn <- function(url, dest) {
    calls <<- calls + 1L
    out <- outcomes[[min(calls, length(outcomes))]]
    if (identical(out, "ok")) writeLines(content, dest) else stop(out, call. = FALSE)
  }
  list(fn = fn, calls = function() calls)
}

test_that("a download that fails once (404) and then succeeds is retried, not an error", {
  d <- fake_download(list("HTTP status was '404 Not Found'", "ok"))
  slept <- numeric()
  dest <- file.path(withr::local_tempdir(), "f.rds")
  download_with_retry("u", dest, download = d$fn, sleep = function(s) slept <<- c(slept, s))
  expect_equal(d$calls(), 2L)
  expect_equal(readLines(dest), "new")
  expect_length(slept, 1L)
})

test_that("a download that keeps failing is an error after the last try, and leaves no file", {
  d <- fake_download(list("HTTP status was '404 Not Found'"))
  dest <- file.path(withr::local_tempdir(), "f.rds")
  expect_error(download_with_retry("u", dest, tries = 3L, download = d$fn, sleep = function(s) NULL),
               "404")
  expect_equal(d$calls(), 3L)
  expect_false(file.exists(dest))
})

test_that("a failed download never replaces a good file", {
  dest <- file.path(withr::local_tempdir(), "f.rds")
  writeLines("old", dest)
  d <- fake_download(list("boom"))
  expect_error(download_with_retry("u", dest, tries = 2L, download = d$fn, sleep = function(s) NULL))
  expect_equal(readLines(dest), "old")
})

test_that("an empty download counts as a failure and is retried", {
  calls <- 0L
  empty_then_ok <- function(url, dest) {
    calls <<- calls + 1L
    writeLines(if (calls == 1L) character() else "data", dest)
  }
  dest <- file.path(withr::local_tempdir(), "f.rds")
  download_with_retry("u", dest, download = empty_then_ok, sleep = function(s) NULL)
  expect_equal(calls, 2L)
  expect_equal(readLines(dest), "data")
})

# ---- the cache -----------------------------------------------------------------

same_path <- function(a, b) expect_equal(normalizePath(a, winslash = "/"), normalizePath(b, winslash = "/"))

now <- as.POSIXct("2026-12-30 12:00:00", tz = "UTC")
cache_file <- function(age_h, dir = withr::local_tempdir(.local_envir = parent.frame()), name = "f.rds") {
  f <- file.path(dir, name)
  writeLines("cached", f)
  Sys.setFileTime(f, now - age_h * 3600)
  f
}

test_that("the cache is stale after its time to live, and missing counts as stale", {
  expect_false(cache_is_stale(cache_file(0.5), ttl = 3600 * 2, now = now))
  expect_true(cache_is_stale(cache_file(3), ttl = 3600 * 2, now = now))
  expect_true(cache_is_stale(file.path(tempdir(), "no-such-file.rds"), ttl = 3600, now = now))
})

test_that("the app's time to live is shorter than the 8 hours between runs", {
  expect_lt(APP_CACHE_TTL_S, 8 * 3600)
})

test_that("a fresh cache is used without downloading", {
  f <- cache_file(0.5)
  d <- fake_download(list("ok"))
  got <- get_published_file(basename(f), dirname(f), base_url = "u", now = now, download = d$fn)
  same_path(got, f)
  expect_equal(d$calls(), 0L)
})

test_that("a stale cache is replaced by a download", {
  f <- cache_file(5)
  d <- fake_download(list("ok"), content = "fresh")
  got <- get_published_file(basename(f), dirname(f), base_url = "u", now = now, download = d$fn,
                            sleep = function(s) NULL)
  same_path(got, f)
  expect_equal(readLines(f), "fresh")
})

test_that("a missing cache is downloaded", {
  dir <- withr::local_tempdir()
  d <- fake_download(list("ok"))
  got <- get_published_file("f.rds", dir, base_url = "u", now = now, download = d$fn)
  expect_equal(readLines(got), "new")
})

test_that("if refreshing a stale cache fails, the stale file is served instead of an error", {
  f <- cache_file(30)
  d <- fake_download(list("HTTP status was '503'"))
  expect_message(
    got <- get_published_file(basename(f), dirname(f), base_url = "u", now = now, download = d$fn,
                              tries = 2L, sleep = function(s) NULL),
    "stale|older|serving", ignore.case = TRUE)
  same_path(got, f)
  expect_equal(readLines(f), "cached")
})

test_that("with no cache and no download, a required file is an error and an optional one is NULL", {
  dir <- withr::local_tempdir()
  d <- fake_download(list("boom"))
  expect_error(get_published_file("f.rds", dir, base_url = "u", now = now, download = d$fn,
                                  tries = 1L, sleep = function(s) NULL, required = TRUE))
  expect_message(
    got <- get_published_file("f.rds", dir, base_url = "u", now = now, download = d$fn, tries = 1L,
                              sleep = function(s) NULL, required = FALSE),
    "boom")
  expect_null(got)
})

test_that("offline mode (FORCE_LOCAL) never downloads", {
  d <- fake_download(list("ok"))
  stale <- cache_file(100)
  same_path(get_published_file(basename(stale), dirname(stale), base_url = "u", now = now,
                               download = d$fn, offline = TRUE), stale)
  expect_null(get_published_file("absent.rds", dirname(stale), base_url = "u", now = now,
                                 download = d$fn, offline = TRUE, required = FALSE))
  expect_equal(d$calls(), 0L)
})

# ---- the precipitation layer ------------------------------------------------------

test_that("precipitation is read when the file is there, and is NULL when it is not or is unreadable", {
  p <- tibble::tibble(site = "KPD", timestamp = as.POSIXct("2026-12-01", tz = "America/Los_Angeles"),
                      precip_in = 0.1)
  f <- withr::local_tempfile(fileext = ".rds"); saveRDS(p, f)
  expect_equal(load_precip(f), p)
  expect_null(load_precip(NULL))
  bad <- withr::local_tempfile(fileext = ".rds"); writeLines("not an rds", bad)
  expect_message(expect_null(load_precip(bad)))
})

# ---- where the files come from ----------------------------------------------------

test_that("the app reads data-latest, with the cleaned file and the precipitation file", {
  expect_match(DATA_RELEASE_URL, "^https://github\\.com/FlowWest/kuhlanapo-gage-dashboard/releases/download/data-latest$")
  expect_equal(CLEANED_FILE, "gage_cleaned.rds")
  expect_equal(PRECIP_FILE, "precip_ts.rds")
})
