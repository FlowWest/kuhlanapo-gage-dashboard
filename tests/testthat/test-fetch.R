# The fetch helpers (pipeline/fetch.R): per-location errors are logged and
# counted, a failed run exits non-zero, requests have timeouts, and downloads of
# the release assets retry (replacing an asset leaves a moment where it is a 404;
# see docs/data-pipeline.md). No network: HTTP is injected or mocked.

suppressMessages({
  library(dplyr); library(lubridate)
})
source(test_path("../../global.R"), local = FALSE)
source(test_path("../../pipeline/fetch.R"), local = FALSE)
init_fetch_logging(appender = logger::appender_void)   # quiet unless a test captures the log

# run expr with the log captured; returns the log lines (the value is dropped)
capture_log <- function(expr) {
  lines <- character()
  on.exit(init_fetch_logging(appender = logger::appender_void))
  init_fetch_logging(appender = function(l) lines <<- c(lines, l))
  try(expr, silent = TRUE)
  lines
}

# ---- per-location failures --------------------------------------------------

hv_warn <- function(loc, msg = "HTTP 500") {
  warning("readings fetch failed for location ", loc, ": ", msg, call. = FALSE)
}

test_that("a location whose fetch failed is counted, with its message", {
  res <- collect_fetch_failures({
    hv_warn("2025PZB03", "HTTP 500")
    hv_warn("2025PZC03", "timeout")
    "done"
  })
  expect_equal(res$value, "done")
  expect_equal(nrow(res$failures), 2)
  expect_equal(res$failures$location, c("2025PZB03", "2025PZC03"))
  expect_match(res$failures$message[2], "timeout")
})

test_that("no failures gives an empty table, not NULL", {
  res <- collect_fetch_failures(1 + 1)
  expect_equal(res$value, 2)
  expect_s3_class(res$failures, "data.frame")
  expect_equal(nrow(res$failures), 0)
})

test_that("each failure is logged as an error, naming the location", {
  lines <- capture_log(collect_fetch_failures(hv_warn("2025PZB03", "HTTP 500")))
  expect_true(any(grepl("ERROR", lines) & grepl("2025PZB03", lines) & grepl("HTTP 500", lines)))
})

test_that("other warnings are not swallowed", {
  seen <- NULL
  withCallingHandlers(
    collect_fetch_failures(warning("something else", call. = FALSE)),
    warning = function(w) { seen <<- conditionMessage(w); invokeRestart("muffleWarning") }
  )
  expect_equal(seen, "something else")
})

test_that("the summary line gives the count out of the total, and names the locations", {
  failures <- tibble(location = c("2025PZB03", "2025PZC03"), message = c("a", "b"))
  lines <- capture_log(log_fetch_summary(failures, n_locations = 16))
  expect_true(any(grepl("2 of 16", lines) & grepl("2025PZB03", lines) & grepl("2025PZC03", lines)))
  ok <- capture_log(log_fetch_summary(failures[0, ], n_locations = 16))
  expect_true(any(grepl("INFO", ok) & grepl("0 of 16|all 16", ok)))
})

# Fetches degrade instead of failing: failed locations leave their stored data as it
# was, the run says so in its notes, and freshness (test-freshness.R) decides when
# that has gone on too long.
test_that("failed locations make a note for the run log; none make no note", {
  expect_null(fetch_note("hydrovu", tibble(location = character(), message = character()), 17))
  note <- fetch_note("hydrovu", tibble(location = c("A", "B"), message = c("x", "y")), 17)
  expect_match(note, "^hydrovu: 2 of 17 locations failed")
  expect_match(note, "A, B")
})

test_that("a note is added to RUN_DIR/notes.txt and read back, one per line", {
  d <- withr::local_tempdir()
  expect_equal(read_run_notes(d), character())
  add_run_note("hydrovu: 2 of 17 locations failed (A, B)", d)
  add_run_note("usgs: request failed", d)
  expect_equal(read_run_notes(d), c("hydrovu: 2 of 17 locations failed (A, B)", "usgs: request failed"))
  add_run_note("two\nlines", d)
  expect_length(read_run_notes(d), 3L)
})

test_that("tolerate_fetch_error passes a value through, and turns an error into a logged note", {
  d <- withr::local_tempdir()
  expect_equal(tolerate_fetch_error("usgs", 7L, run_dir = d), 7L)
  expect_equal(read_run_notes(d), character())
  lines <- capture_log(res <- tolerate_fetch_error("usgs", stop("API down"), run_dir = d))
  expect_equal(res, 0L)
  expect_true(any(grepl("ERROR", lines) & grepl("API down", lines)))
  expect_match(read_run_notes(d), "^usgs: .*API down")
})

# ---- exit codes -------------------------------------------------------------

test_that("run_main exits with the status it returns", {
  code <- NULL
  run_main(1L, exit = function(status) code <<- status)
  expect_equal(code, 1L)
  run_main(0L, exit = function(status) code <<- status)
  expect_equal(code, 0L)
})

test_that("run_main logs an error and exits 1 when the script errors", {
  code <- NULL
  lines <- capture_log(run_main(stop("HydroVu said no"), exit = function(status) code <<- status))
  expect_equal(code, 1L)
  expect_true(any(grepl("ERROR", lines) & grepl("HydroVu said no", lines)))
})

test_that("log messages containing braces are logged as written", {
  lines <- capture_log(run_main(stop("bad {json} body"), exit = function(status) NULL))
  expect_true(any(grepl("bad {json} body", lines, fixed = TRUE)))
})

test_that("the HydroVu script exits non-zero, and writes nothing, without credentials", {
  out <- tempfile("publish-")
  root <- normalizePath(test_path("../.."))
  rscript <- file.path(R.home("bin"), "Rscript")
  res <- withr::with_envvar(
    c(HYDROVU_CLIENT_ID = "", HYDROVU_CLIENT_SECRET = "", PUBLISH_DIR = out),
    withr::with_dir(root,
      # --no-environ: ignore a developer's .Renviron, which holds real credentials
      suppressWarnings(system2(rscript, c("--no-environ", "scripts/fetch_data_hydrovu.R"),
                               stdout = TRUE, stderr = TRUE))))
  expect_equal(attr(res, "status"), 1L)
  expect_true(any(grepl("HYDROVU_CLIENT_ID and HYDROVU_CLIENT_SECRET must be set", res)))
  expect_false(dir.exists(out))
})

# ---- timeouts ---------------------------------------------------------------

test_that("HydroVu requests get a timeout", {
  cfg <- set_fetch_timeout(45)
  expect_equal(cfg$options$timeout_ms, 45000)
  expect_gt(FETCH_TIMEOUT_S, 0)
})

# ---- downloads of the release assets ---------------------------------------

# a fake `get`: returns the statuses in turn (or throws for "error"); writes a
# body to dest for 200s
fake_get <- function(...) {
  steps <- list(...); i <- 0
  calls <- function() i
  f <- function(url, dest) {
    i <<- i + 1
    s <- steps[[min(i, length(steps))]]
    if (identical(s, "error")) stop("connection reset")
    if (s == 200) writeBin(charToRaw("payload"), dest)
    s
  }
  list(get = f, calls = calls)
}
no_sleep <- function(s) invisible(NULL)

test_that("a download that works first time writes the file", {
  g <- fake_get(200)
  dest <- tempfile(fileext = ".rds")
  download_release_asset("https://x/a.rds", dest, get = g$get, sleep = no_sleep)
  expect_equal(readLines(dest, warn = FALSE), "payload")
  expect_equal(g$calls(), 1)
})

test_that("a 404 followed by success is retried", {
  g <- fake_get(404, 404, 200)
  dest <- tempfile()
  waited <- numeric()
  download_release_asset("https://x/a.rds", dest, tries = 4, wait = 5,
                         get = g$get, sleep = function(s) waited <<- c(waited, s))
  expect_true(file.exists(dest))
  expect_equal(g$calls(), 3)
  expect_length(waited, 2)
  expect_true(all(waited > 0))
})

test_that("a dropped connection followed by success is retried", {
  g <- fake_get("error", 200)
  dest <- tempfile()
  download_release_asset("https://x/a.rds", dest, get = g$get, sleep = no_sleep)
  expect_true(file.exists(dest))
  expect_equal(g$calls(), 2)
})

test_that("a server error is retried too", {
  g <- fake_get(503, 200)
  download_release_asset("https://x/a.rds", tempfile(), get = g$get, sleep = no_sleep)
  expect_equal(g$calls(), 2)
})

test_that("repeated failure errors, after the set number of tries, and leaves no file", {
  g <- fake_get(404)
  dest <- tempfile()
  expect_error(
    download_release_asset("https://x/a.rds", dest, tries = 3, get = g$get, sleep = no_sleep),
    "after 3 tries.*404|404.*after 3 tries"
  )
  expect_equal(g$calls(), 3)
  expect_false(file.exists(dest))
})

test_that("a status that retrying won't fix (403) errors at once", {
  g <- fake_get(403)
  expect_error(download_release_asset("https://x/a.rds", tempfile(), get = g$get, sleep = no_sleep), "403")
  expect_equal(g$calls(), 1)
})

test_that("a failed download leaves an existing file as it was", {
  dest <- tempfile(); writeLines("old", dest)
  g <- fake_get(404)
  try(download_release_asset("https://x/a.rds", dest, tries = 2, get = g$get, sleep = no_sleep), silent = TRUE)
  expect_equal(readLines(dest, warn = FALSE), "old")
})

test_that("an empty download counts as a failure", {
  empty <- function(url, dest) { file.create(dest); 200L }
  expect_error(download_release_asset("https://x/a.rds", tempfile(), tries = 2, get = empty, sleep = no_sleep), "empty")
})

test_that("each retry is logged as a warning", {
  g <- fake_get(404, 200)
  lines <- capture_log(download_release_asset("https://x/a.rds", tempfile(), get = g$get, sleep = no_sleep))
  expect_true(any(grepl("WARN", lines) & grepl("404", lines)))
})

# ---- HydroVu: which locations, and what columns the readings get -----------

test_that("the fetch covers every gage and piezometer, not only the gages", {
  locs <- tibble(location_id = c("1", "2", "3", "4"),
                 name = c("2025SGMC01", "2025PZB03", "2025PZC03", "not-ours"))
  sel <- select_hydrovu_locations(locs)
  expect_setequal(sel$name, c("2025SGMC01", "2025PZB03", "2025PZC03"))
  expect_named(sel, c("location_id", "name"))
})

test_that("new readings get the same columns, in the same order, as the stored file", {
  stored <- readRDS(test_path("fixtures", "raw_gage_slice.rds")) |> unfactor_hydrovu_strings()
  locs <- stored |> distinct(location_id, name)
  new <- stored |> slice_head(n = 50) |>
    select(location_id, parameter_id, parameter_name, unit_id, timestamp, value)
  out <- hydrovu_transform_new(locs)(new, NULL)
  expect_equal(names(out), names(stored))
  expect_equal(nrow(out), 50)
  expect_equal(out$code, stored$code[1:50])
})

test_that("readings from a location we don't know are dropped, not given NA metadata", {
  stored <- readRDS(test_path("fixtures", "raw_gage_slice.rds")) |> unfactor_hydrovu_strings()
  locs <- stored |> distinct(location_id, name) |> slice(1:2)
  new <- stored |> slice_head(n = 5) |> mutate(location_id = "999") |>
    select(location_id, parameter_id, parameter_name, unit_id, timestamp, value)
  expect_equal(nrow(hydrovu_transform_new(locs)(new, NULL)), 0)
})

# ---- USGS lake level -------------------------------------------------------

usgs_page <- function(times, values, next_href = NULL) {
  feats <- Map(function(t, v) list(properties = list(parameter_code = "62615", time = t,
                                                     value = v, approval_status = "Provisional")),
               times, values)
  links <- if (is.null(next_href)) list() else list(list(rel = "next", href = next_href))
  httr2::response_json(body = list(features = unname(feats), links = links))
}

test_that("USGS pages are followed until there is no next link", {
  seen <- character()
  mock <- function(req) {
    seen <<- c(seen, req$url)
    if (grepl("cursor=2", req$url)) {
      usgs_page("2026-07-01T00:15:00Z", "4.2")
    } else {
      usgs_page("2026-07-01T00:00:00Z", "4.1", next_href = "https://example.org/items?cursor=2")
    }
  }
  out <- httr2::with_mocked_responses(mock, usgs_fetch_continuous(
    as.POSIXct("2026-06-29", tz = "UTC"), as.POSIXct("2026-07-02", tz = "UTC")))
  expect_equal(nrow(out), 2)
  expect_equal(out$value, c("4.1", "4.2"))
  expect_length(seen, 2)
})

test_that("USGS requests have a timeout", {
  timeouts <- NULL
  mock <- function(req) { timeouts <<- c(timeouts, req$options$timeout_ms); usgs_page(character(), character()) }
  httr2::with_mocked_responses(mock, usgs_fetch_continuous(
    as.POSIXct("2026-06-29", tz = "UTC"), as.POSIXct("2026-07-02", tz = "UTC")))
  expect_true(all(timeouts > 0))
})

test_that("a USGS error response is an error, not an empty result", {
  mock <- function(req) httr2::response(status_code = 400L)
  expect_error(httr2::with_mocked_responses(mock, usgs_fetch_continuous(
    as.POSIXct("2026-06-29", tz = "UTC"), as.POSIXct("2026-07-02", tz = "UTC"))))
})

test_that("new lake-level values replace provisional ones; older rows are kept", {
  tz <- "America/Los_Angeles"
  existing <- tibble(name = "USGS 11450000", parm_name = "Lake Level",
                     timestamp = as.POSIXct(c("2026-07-01 00:00", "2026-07-01 00:15"), tz = tz),
                     value = c(4.0, 4.1))
  new <- tibble(name = "USGS 11450000", parm_name = "Lake Level",
                timestamp = as.POSIXct(c("2026-07-01 00:15", "2026-07-01 00:30"), tz = tz),
                value = c(4.15, 4.2))
  out <- merge_lake_level(existing, new)
  expect_equal(out$value, c(4.0, 4.15, 4.2))
  expect_false(anyDuplicated(out[c("name", "timestamp", "parm_name")]) > 0)
  expect_false(is.unsorted(out$timestamp))
  expect_equal(nrow(merge_lake_level(NULL, new)), 2)
})

test_that("the USGS window starts two days before the newest stored reading, never before the start", {
  tz <- "America/Los_Angeles"
  start <- as.POSIXct("2025-12-05", tz = tz)
  existing <- tibble(timestamp = as.POSIXct("2026-07-10 12:00", tz = tz))
  expect_equal(usgs_window(existing, min_start = start)$start, as.POSIXct("2026-07-08 12:00", tz = tz))
  expect_equal(usgs_window(NULL, min_start = start)$start, start)
  old <- tibble(timestamp = as.POSIXct("2025-12-06", tz = tz))
  expect_equal(usgs_window(old, min_start = start)$start, start)
})
