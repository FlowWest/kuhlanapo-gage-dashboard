# The NLDAS precipitation fetch (pipeline/nldas.R): window, request URL, merging,
# collecting hours with failures tolerated, and the check on the stored file. No
# network: the one-hour request is injected.

suppressMessages({
  library(dplyr); library(lubridate)
})
source(test_path("../../pipeline/fetch.R"), local = FALSE)
source(test_path("../../pipeline/nldas.R"), local = FALSE)
init_fetch_logging(appender = logger::appender_void)

utc <- function(x) as.POSIXct(x, tz = "UTC")

precip_rows <- function(site, from, n, value = 0) {
  ts <- utc(from) + 3600 * (seq_len(n) - 1)
  tibble(site = site, timestamp_utc = ts, precip_mm = value, precip_in = value / 25.4,
         timestamp = with_tz(ts, "America/Los_Angeles"))
}

# ---- the grid and the request -----------------------------------------------------

test_that("the nearest grid cell is found with 0-based OPeNDAP indices", {
  idx <- nldas_nearest_idx(lon = -122.906493, lat = 39.024924)
  # grid lons start at -124.9375 in 0.125 steps, lats at 25.0625
  expect_equal(idx$x, round((-122.906493 - -124.9375) / 0.125))
  expect_equal(idx$y, round((39.024924 - 25.0625) / 0.125))
})

test_that("the request URL names the granule for that hour and the grid cell", {
  url <- nldas_url(utc("2026-12-20 05:00:00"), x_idx = 16, y_idx = 112)
  expect_match(url, "^https://opendap.earthdata.nasa.gov/collections/C2033151148-GES_DISC/granules/")
  expect_match(url, "NLDAS_FORA0125_H.A20261220.0500.020.nc", fixed = TRUE)
  expect_match(url, "Rainf%5B0:1:0%5D%5B112%5D%5B16%5D", fixed = TRUE)
})

test_that("the rainfall value is read from the last line of the ASCII response", {
  txt <- "Dataset {\n Float32 Rainf[time = 1][lat = 1][lon = 1];\n} x;\n---------\nRainf.Rainf, 0.123\n"
  expect_equal(parse_rainf_ascii(txt), 0.123)
  expect_equal(parse_rainf_ascii("a\nRainf.Rainf, 0\n"), 0)
  expect_true(is.na(parse_rainf_ascii("nothing useful")))
})

# ---- the window -------------------------------------------------------------------

test_that("the window starts 48 hours before the newest stored hour, never before the start", {
  existing <- precip_rows("KPD", "2026-12-20 00:00:00", 10)   # newest 2026-12-20 09:00
  w <- nldas_window(existing, end = utc("2026-12-25 12:00:00"))
  expect_equal(w$start, utc("2026-12-18 09:00:00"))
  expect_equal(w$end, utc("2026-12-25 12:00:00"))
  expect_equal(nldas_window(NULL, end = utc("2026-12-25 12:00:00"))$start, NLDAS_MIN_START)
  early <- precip_rows("KPD", "2025-12-01 00:00:00", 5)
  expect_equal(nldas_window(early, end = utc("2026-01-01 00:00:00"))$start, NLDAS_MIN_START)
})

test_that("there is no window when nothing newer than the stored data has been published", {
  existing <- precip_rows("KPD", "2026-12-20 00:00:00", 10)
  expect_null(nldas_window(existing, end = utc("2026-12-18 00:00:00")))
})

# ---- collecting hours, tolerating failures ----------------------------------------

sites <- tibble(id = c("KPD", "UMC"), lat = c(39.0, 39.0), lon = c(-122.9, -122.93))

test_that("hours that fail are dropped and counted, and the rest are kept", {
  hours <- utc("2026-12-20 00:00:00") + 3600 * 0:3
  fetch_hour <- function(dt, x, y) if (dt == hours[2]) NA_real_ else 0.5
  res <- nldas_collect(sites, hours, fetch_hour)
  expect_equal(nrow(res$data), 6L)          # 2 sites x 3 good hours
  expect_equal(res$failed, 2L)              # hour 2 for both sites
  expect_equal(sort(unique(res$data$site)), c("KPD", "UMC"))
  expect_equal(unique(res$data$precip_in), 0.5 / 25.4)
  expect_s3_class(res$data$timestamp, "POSIXct")
  expect_equal(attr(res$data$timestamp, "tzone"), "America/Los_Angeles")
})

test_that("a request that errors counts as a failed hour, not a failed run", {
  hours <- utc("2026-12-20 00:00:00") + 3600 * 0:1
  res <- nldas_collect(sites, hours, function(dt, x, y) stop("HTTP 500"))
  expect_equal(nrow(res$data), 0L)
  expect_equal(res$failed, 4L)
})

# ---- merging ----------------------------------------------------------------------

test_that("merging keeps stored rows, fills the gaps, and has no duplicates", {
  existing <- precip_rows("KPD", "2026-12-20 00:00:00", 4, value = 1)
  new <- bind_rows(precip_rows("KPD", "2026-12-20 02:00:00", 4, value = 9),
                   precip_rows("UMC", "2026-12-20 00:00:00", 2, value = 2))
  out <- merge_precip(existing, new)
  expect_false(anyDuplicated(out[c("site", "timestamp_utc")]) > 0)
  expect_equal(nrow(out), 8L)
  kpd <- out[out$site == "KPD", ]
  expect_equal(kpd$precip_mm[kpd$timestamp_utc == utc("2026-12-20 03:00:00")], 1)   # stored value kept
  expect_equal(kpd$precip_mm[kpd$timestamp_utc == utc("2026-12-20 05:00:00")], 9)   # gap filled
  expect_equal(out$site, sort(out$site))
  expect_equal(nrow(merge_precip(NULL, new)), nrow(new))
})

# ---- the check on the stored file ------------------------------------------------

test_that("a good precipitation file passes, with or without a previous one", {
  p <- bind_rows(precip_rows("KPD", "2026-12-20 00:00:00", 5), precip_rows("UMC", "2026-12-20 00:00:00", 5))
  expect_true(validate_precip(p, previous = NULL, now = utc("2026-12-25 00:00:00")))
  expect_true(validate_precip(p, previous = p[1:6, ], now = utc("2026-12-25 00:00:00")))
})

fails_precip <- function(expr, pattern) {
  err <- tryCatch({ expr; NULL }, pipeline_validation_error = function(e) e)
  expect_false(is.null(err))
  expect_match(conditionMessage(err), pattern, ignore.case = TRUE)
}

test_that("a bad precipitation file is refused, saying why", {
  p <- precip_rows("KPD", "2026-12-20 00:00:00", 5)
  now <- utc("2026-12-25 00:00:00")
  fails_precip(validate_precip(select(p, -precip_mm), now = now), "precip_mm")
  fails_precip(validate_precip(bind_rows(p, p[1, ]), now = now), "duplicate")
  fails_precip(validate_precip(mutate(p, precip_mm = NA_real_), now = now), "NA|missing")
  fails_precip(validate_precip(mutate(p, precip_mm = -1), now = now), "negative")
  fails_precip(validate_precip(p[0, ], now = now), "no rows")
  fails_precip(validate_precip(p, now = utc("2026-12-01 00:00:00")), "future")
})

test_that("a precipitation file that has lost stored hours is refused", {
  prev <- precip_rows("KPD", "2026-12-20 00:00:00", 10)
  fails_precip(validate_precip(prev[1:6, ], previous = prev, now = utc("2026-12-25 00:00:00")),
               "missing|lost")
})
