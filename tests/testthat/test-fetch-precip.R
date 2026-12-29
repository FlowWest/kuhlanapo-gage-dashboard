# pipeline/fetch_precip.R. No network: HTTP is injected.
suppressMessages({
  library(dplyr); library(lubridate)
})
source(test_path("../../pipeline/fetch.R"), local = FALSE)
source(test_path("../../pipeline/fetch_precip.R"), local = FALSE)
init_fetch_logging(appender = logger::appender_void)

utc <- function(x) ymd_hm(x)

test_that("6-hour period ends start after `start` and stop at `now`", {
  p <- cnrfc_periods(utc("2026-12-01 00:00"), utc("2026-12-01 13:00"))
  expect_equal(p, utc(c("2026-12-01 06:00", "2026-12-01 12:00")))
  expect_length(cnrfc_periods(utc("2026-12-01 00:00"), utc("2026-12-01 05:00")), 0)
})

test_that("a gap older than the overlap is fetched again", {
  expected <- utc("2026-12-01 00:00") + days(0:9)
  stored <- tidyr::expand_grid(timestamp = expected[-3], site = PRECIP_SITES$site)
  want <- precip_wanted(stored, expected, overlap_days = 2, now = utc("2026-12-10 01:00"))
  expect_equal(want, expected[c(3, 9, 10)])
})

test_that("new rows replace stored ones", {
  old <- tibble(site = "UMC", timestamp = utc("2026-12-01 00:00"), precip_in = 1)
  expect_equal(merge_precip(old, mutate(old, precip_in = 2))$precip_in, 2)
})

test_that("the file URL is named by the UTC period end", {
  expect_match(cnrfc_url(utc("2026-12-26 12:00")),
               "/2026/Dec/netcdfqpe/qpe.20261226_1200.nc.gz$")
})

test_that("the last 18:00 file of a month is in the next month's folder", {
  expect_match(cnrfc_url(utc("2026-12-31 18:00")), "/2027/Jan/netcdfqpe/qpe.20261231_1800")
  expect_match(cnrfc_url(utc("2026-12-31 12:00")), "/2026/Dec/")
})

test_that("the site falls in the expected HRAP cell", {
  cell <- hrap_cell(-122.934703, 38.995516, c(-61, 234))
  expect_equal(unname(cell[1, ]), c(96, 235))
})

test_that("a recent 404 is not a failure, an old one is", {
  get404 <- function(url, dest) 404L
  now <- utc("2026-12-29 12:00")
  expect_null(cnrfc_fetch_period(utc("2026-12-29 06:00"), now, get = get404))
  expect_error(cnrfc_fetch_period(utc("2026-12-01 06:00"), now, get = get404), "HTTP 404")
})

test_that("unanalyzed hours are left out", {
  json <- '{"data":[{"valid_utc":"2026-12-26T06:00Z","hourly_precip_in":0.2},
                    {"valid_utc":"2026-12-26T07:00Z","hourly_precip_in":null}]}'
  out <- parse_stage4(json, "UMC", now = utc("2026-12-29 00:00"))
  expect_equal(out$precip_in, 0.2)
})

test_that("one failed item is counted and the others are kept", {
  res <- fetch_each(1:3, function(i) if (i == 2) stop("boom") else tibble(i = i))
  expect_equal(res$data$i, c(1L, 3L))
  expect_length(res$failed, 1)
})
