# Fail-closed validation of the fetched and the cleaned data (R34, R29): one
# bad-input case per check, plus passing cases. A failure is a classed error.

suppressMessages({
  library(dplyr); library(tidyr); library(lubridate); library(janitor)
})
source(test_path("../../global.R"), local = FALSE)
source(test_path("../../pipeline/clean.R"), local = FALSE)
source(test_path("../../pipeline/validate.R"), local = FALSE)

fx <- function(f) readRDS(test_path("fixtures", f))
raw <- fx("raw_gage_slice.rds")
ll  <- fx("lake_level_slice.rds")
cleaned <- build_cleaned(prep_hydrovu(raw), ll)
now <- as.POSIXct("2026-07-26 08:00", tz = "America/Los_Angeles")   # just after the fixture window

# the expression must signal a pipeline_validation_error whose message matches
fails <- function(expr, pattern) {
  err <- tryCatch({ expr; NULL }, error = identity)
  expect_s3_class(err, "pipeline_validation_error")
  expect_match(conditionMessage(err), pattern)
}

# ---- the cleaned dataset ---------------------------------------------------

test_that("a good cleaned dataset passes, with and without a previous one", {
  expect_no_error(validate_cleaned(cleaned, previous = NULL, now = now))
  expect_no_error(validate_cleaned(cleaned, previous = cleaned, now = now))
  expect_true(validate_cleaned(cleaned, previous = cleaned, now = now))
})

test_that("it also passes when the new data has grown", {
  previous <- cleaned |> filter(timestamp < max(timestamp) - days(3))
  expect_no_error(validate_cleaned(cleaned, previous = previous, now = now))
})

test_that("a missing required column fails and is named", {
  fails(validate_cleaned(select(cleaned, -gwe_ft_navd88_smooth), now = now), "gwe_ft_navd88_smooth")
  fails(validate_cleaned(select(cleaned, -timestamp), now = now), "timestamp")
})

test_that("a column of the wrong type fails and is named", {
  fails(validate_cleaned(mutate(cleaned, timestamp = as.character(timestamp)), now = now), "timestamp")
  fails(validate_cleaned(mutate(cleaned, depth = as.character(depth)), now = now), "depth")
})

test_that("timestamps before the deployment fail", {
  early <- cleaned |> slice(1) |> mutate(timestamp = as.POSIXct("1970-01-01", tz = "UTC"))
  fails(validate_cleaned(bind_rows(cleaned, early), now = now), "before the deployment")
})

test_that("timestamps in the future fail", {
  late <- cleaned |> slice(1) |> mutate(timestamp = now + days(30))
  fails(validate_cleaned(bind_rows(cleaned, late), now = now), "in the future")
})

test_that("an empty dataset fails", {
  fails(validate_cleaned(cleaned[0, ], now = now), "no rows")
})

test_that("a sharp drop in row count compared with the last published data fails", {
  smaller <- cleaned |> slice_head(n = round(nrow(cleaned) * 0.5))
  fails(validate_cleaned(smaller, previous = cleaned, now = now), "row count")
})

test_that("a small drop within the tolerance passes", {
  # about 1% of interior rows removed; every site keeps its last reading
  slightly <- cleaned |> group_by(code) |> slice(-seq(2, n() - 1, by = 100)) |> ungroup()
  expect_no_error(validate_cleaned(slightly, previous = cleaned, now = now, max_row_drop = 0.05))
})

test_that("an older latest reading than the last published data fails, overall and per site", {
  # drop the last day of one site only: few rows, but that site's latest reading goes back
  last_day <- max(cleaned$timestamp[cleaned$code == "MC-01"]) - days(1)
  stale <- cleaned |> filter(!(code == "MC-01" & timestamp > last_day))
  fails(validate_cleaned(stale, previous = cleaned, now = now), "MC-01")
  # and the whole dataset ending earlier
  fails(validate_cleaned(filter(cleaned, timestamp < max(timestamp) - days(2)),
                         previous = cleaned, now = now, max_row_drop = 0.5), "latest reading")
})

test_that("all the failures are reported together, in a condition that carries them", {
  bad <- cleaned |> select(-depth) |> mutate(timestamp = as.character(timestamp))
  err <- tryCatch(validate_cleaned(bad, now = now), pipeline_validation_error = identity)
  expect_s3_class(err, "pipeline_validation_error")
  expect_gte(length(err$failures), 2L)
  expect_match(conditionMessage(err), "depth")
  expect_match(conditionMessage(err), "timestamp")
})

# ---- the fetched (raw) data ------------------------------------------------

test_that("good raw data passes, including the 1970-stamped rows cleaning drops", {
  expect_true(validate_raw(raw, now = now))
  junk <- raw |> slice(1) |> mutate(timestamp = as.POSIXct("1970-01-01", tz = "UTC"))
  expect_no_error(validate_raw(bind_rows(raw, junk), now = now))
})

test_that("raw data with a missing column, wrong type, no rows or future readings fails", {
  fails(validate_raw(select(raw, -parameter_name), now = now), "parameter_name")
  fails(validate_raw(mutate(raw, value = as.character(value)), now = now), "value")
  fails(validate_raw(mutate(raw, timestamp = as.character(timestamp)), now = now), "timestamp")
  fails(validate_raw(raw[0, ], now = now), "no rows")
  late <- raw |> slice(1) |> mutate(timestamp = now + days(30))
  fails(validate_raw(bind_rows(raw, late), now = now), "in the future")
})

test_that("raw data that lost rows compared with what was stored fails", {
  fails(validate_raw(slice_head(raw, n = round(nrow(raw) * 0.5)), previous = raw, now = now), "row count")
  expect_true(validate_raw(raw, previous = raw, now = now))
})
