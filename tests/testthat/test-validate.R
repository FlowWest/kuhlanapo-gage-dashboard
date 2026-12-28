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

# ---- the time index against the last published data -------------------------

# every (code, timestamp) that was published must still be there; the data may only grow

test_that("losing half the readings fails, naming where they were", {
  smaller <- cleaned |> slice_head(n = round(nrow(cleaned) * 0.5))
  fails(validate_cleaned(smaller, previous = cleaned, now = now), "previously published")
})

test_that("a single missing reading in the middle of the record fails, with its site and time", {
  victim <- cleaned |> filter(code == "PZ-B4") |> slice(500)
  one_less <- anti_join(cleaned, victim[c("code", "timestamp")], by = c("code", "timestamp"))
  expect_equal(nrow(one_less), nrow(cleaned) - 1L)
  fails(validate_cleaned(one_less, previous = cleaned, now = now), "PZ-B4")
  fails(validate_cleaned(one_less, previous = cleaned, now = now),
        format(victim$timestamp, "%Y-%m-%d", tz = "America/Los_Angeles"))
})

test_that("a shift in timestamps fails even though the row count is unchanged", {
  shifted <- cleaned |> mutate(timestamp = if_else(code == "MC-01", timestamp + minutes(15), timestamp))
  expect_equal(nrow(shifted), nrow(cleaned))
  fails(validate_cleaned(shifted, previous = cleaned, now = now), "MC-01")
})

test_that("lost history fails even when new rows keep the count up", {
  previous <- cleaned |> filter(timestamp < max(timestamp) - days(3))
  victim <- previous |> filter(code == "PZ-B4") |> slice(300)
  replaced <- cleaned |> anti_join(victim[c("code", "timestamp")], by = c("code", "timestamp"))
  expect_gt(nrow(replaced), nrow(previous))
  fails(validate_cleaned(replaced, previous = previous, now = now), "PZ-B4")
})

test_that("a tolerance for lost readings can be set, and is zero by default", {
  # about 1% of interior rows removed; every site keeps its last reading
  slightly <- cleaned |> group_by(code) |> slice(-seq(2, n() - 1, by = 100)) |> ungroup()
  fails(validate_cleaned(slightly, previous = cleaned, now = now), "previously published")
  expect_no_error(validate_cleaned(slightly, previous = cleaned, now = now, max_lost = 0.05))
  fails(validate_cleaned(slightly, previous = cleaned, now = now, max_lost = 0.001), "previously published")
})

test_that("an older latest reading than the last published data fails, overall and per site", {
  # drop the last day of one site only: few rows, but that site's latest reading goes back
  last_day <- max(cleaned$timestamp[cleaned$code == "MC-01"]) - days(1)
  stale <- cleaned |> filter(!(code == "MC-01" & timestamp > last_day))
  fails(validate_cleaned(stale, previous = cleaned, now = now, max_lost = 1), "older \\(or missing\\).*MC-01")
  # and the whole dataset ending earlier
  fails(validate_cleaned(filter(cleaned, timestamp < max(timestamp) - days(2)),
                         previous = cleaned, now = now, max_lost = 1), "latest reading")
})

test_that("a previous dataset that can't be compared fails rather than being skipped", {
  fails(validate_cleaned(cleaned, previous = select(cleaned, -code), now = now), "last published data.*code")
})

# ---- duplicates --------------------------------------------------------------

test_that("two readings for the same site and time fail", {
  dup <- bind_rows(cleaned, slice(cleaned, 10))
  fails(validate_cleaned(dup, now = now), "duplicate")
})

# ---- values that turn into NA ------------------------------------------------

test_that("values that were present and are now NA fail, naming the column and site", {
  idx <- which(cleaned$code == "PZ-B2" & !is.na(cleaned$gwe_ft_navd88))
  holed <- cleaned
  holed$gwe_ft_navd88[idx[seq(1, length(idx), by = 10)]] <- NA        # 10% of that site's values
  fails(validate_cleaned(holed, previous = cleaned, now = now), "gwe_ft_navd88.*PZ-B2")
})

test_that("a few new NAs are within the tolerance, which can be tightened", {
  idx <- which(cleaned$code == "PZ-B2" & !is.na(cleaned$gwe_ft_navd88))
  few <- cleaned
  few$gwe_ft_navd88[idx[1:3]] <- NA                                    # a handful of ~thousands
  expect_no_error(validate_cleaned(few, previous = cleaned, now = now))
  fails(validate_cleaned(few, previous = cleaned, now = now, max_new_na = 0), "gwe_ft_navd88.*PZ-B2")
})

test_that("NAs in rows that are new since the last published data are not counted", {
  previous <- cleaned |> filter(timestamp < max(timestamp) - days(3))
  all_na_new <- cleaned |> mutate(depth = if_else(timestamp >= max(previous$timestamp) + minutes(1), NA_real_, depth))
  expect_no_error(validate_cleaned(all_na_new, previous = previous, now = now))
})

test_that("a column that the last published data did not have is not compared", {
  expect_no_error(validate_cleaned(cleaned, previous = select(cleaned, -depth_smooth), now = now))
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

test_that("raw data that lost readings compared with what was stored fails", {
  fails(validate_raw(slice_head(raw, n = round(nrow(raw) * 0.5)), previous = raw, now = now), "previously published")
  expect_true(validate_raw(raw, previous = raw, now = now))
  one_less <- raw[-1000, ]
  fails(validate_raw(one_less, previous = raw, now = now), "missing")
})

test_that("raw readings shifted in time fail even though the row count is unchanged", {
  shifted <- raw |> mutate(timestamp = if_else(row_number() %% 50 == 0, timestamp + minutes(1), timestamp))
  expect_equal(nrow(shifted), nrow(raw))
  fails(validate_raw(shifted, previous = raw, now = now), "missing")
})

test_that("raw data that has only grown passes, and factor-typed stored data compares fine", {
  previous <- raw |> filter(timestamp < max(timestamp) - days(3))
  expect_true(validate_raw(raw, previous = previous, now = now))
  expect_true(validate_raw(raw, previous = factor_hydrovu_strings(previous), now = now))
})

test_that("a duplicated raw reading fails", {
  fails(validate_raw(bind_rows(raw, slice(raw, 5)), now = now), "duplicate")
})

test_that("raw values that were present and are now NA fail", {
  holed <- raw
  holed$value[seq(1, nrow(holed), by = 10)] <- NA
  fails(validate_raw(holed, previous = raw, now = now), "value")
})
