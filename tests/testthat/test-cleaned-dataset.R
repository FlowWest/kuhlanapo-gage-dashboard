# The cleaned dataset (R25, R26): both variants as columns, readings before the
# deployment dropped, the display start exported as metadata and not applied.

suppressMessages({
  library(dplyr); library(tidyr); library(lubridate); library(janitor)
})
source(test_path("../../global.R"), local = FALSE)
source(test_path("../../pipeline/clean.R"), local = FALSE)

fx <- function(f) readRDS(test_path("fixtures", f))
raw    <- fx("raw_gage_slice.rds")
ll     <- fx("lake_level_slice.rds")
golden <- fx("golden_build_df_pivot.rds")

ts <- prep_hydrovu(raw)
cleaned <- build_cleaned(ts, ll)

smooth_cols <- c(depth = "depth_smooth", gwe_ft_navd88 = "gwe_ft_navd88_smooth",
                 gw_depth_ft = "gw_depth_ft_smooth")

test_that("the unsmoothed columns equal the golden master", {
  expect_equal(cleaned |> select(all_of(names(golden$plain))), golden$plain)
})

test_that("the smoothed columns equal the golden smooth = TRUE output", {
  for (col in names(smooth_cols)) {
    expect_equal(cleaned[[smooth_cols[[col]]]], golden$smooth[[col]], info = col)
  }
})

test_that("smoothing only differs for piezometers, and there it really differs", {
  pz <- cleaned$category == "Piezometer"
  for (col in names(smooth_cols)) {
    expect_equal(cleaned[[smooth_cols[[col]]]][!pz], cleaned[[col]][!pz], info = col)
  }
  expect_gt(sum(abs(cleaned$depth_smooth[pz] - cleaned$depth[pz]), na.rm = TRUE), 0)
  # a gap stays a gap in both variants
  expect_equal(is.na(cleaned$depth_smooth), is.na(cleaned$depth))
})

test_that("the dataset holds both variants and nothing else new", {
  expect_setequal(setdiff(names(cleaned), names(golden$plain)), unname(smooth_cols))
})

# ---- the deployment cutoff -------------------------------------------------

# 21 invalid rows stamped 1970 (as in the real raw data), plus real readings from
# the first days of the network, before the display start.
with_early_rows <- function(ts) {
  one <- ts |> filter(name == "2025SGMC01", parameter_name == "Depth") |> slice(1)
  junk <- one[rep(1, 21), ] |> mutate(timestamp = as.POSIXct("1970-01-01", tz = "UTC") + (0:20) * 900)
  early <- one[rep(1, 3), ] |>
    mutate(timestamp = as.POSIXct("2025-12-03 11:00", tz = "America/Los_Angeles") + (0:2) * 900,
           value = c(0.10, 0.11, 0.12))
  bind_rows(ts, junk, early)
}

test_that("readings stamped before the deployment are dropped", {
  out <- build_cleaned(with_early_rows(ts), ll)
  expect_true(all(out$timestamp >= cleaned_metadata()$deployment_start))
  expect_false(any(year(out$timestamp) == 1970))
})

test_that("real readings from the first days are kept, even before the display start", {
  out <- build_cleaned(with_early_rows(ts), ll)
  early <- out |> filter(code == "MC-01", timestamp < cleaned_metadata()$display_start)
  expect_equal(nrow(early), 3L)
  expect_equal(min(early$timestamp),
               as.POSIXct("2025-12-03 11:00", tz = "America/Los_Angeles"))
})

test_that("apart from the dropped rows, extra early data changes nothing later", {
  out <- build_cleaned(with_early_rows(ts), ll)
  later <- out |> filter(timestamp >= min(cleaned$timestamp))
  expect_equal(later |> select(all_of(names(cleaned))), cleaned)
})

# ---- metadata --------------------------------------------------------------

test_that("the display start is exported as metadata, and not applied by cleaning", {
  meta <- cleaned_metadata()
  expect_equal(meta$display_start,
               as.POSIXct("2025-12-05 08:00", tz = "America/Los_Angeles"))
  expect_equal(meta$deployment_start,
               as.POSIXct("2025-12-03", tz = "America/Los_Angeles"))
  expect_lt(meta$deployment_start, meta$display_start)
  expect_equal(unname(meta$smoothed_columns), unname(smooth_cols))
})

test_that("build_cleaned is build_df_pivot(smooth = TRUE) with the cutoff applied", {
  expect_equal(cleaned, build_df_pivot(ts, ll, smooth = TRUE))   # fixture has no pre-deployment rows
})
