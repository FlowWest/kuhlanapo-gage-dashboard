# Golden master for the cleaning pipeline: build_df_pivot() on a fixed slice of raw
# data must keep producing the saved output, for both smooth = FALSE and TRUE.
# The slice and the saved output come from tests/make_fixtures.R.
# A failure here means published numbers would change; only regenerate the fixture
# on purpose (see the script's header).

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

test_that("fixture covers the situations the cleaning has to handle", {
  p <- golden$plain
  # a stream gage that goes from flowing to dry
  for (g in c("MC-01", "MC-03")) {
    d <- p$depth[p$code == g]
    expect_true(any(d > 0, na.rm = TRUE), info = paste(g, "has flow"))
    expect_true(any(d == 0, na.rm = TRUE), info = paste(g, "has dry readings"))
  }
  # a well that goes dry: depth masked, no groundwater elevation
  c3 <- p[p$code == "PZ-C3", ]
  expect_gt(sum(is.na(c3$depth)), 100)
  expect_true(all(is.na(c3$gwe_ft_navd88[is.na(c3$depth)])))
  # a piezometer whose own barometric channel has a gap (filled from the BaroTroll)
  expect_gt(sum(is.na(p$baro[p$code == "PZ-B4"])), 0)
  # a reading removed around a troll being pulled
  expect_gt(sum(is.na(p$depth[p$code == "PZ-B4"])), 0)
  # a wet control well with no missing depth
  expect_false(anyNA(p$depth[p$code == "PZ-B2"]))
})

test_that("build_df_pivot(smooth = FALSE) matches the golden master", {
  expect_equal(build_df_pivot(ts, ll, smooth = FALSE), golden$plain)
})

# smooth = TRUE keeps the original columns and adds the smoothed ones next to them
test_that("build_df_pivot(smooth = TRUE) has the original columns and the smoothed ones", {
  out <- build_df_pivot(ts, ll, smooth = TRUE)
  expect_equal(out[names(golden$plain)], golden$plain)
  expect_equal(setdiff(names(out), names(golden$plain)), unname(SMOOTHED_COLUMNS))
  for (col in names(SMOOTHED_COLUMNS)) {
    expect_equal(out[[SMOOTHED_COLUMNS[[col]]]], golden$smooth[[col]], info = col)
  }
})

test_that("use_smoothed() turns that into the smooth = TRUE golden master", {
  expect_equal(use_smoothed(build_df_pivot(ts, ll, smooth = TRUE)), golden$smooth)
})

test_that("smoothing changes only piezometer depth", {
  p <- golden$plain; s <- golden$smooth
  expect_equal(p[p$category == "Stage Gage", ], s[s$category == "Stage Gage", ])
  expect_false(isTRUE(all.equal(p$depth[p$category == "Piezometer"],
                                s$depth[s$category == "Piezometer"])))
})
