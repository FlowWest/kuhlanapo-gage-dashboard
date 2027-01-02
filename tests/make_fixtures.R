# Rebuild the golden-master fixture for test-clean-golden.R.
# Run from the repo root: Rscript tests/make_fixtures.R
# Needs the full raw data in data/ (data/gage_data.rds, data/usgs_lake_level_11450000.rds).
# Only re-run this on purpose: it redefines what "unchanged cleaning" means.
suppressMessages({library(dplyr); library(tidyr); library(lubridate); library(janitor)})
source("global.R")

tz <- "America/Los_Angeles"
# 2026-05-14 to 2026-07-25: MC-01 and MC-03 go from flowing to dry (May 20-23), PZ-C3 goes
# dry (July 17 onward). PZ-B4 has a gap in its own barometric channel (filled from the
# BaroTroll). PZ-B2 is a wet control well. 2025BAROK01 is the shared BaroTroll.
from <- as.POSIXct("2026-05-14", tz = tz)
to   <- as.POSIXct("2026-07-26", tz = tz)
devices <- c("2025BAROK01", "2025PZB02", "2025PZB04", "2025PZC03",
             "2025SGMC01", "2025SGMC01_VL", "2025SGMC03", "2025SGMC03_VL")

raw <- readRDS("data/gage_data.rds")
raw <- raw |>
  filter(name %in% devices, timestamp >= from, timestamp < to,
         parameter_name %in% c("Depth", "Temperature", "Baro", "Pressure")) |>
  factor_hydrovu_strings()
ll <- readRDS("data/usgs_lake_level_11450000.rds") |>
  filter(timestamp >= from, timestamp < to)

ts <- prep_hydrovu(raw)
golden <- list(
  plain  = build_df_pivot(ts, ll, smooth = FALSE),
  smooth = build_df_pivot(ts, ll, smooth = TRUE)
)

out <- "tests/testthat/fixtures"
saveRDS(raw, file.path(out, "raw_gage_slice.rds"), compress = "xz")
saveRDS(ll, file.path(out, "lake_level_slice.rds"), compress = "xz")
saveRDS(golden, file.path(out, "golden_build_df_pivot.rds"), compress = "xz")
cat("rows raw/plain/smooth:", nrow(raw), nrow(golden$plain), nrow(golden$smooth), "\n")
print(file.info(list.files(out, full.names = TRUE))[, "size", drop = FALSE])
