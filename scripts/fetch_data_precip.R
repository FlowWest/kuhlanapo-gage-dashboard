# scripts/fetch_data_precip.R
#
# DRAFT. Precipitation fetch: CNRFC 6-hour gridded QPE and NCEP Stage IV hourly,
# at the same two points as the NLDAS series. Downloads each stored file from the
# `data-latest` release, fetches whatever is missing since 2025-10-01 (start of
# water year 2026) plus the newest few days, and leaves the results in
# PUBLISH_DIR for scripts/publish_data.sh. It writes nothing else: not `data/`,
# not the `data` branch, and not the NLDAS precipitation file.
#
# Exit status: non-zero if any request failed. What did arrive is still saved.
#
# Environment: PUBLISH_DIR and DATA_BASE_URL as in fetch_data_hydrovu.R;
# FETCH_FRESH=true ignores the stored files and backfills everything (needed for
# the first run; about 2,700 requests).
suppressPackageStartupMessages({
  library(dplyr)
  library(lubridate)
})

source(here::here("pipeline/fetch.R"))
source(here::here("pipeline/fetch_precip.R"))

OUT_DIR       <- Sys.getenv("PUBLISH_DIR", "publish")
DATA_BASE_URL <- Sys.getenv(
  "DATA_BASE_URL",
  "https://github.com/FlowWest/kuhlanapo-gage-dashboard/releases/download/data-latest")
FRESH         <- identical(Sys.getenv("FETCH_FRESH"), "true")
CNRFC_FILE    <- "precip_cnrfc_6h.rds"
STAGE4_FILE   <- "precip_stage4_1h.rds"

load_stored <- function(file_name) {
  if (FRESH) return(NULL)
  path <- file.path(OUT_DIR, file_name)
  download_release_asset(file.path(DATA_BASE_URL, file_name), path)
  readRDS(path)
}

save_merged <- function(existing, new, file_name) {
  combined <- merge_precip(existing, new)
  if (nrow(combined) == 0) stop("No data and no stored file for ", file_name)
  path <- file.path(OUT_DIR, file_name)
  part <- paste0(path, ".part")
  saveRDS(combined, part)
  file.rename(part, path)
  logger::log_info("Saved ", nrow(combined), " records to ", path, ", newest ",
                   format(max(combined$timestamp), usetz = TRUE))
}

main <- function() {
  init_fetch_logging()
  dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)
  now <- Sys.time()

  cnrfc <- load_stored(CNRFC_FILE)
  periods <- precip_wanted(cnrfc, cnrfc_periods(PRECIP_START, now), CNRFC_OVERLAP_DAYS, now)
  logger::log_info("Fetching ", length(periods), " CNRFC 6-hour files")
  res_c <- fetch_each(periods, function(t) cnrfc_fetch_period(t, now))
  save_merged(cnrfc, res_c$data, CNRFC_FILE)

  stage4 <- load_stored(STAGE4_FILE)
  all_hours <- seq(PRECIP_START, floor_date(now - hours(3), "hour"), by = "hour")
  dates <- stage4_dates(precip_wanted(stage4, all_hours, STAGE4_OVERLAP_DAYS, now))
  logger::log_info("Fetching ", length(dates), " days of Stage IV")
  res_s <- fetch_each(dates, function(d) stage4_fetch_day(d, now = now))
  save_merged(stage4, res_s$data, STAGE4_FILE)

  n_failed <- length(res_c$failed) + length(res_s$failed)
  if (n_failed > 0) logger::log_error(n_failed, " requests failed")
  as.integer(n_failed > 0)
}

run_main(main())
