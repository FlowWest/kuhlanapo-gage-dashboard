# scripts/fetch_data_hydrovu.R
#
# HydroVu fetch for the lightweight public data view. Downloads the stored
# raw file from the `data-latest` release, appends what HydroVu has since the last
# reading (every gage and piezometer), and leaves the result in PUBLISH_DIR for
# scripts/publish_data.sh to validate and publish. It writes nothing else: not
# `data/`, not the `data` branch (the older scripts/fetch_hydrovu.R feeds that
# branch for the deployed app and is left alone until the transition).
#
# Locations that cannot be fetched are logged, noted for the run log and left as they
# were (each is tried again from its own newest stored reading on the next run); that
# does not fail the run, and neither does HydroVu being unreachable. Whether the data
# has fallen too far behind is judged by scripts/check_freshness.R. Exit status 1 only
# without credentials or without a stored file to extend (pipeline/fetch.R, "degrading
# instead of failing").
#
# Environment:
#   HYDROVU_CLIENT_ID, HYDROVU_CLIENT_SECRET  required
#   PUBLISH_DIR      where the file is written (default "publish")
#   DATA_BASE_URL    where the stored file is downloaded from (default: the
#                    data-latest release of this repo)
#   FETCH_FRESH=true ignore the stored file and fetch FRESH_START_DAYS of history
#                    (first run only; otherwise a missing stored file is an error)
suppressPackageStartupMessages({
  library(rhydrovu)
  library(dplyr)
  library(lubridate)
})

source(here::here("global.R"))
source(here::here("pipeline/fetch.R"))

OUT_DIR       <- Sys.getenv("PUBLISH_DIR", "publish")
DATA_BASE_URL <- Sys.getenv(
  "DATA_BASE_URL",
  "https://github.com/FlowWest/kuhlanapo-gage-dashboard/releases/download/data-latest")
FRESH         <- identical(Sys.getenv("FETCH_FRESH"), "true")
FILE_NAME     <- "gage_data.rds"

# Safety overlap when appending (prevents boundary misses)
OVERLAP_DAYS     <- 2
# Lookback for locations with no existing data
FRESH_START_DAYS <- 14

main <- function() {
  init_fetch_logging()
  set_fetch_timeout()
  if (!nzchar(Sys.getenv("HYDROVU_CLIENT_ID")) || !nzchar(Sys.getenv("HYDROVU_CLIENT_SECRET"))) {
    stop("HYDROVU_CLIENT_ID and HYDROVU_CLIENT_SECRET must be set")
  }

  dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)
  path <- file.path(OUT_DIR, FILE_NAME)
  if (FRESH) {
    logger::log_warn("FETCH_FRESH is set: not loading the stored file")
  } else {
    download_release_asset(file.path(DATA_BASE_URL, FILE_NAME), path)
  }

  fetch_new <- function() {
    con  <- hv_connect()
    locs <- select_hydrovu_locations(hv_locations(con))
    absent <- setdiff(sensors$name, locs$name)
    if (length(absent) > 0) {
      logger::log_warn("Not found in HydroVu: ", paste(absent, collapse = ", "))
    }
    logger::log_info("Fetching ", nrow(locs), " locations")

    res <- collect_fetch_failures(
      hv_sync_file(con, path, locs,
                   overlap_days     = OVERLAP_DAYS,
                   fresh_start_days = FRESH_START_DAYS,
                   start_fresh      = FRESH,
                   transform_new    = hydrovu_transform_new(locs),
                   arrange_by       = c("name", "timestamp"))
    )
    log_fetch_summary(res$failures, nrow(locs))
    note <- fetch_note("hydrovu", res$failures, nrow(locs))
    if (!is.null(note)) add_run_note(note)
    0L
  }
  # Locations that cannot be fetched keep their stored readings and are tried again next
  # run (each location's window starts at its own newest stored reading).
  tolerate_fetch_error("hydrovu", fetch_new())
}

run_main(main())
