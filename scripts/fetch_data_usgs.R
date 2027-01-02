# scripts/fetch_data_usgs.R
#
# USGS lake-level fetch (site 11450000, Clear Lake at Lakeport) for the
# lightweight public data view. Downloads the stored file from the `data-latest`
# release, appends what USGS has since two days before the newest stored reading
# (new values replace provisional ones), and leaves the result in PUBLISH_DIR for
# scripts/publish_data.sh. It writes nothing else: not `data/`, not the `data`
# branch (the older scripts/fetch_usgs_lake_level.R feeds that branch for the
# deployed app and is left alone until the transition).
#
# A failed request or an empty answer is logged and noted for the run log and leaves the
# stored file as it was; it does not fail the run (scripts/check_freshness.R does that
# if USGS stays away too long). Exit status 1 only without a stored file to extend.
#
# Environment: PUBLISH_DIR, DATA_BASE_URL and FETCH_FRESH as in
# fetch_data_hydrovu.R; API_USGS_PAT is optional and raises the rate limit
# (https://api.waterdata.usgs.gov/signup/).
suppressPackageStartupMessages({
  library(dplyr)
  library(lubridate)
})

source(here::here("global.R"))
source(here::here("pipeline/fetch.R"))

DATA_TZ       <- "America/Los_Angeles"
OUT_DIR       <- Sys.getenv("PUBLISH_DIR", "publish")
DATA_BASE_URL <- Sys.getenv(
  "DATA_BASE_URL",
  "https://github.com/FlowWest/kuhlanapo-gage-dashboard/releases/download/data-latest")
FRESH         <- identical(Sys.getenv("FETCH_FRESH"), "true")
FILE_NAME     <- paste0("usgs_lake_level_", USGS_SITE_ID, ".rds")

main <- function() {
  init_fetch_logging()

  dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)
  path <- file.path(OUT_DIR, FILE_NAME)
  existing <- if (FRESH) {
    logger::log_warn("FETCH_FRESH is set: not loading the stored file")
    NULL
  } else {
    download_release_asset(file.path(DATA_BASE_URL, FILE_NAME), path)
    readRDS(path) |> mutate(timestamp = with_tz(timestamp, DATA_TZ))
  }

  win <- usgs_window(existing)
  logger::log_info("Fetching USGS lake level from ", format(win$start), " to ", format(win$end))
  raw <- tryCatch(usgs_fetch_continuous(win$start, win$end), error = function(e) {
    # Usually a USGS outage. The stored file is published unchanged; the freshness
    # check fails the run if this goes on for too long.
    if (is.null(existing)) stop("USGS request failed and there is no stored file: ", conditionMessage(e), call. = FALSE)
    logger::log_error("USGS request failed: ", conditionMessage(e), "; keeping the stored file")
    add_run_note(paste0("usgs: request failed (", conditionMessage(e), ")"))
    NULL
  })
  if (is.null(raw)) return(0L)

  if (nrow(raw) == 0) {
    if (is.null(existing)) stop("USGS returned no data and there is no stored file")
    logger::log_warn("No new data returned from USGS; the stored file is unchanged")
    add_run_note("usgs: no new data returned")
    return(0L)
  }

  new_data <- raw |>
    transmute(name      = paste("USGS", USGS_SITE_ID),
              timestamp = with_tz(ymd_hms(time), DATA_TZ),
              parm_name = "Lake Level",
              value     = as.numeric(value))
  logger::log_info("Fetched ", nrow(new_data), " records")
  if (min(new_data$timestamp, na.rm = TRUE) > win$start + hours(1)) {
    logger::log_warn("USGS response starts later than the requested start time")
  }

  combined <- merge_lake_level(existing, new_data)
  part <- paste0(path, ".part")
  saveRDS(combined, part)
  file.rename(part, path)
  logger::log_info("Saved ", nrow(combined), " total lake level records to ", path)
  0L
}

run_main(main())
