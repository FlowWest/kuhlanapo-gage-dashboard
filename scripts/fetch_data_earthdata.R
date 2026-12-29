# scripts/fetch_data_earthdata.R
#
# NLDAS-2 hourly rainfall for the two sites (KPD, UMC) for the lightweight public data
# view and the Shiny app. Downloads the stored precip_ts.rds from the `data-latest`
# release, appends the hours NASA has published since 48 hours before its newest hour,
# and leaves the result in PUBLISH_DIR for scripts/publish_data.sh. It writes nothing
# else: not `data/`, not the `data` branch (the older scripts/fetch_nldas_giovanni.R
# feeds that branch for the deployed app and is left alone until the transition).
# The helpers are in pipeline/nldas.R.
#
# NLDAS posts about five days late and the service can be down, so a failed request,
# a missing hour or an unreachable service is not fatal: it is logged and noted, and the
# stored file is kept (pipeline/fetch.R, "degrading instead of failing"). It exits 1 only
# without credentials or without a stored file to extend.
#
# Environment: EARTHDATA_USER, EARTHDATA_PASSWORD; PUBLISH_DIR (default publish),
# DATA_BASE_URL (default the data-latest release), RUN_DIR (default run).
suppressPackageStartupMessages({
  library(dplyr)
  library(lubridate)
  library(httr)
})

source(here::here("pipeline/fetch.R"))
source(here::here("pipeline/nldas.R"))

OUT_DIR       <- Sys.getenv("PUBLISH_DIR", "publish")
DATA_BASE_URL <- Sys.getenv(
  "DATA_BASE_URL",
  "https://github.com/FlowWest/kuhlanapo-gage-dashboard/releases/download/data-latest")
FILE_NAME     <- "precip_ts.rds"
MAX_WORKERS   <- 5     # Earthdata allows 5 concurrent connections per account
NLDAS_TIMEOUT_S <- 60

NETRC_PATH  <- tempfile("netrc-")
COOKIE_PATH <- tempfile(fileext = ".cookies")   # shared session cookie, made once

# Earthdata login: netrc plus the redirect handshake. A plain bearer token gets a 401 here.
write_netrc <- function(user, password) {
  writeLines(c("machine urs.earthdata.nasa.gov", paste("login", user), paste("password", password)), NETRC_PATH)
  Sys.chmod(NETRC_PATH, "600")
}

establish_session <- function(probe_dt) {
  res <- GET(nldas_url(probe_dt, 0, 0),
             config(netrc = TRUE, netrc_file = NETRC_PATH, followlocation = TRUE,
                    cookiefile = COOKIE_PATH, cookiejar = COOKIE_PATH),
             timeout(NLDAS_TIMEOUT_S))
  if (status_code(res) != 200) {
    stop("could not start an Earthdata session (HTTP ", status_code(res), "); check EARTHDATA_USER and EARTHDATA_PASSWORD")
  }
  invisible(NULL)
}

# The newest hour NASA has published, from the CMR catalogue.
latest_granule_time <- function() {
  res <- GET("https://cmr.earthdata.nasa.gov/search/granules.json",
             query = list(collection_concept_id = NLDAS_COLLECTION_ID, sort_key = "-start_date", page_size = 1),
             timeout(NLDAS_TIMEOUT_S))
  if (status_code(res) != 200) stop("CMR granule search failed (HTTP ", status_code(res), ")")
  entry <- content(res, "parsed")$feed$entry
  if (length(entry) == 0) stop("CMR returned no granules")
  ymd_hms(entry[[1]]$time_start, tz = "UTC")
}

fetch_one_hour <- function(dt, x_idx, y_idx) {
  # Each call writes cookie updates to its own jar, so parallel workers never race on the shared one.
  jar <- tempfile(fileext = ".cookies")
  on.exit(unlink(jar), add = TRUE)
  res <- GET(nldas_url(dt, x_idx, y_idx),
             config(netrc = TRUE, netrc_file = NETRC_PATH, followlocation = TRUE,
                    cookiefile = COOKIE_PATH, cookiejar = jar),
             timeout(NLDAS_TIMEOUT_S))
  if (status_code(res) != 200) return(NA_real_)
  parse_rainf_ascii(content(res, "text", encoding = "UTF-8"))
}

main <- function() {
  init_fetch_logging()
  user <- Sys.getenv("EARTHDATA_USER"); password <- Sys.getenv("EARTHDATA_PASSWORD")
  if (!nzchar(user) || !nzchar(password)) stop("EARTHDATA_USER and EARTHDATA_PASSWORD must be set")

  dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)
  path <- file.path(OUT_DIR, FILE_NAME)
  download_release_asset(file.path(DATA_BASE_URL, FILE_NAME), path)
  existing <- readRDS(path)

  fetch_new <- function() {
    end_ts <- latest_granule_time()
    win <- nldas_window(existing, end = end_ts)
    if (is.null(win)) {
      logger::log_info("Nothing new: NASA's newest hour is ", format(end_ts), ", which is already stored")
      return(0L)
    }
    hours <- seq(win$start, win$end, by = "1 hour")
    logger::log_info("Fetching ", length(hours), " hours for ", nrow(NLDAS_SITES), " sites, ",
                     format(win$start), " to ", format(win$end))

    write_netrc(user, password)
    on.exit(unlink(NETRC_PATH), add = TRUE)
    establish_session(win$end)
    future::plan(future::multisession, workers = min(MAX_WORKERS, future::availableCores()))
    on.exit(future::plan(future::sequential), add = TRUE)
    res <- nldas_collect(NLDAS_SITES, hours, fetch_one_hour,
                         map_dbl = function(x, f) furrr::future_map_dbl(x, f, .options = furrr::furrr_options(seed = TRUE)))

    if (res$failed > 0L) {
      logger::log_warn(res$failed, " site-hours could not be fetched (they are tried again next run)")
      add_run_note(paste0("nldas: ", res$failed, " site-hours could not be fetched"))
    }
    if (nrow(res$data) == 0L) {
      logger::log_warn("No new NLDAS data came back; the stored file is unchanged")
      return(0L)
    }
    combined <- merge_precip(existing, res$data)
    part <- paste0(path, ".part")
    saveRDS(combined, part)
    file.rename(part, path)
    logger::log_info("Saved ", nrow(combined), " total precipitation records (", nrow(res$data), " fetched) to ", path)
    0L
  }
  tolerate_fetch_error("nldas", fetch_new())
}

run_main(main())
