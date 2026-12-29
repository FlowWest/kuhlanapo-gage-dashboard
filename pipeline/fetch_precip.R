# Helpers for scripts/fetch_data_precip.R: CNRFC 6-hour gridded QPE and NCEP
# Stage IV hourly precipitation at the two NLDAS point locations. Needs dplyr,
# lubridate and pipeline/fetch.R sourced first.
#
# Both are gridded estimates, not measurements at the site.
#   CNRFC    ~4.8 km HRAP grid, gauge and terrain based, one file per 6 hours
#   Stage IV hourly, read through the Iowa Environmental Mesonet IEMRE service
#            (0.125 degree grid). Recent values are preliminary and may be revised.
# `timestamp` is the period END for CNRFC and IEMRE's `valid_utc` for Stage IV.

PRECIP_SITES <- tibble::tribble(
  ~site, ~lat,      ~lon,
  "KPD", 39.024924, -122.906493,
  "UMC", 38.995516, -122.934703
)

PRECIP_TZ    <- "America/Los_Angeles"
PRECIP_START <- as.POSIXct("2025-10-01 00:00:00", tz = PRECIP_TZ)

CNRFC_BASE_URL <- "https://www.cnrfc.noaa.gov/archive"
IEMRE_BASE_URL <- "https://mesonet.agron.iastate.edu/iemre/hourly"

# Newest data may still be revised, so it is fetched again on every run
CNRFC_OVERLAP_DAYS  <- 2
STAGE4_OVERLAP_DAYS <- 5
# A 6-hour file younger than this that is not there yet is normal, not a failure
CNRFC_LATENCY_H <- 24

# ---- what to fetch -----------------------------------------------------------

# Every time step that is not stored for all sites, plus the last
# `overlap_days`. Asking for what is missing (not just what is newer than the
# newest row) means a failed request is picked up by a later run.
precip_wanted <- function(existing, expected, overlap_days, now) {
  stored <- if (is.null(existing)) expected[0] else {
    n <- count(existing, timestamp)
    n$timestamp[n$n >= nrow(PRECIP_SITES)]
  }
  expected[!(as.numeric(expected) %in% as.numeric(stored)) |
             expected > now - days(overlap_days)]
}

# Period ends (UTC) of the 6-hour files
cnrfc_periods <- function(start, now) {
  first <- ceiling_date(with_tz(start, "UTC"), "6 hours", change_on_boundary = TRUE)
  last <- floor_date(with_tz(now, "UTC"), "6 hours")
  if (first > last) return(first[0])
  seq(first, last, by = "6 hours")
}

# New rows win
merge_precip <- function(existing, new) {
  bind_rows(new, existing) |>
    distinct(site, timestamp, .keep_all = TRUE) |>
    arrange(site, timestamp)
}

# ---- CNRFC -------------------------------------------------------------------

cnrfc_url <- function(period_end, base_url = CNRFC_BASE_URL) {
  t <- with_tz(period_end, "UTC")
  # the folder is the month 6 hours after the period end, so the 18:00 file of a
  # month's last day is filed under the next month
  folder <- t + hours(6)
  paste0(base_url, "/", year(folder), "/", month.abb[month(folder)], "/netcdfqpe/qpe.",
         format(t, "%Y%m%d_%H%M"), ".nc.gz")
}

# Column and row (from the south) of each point in a CNRFC grid. The grid is the
# NWS HRAP polar stereographic grid; `origin` is the HRAP coordinate of its
# first point.
hrap_cell <- function(lon, lat, origin) {
  xy <- sf::sf_project("+proj=longlat +R=6371200",
                       "+proj=stere +lat_0=90 +lat_ts=60 +lon_0=-105 +R=6371200 +units=m",
                       cbind(lon, lat))
  cbind(col = floor(xy[, 1] / 4762.5 + 401 - origin[1]) + 1,
        row = floor(xy[, 2] / 4762.5 + 1601 - origin[2]) + 1)
}

read_cnrfc_file <- function(gz_path, sites = PRECIP_SITES) {
  con <- gzfile(gz_path, "rb")
  bytes <- readBin(con, "raw", n = 5e7)
  close(con)
  nc_path <- tempfile(fileext = ".nc")
  on.exit(unlink(nc_path))
  writeBin(bytes, nc_path)
  nc <- ncdf4::nc_open(nc_path)
  on.exit(ncdf4::nc_close(nc), add = TRUE, after = FALSE)
  cell <- hrap_cell(sites$lon, sites$lat,
                    ncdf4::ncatt_get(nc, "qpe_grid", "domainOrigin")$value)
  # ncdf4 prints warnings about the file's unlabeled dimensions
  invisible(utils::capture.output(grid <- ncdf4::ncvar_get(nc, "qpe_grid")))
  value <- as.numeric(grid[cell])
  tibble::tibble(site = sites$site, precip_in = if_else(value < 0, NA_real_, value))
}

# One row per site; NULL if the file is not published yet
cnrfc_fetch_period <- function(period_end, now = Sys.time(),
                               get = http_get_to_file, read = read_cnrfc_file) {
  gz <- tempfile(fileext = ".nc.gz")
  on.exit(unlink(gz))
  url <- cnrfc_url(period_end)
  status <- get(url, gz)
  if (status == 404L && period_end > now - hours(CNRFC_LATENCY_H)) return(NULL)
  if (status != 200L) stop("HTTP ", status, " from ", url, call. = FALSE)
  read(gz) |>
    filter(!is.na(precip_in)) |>
    mutate(timestamp = with_tz(period_end, PRECIP_TZ), period_h = 6, source = "CNRFC QPE")
}

# ---- Stage IV ----------------------------------------------------------------

# IEMRE files its hours by US Central date
stage4_dates <- function(times) {
  sort(unique(as.Date(format(times, "%Y-%m-%d", tz = "America/Chicago"))))
}

parse_stage4 <- function(json, site, now = Sys.time()) {
  x <- jsonlite::fromJSON(json)$data
  tibble::tibble(site = site,
                 timestamp = with_tz(ymd_hm(x$valid_utc), PRECIP_TZ),
                 precip_in = as.numeric(x$hourly_precip_in),
                 period_h = 1,
                 source = "Stage IV") |>
    # hours not analyzed yet must stay missing, so that they are asked for again
    filter(!is.na(precip_in), timestamp < now - hours(2))
}

stage4_fetch_day <- function(date, sites = PRECIP_SITES, now = Sys.time()) {
  lapply(seq_len(nrow(sites)), function(i) {
    url <- sprintf("%s/%s/%.2f/%.2f/json", IEMRE_BASE_URL, date, sites$lat[i], sites$lon[i])
    json <- httr2::request(url) |>
      httr2::req_retry(max_tries = 3) |>
      httr2::req_timeout(FETCH_TIMEOUT_S) |>
      httr2::req_perform() |>
      httr2::resp_body_string()
    parse_stage4(json, sites$site[i], now)
  }) |> bind_rows()
}

# ---- loop --------------------------------------------------------------------

# Fetch each item, logging and counting failures instead of stopping at the first
fetch_each <- function(items, fetch_one) {
  got <- list()
  failed <- character()
  for (i in seq_along(items)) {
    res <- tryCatch(fetch_one(items[i]), error = function(e) {
      label <- format(items[i], usetz = TRUE)
      logger::log_error("Fetch failed for ", label, ": ", conditionMessage(e))
      failed <<- c(failed, label)
      NULL
    })
    if (!is.null(res)) got[[length(got) + 1L]] <- res
  }
  list(data = bind_rows(got), failed = failed)
}
