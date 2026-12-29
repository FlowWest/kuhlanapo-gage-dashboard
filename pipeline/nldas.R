# The NLDAS-2 hourly rainfall fetch, as pure helpers (the request itself is injected,
# so none of this needs the network). Used by scripts/fetch_data_earthdata.R.
#
# Ported from the script on the `data` branch that feeds the deployed app: hourly
# `Rainf` for the grid cell nearest each site, read one granule at a time from the
# Earthdata Cloud OPeNDAP service (the older Giovanni proxy was retired). NLDAS posts
# about five days late, so the window ends at the newest granule CMR lists.
#
# Needs dplyr and lubridate attached, and pipeline/fetch.R sourced (logging).

NLDAS_COLLECTION_ID <- "C2033151148-GES_DISC"
NLDAS_BASE_URL      <- "https://opendap.earthdata.nasa.gov/collections"
NLDAS_MIN_START     <- as.POSIXct("2025-12-01 00:00:00", tz = "UTC")
NLDAS_OVERLAP_HOURS <- 48     # re-fetch this far back, which also fills hours that failed before
NLDAS_TZ            <- "America/Los_Angeles"

# NLDAS_FORA0125 native grid
NLDAS_GRID_LONS <- seq(-124.9375, -67.0625, 0.125)
NLDAS_GRID_LATS <- seq(25.0625, 52.9375, 0.125)

NLDAS_SITES <- tibble::tribble(
  ~id,   ~site,                             ~lat,      ~lon,
  "KPD", "Kuhlanapo at Manning Creek Delta", 39.024924, -122.906493,
  "UMC", "Upper Manning Creek at Hwy 175",   38.995516, -122.934703
)

# 0-based OPeNDAP indices of the grid cell nearest a point
nldas_nearest_idx <- function(lon, lat) {
  list(x = which.min(abs(NLDAS_GRID_LONS - lon)) - 1L,
       y = which.min(abs(NLDAS_GRID_LATS - lat)) - 1L)
}

# The granule id is deterministic from the hour; no catalogue lookup is needed.
nldas_url <- function(dt, x_idx, y_idx) {
  granule_id <- sprintf("NLDAS_FORA0125_H.2.0:NLDAS_FORA0125_H.A%s.%s.020.nc",
                        format(dt, "%Y%m%d", tz = "UTC"), sprintf("%02d00", as.integer(format(dt, "%H", tz = "UTC"))))
  sprintf("%s/%s/granules/%s.ascii?Rainf%%5B0:1:0%%5D%%5B%d%%5D%%5B%d%%5D",
          NLDAS_BASE_URL, NLDAS_COLLECTION_ID, utils::URLencode(granule_id, reserved = TRUE), y_idx, x_idx)
}

# The value is the last number on the last line of the ASCII response.
parse_rainf_ascii <- function(txt) {
  last_line <- utils::tail(strsplit(trimws(txt), "\n")[[1]], 1)
  if (!length(last_line)) return(NA_real_)
  m <- regmatches(last_line, regexpr("-?[0-9.]+([eE][+-]?[0-9]+)?$", last_line))
  if (!length(m)) return(NA_real_)
  as.numeric(m)
}

# The hours to fetch: from 48 hours before the newest stored hour (never before the
# start) to `end`; NULL when there is nothing newer than what is stored.
nldas_window <- function(existing, end, min_start = NLDAS_MIN_START, overlap_hours = NLDAS_OVERLAP_HOURS) {
  start <- if (!is.null(existing) && nrow(existing) > 0L) {
    max(existing$timestamp_utc, na.rm = TRUE) - overlap_hours * 3600
  } else {
    min_start
  }
  start <- max(start, min_start)
  if (start >= end) return(NULL)
  list(start = start, end = end)
}

# One row per site and hour. `fetch_hour(dt, x_idx, y_idx)` returns the value, or NA
# (or errors) when that hour is not available; those hours are dropped and counted,
# never fatal. `map_dbl` can be a parallel map.
nldas_collect <- function(sites, hours, fetch_hour, map_dbl = purrr::map_dbl) {
  safe <- function(dt, x, y) tryCatch(as.numeric(fetch_hour(dt, x, y)), error = function(e) NA_real_)
  parts <- lapply(seq_len(nrow(sites)), function(i) {
    idx <- nldas_nearest_idx(sites$lon[i], sites$lat[i])
    # by index: mapping over a POSIXct vector directly would drop its class
    tibble::tibble(site = sites$id[i], timestamp_utc = hours,
                   precip_mm = map_dbl(seq_along(hours), function(j) safe(hours[j], idx$x, idx$y)))
  })
  all <- dplyr::bind_rows(parts)
  good <- all[!is.na(all$precip_mm), ]
  good$precip_in <- good$precip_mm / 25.4
  good$timestamp <- lubridate::with_tz(good$timestamp_utc, NLDAS_TZ)
  list(data = good, failed = nrow(all) - nrow(good))
}

# Stored rows win (their values are final); new rows fill the hours not stored yet.
merge_precip <- function(existing, new) {
  out <- if (is.null(existing)) new else dplyr::bind_rows(existing, new)
  out <- out[!duplicated(out[c("site", "timestamp_utc")]), ]
  out[order(out$site, out$timestamp_utc), ]
}

PRECIP_COLUMNS <- c(site = "character", timestamp_utc = "POSIXct", precip_mm = "numeric",
                    precip_in = "numeric", timestamp = "POSIXct")

# The checks on the precipitation file before it is published; signals a
# `pipeline_validation_error` listing every failure, like validate_raw().
validate_precip <- function(precip, previous = NULL, now = Sys.time(), future_tolerance_h = 24) {
  failures <- character()
  if (!is.data.frame(precip)) {
    failures <- "the precipitation data is not a data frame"
  } else {
    missing <- setdiff(names(PRECIP_COLUMNS), names(precip))
    if (length(missing)) failures <- paste0("missing column(s): ", paste(missing, collapse = ", "))
    if (!length(missing)) {
      for (col in names(PRECIP_COLUMNS)) {
        if (!inherits(precip[[col]], PRECIP_COLUMNS[[col]])) {
          failures <- c(failures, sprintf("column `%s` should be %s but is %s", col, PRECIP_COLUMNS[[col]],
                                          paste(class(precip[[col]]), collapse = "/")))
        }
      }
    }
    if (!length(failures)) {
      if (nrow(precip) == 0L) {
        failures <- "the precipitation data has no rows"
      } else {
        n_dup <- sum(duplicated(precip[c("site", "timestamp_utc")]))
        if (n_dup > 0L) failures <- c(failures, sprintf("%d duplicate reading(s): more than one row for the same site / timestamp_utc", n_dup))
        if (anyNA(precip$precip_mm)) failures <- c(failures, "precip_mm has NA values")
        if (any(precip$precip_mm < 0, na.rm = TRUE)) failures <- c(failures, "precip_mm has negative values")
        if (max(precip$timestamp_utc, na.rm = TRUE) > now + future_tolerance_h * 3600) {
          failures <- c(failures, "the newest reading is in the future")
        }
        if (!is.null(previous)) {
          lost <- dplyr::anti_join(previous[c("site", "timestamp_utc")], precip[c("site", "timestamp_utc")],
                                   by = c("site", "timestamp_utc"))
          if (nrow(lost) > 0L) {
            failures <- c(failures, sprintf("%d previously published hour(s) are missing from the new data", nrow(lost)))
          }
        }
      }
    }
  }
  if (length(failures)) {
    rlang::abort(paste0("Validation of the precipitation data failed:\n", paste0("- ", failures, collapse = "\n")),
                 class = "pipeline_validation_error", failures = failures)
  }
  invisible(TRUE)
}
