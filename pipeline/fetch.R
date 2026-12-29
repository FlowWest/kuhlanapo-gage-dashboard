# Helpers for the fetch scripts (scripts/fetch_data_*.R): logging,
# timeouts, per-location failure counting, exit codes, retrying downloads of the
# release assets, and the USGS lake-level request. Needs dplyr and lubridate
# loaded; the HydroVu helpers need global.R (`sensors`) sourced first.
#
# These are new files. The older scripts/fetch_*.R feed the `data` branch that
# the deployed app reads and are deliberately left alone until the transition.

FETCH_TIMEOUT_S <- 120     # one HydroVu request, or one release-asset download
USGS_TIMEOUT_S  <- 60

USGS_SITE_ID      <- "11450000"
USGS_PARAMETER_CD <- "62615"   # lake level, ft NAVD88
USGS_BASE_URL     <- "https://api.waterdata.usgs.gov/ogcapi/v1/collections/continuous/items"
USGS_PAGE_LIMIT   <- 10000
USGS_MIN_START    <- as.POSIXct("2025-12-05 00:00:00", tz = "America/Los_Angeles")

# ---- logging, exit codes -----------------------------------------------------

# Messages are pasted together as given, not run through logger's default glue
# formatter: error messages often contain braces (JSON bodies), which glue would
# try to evaluate.
fetch_log_formatter <- function(..., .logcall = sys.call(), .topcall = sys.call(-1),
                                .topenv = parent.frame()) {
  paste0(..., collapse = "")
}

init_fetch_logging <- function(appender = logger::appender_stdout,
                               threshold = logger::INFO) {
  logger::log_formatter(fetch_log_formatter)
  logger::log_layout(logger::layout_simple)
  logger::log_appender(appender)
  logger::log_threshold(threshold)
  invisible(NULL)
}

# Evaluates `expr` (which should return an integer exit status, 0 for success),
# logs an error and exits 1 if it throws, and calls `exit(status = )` once.
run_main <- function(expr, exit = quit) {
  status <- tryCatch({
    s <- expr
    if (is.numeric(s) && length(s) == 1L && !is.na(s)) as.integer(s) else 0L
  }, error = function(e) {
    logger::log_error("Run failed: ", conditionMessage(e))
    1L
  })
  exit(status = status)
}

# ---- timeouts ---------------------------------------------------------------

# rhydrovu makes its requests with httr and sets no timeout of its own, so one
# is set for the whole session. Returns the config (invisibly applied).
set_fetch_timeout <- function(seconds = FETCH_TIMEOUT_S) {
  cfg <- httr::timeout(seconds)
  httr::set_config(cfg)
  cfg
}

# ---- per-location failures --------------------------------------------------

# rhydrovu::hv_readings() catches a location's failed request and only warns
# ("readings fetch failed for location <name>: <reason>"), so a bad location
# would otherwise vanish from the run. This turns each such warning into a
# logged error and a row of the returned `failures`; other warnings pass through.
collect_fetch_failures <- function(expr) {
  pat <- "^readings fetch failed for location (.+?): (.*)$"
  found <- list()
  value <- withCallingHandlers(expr, warning = function(w) {
    msg <- conditionMessage(w)
    if (grepl(pat, msg, perl = TRUE)) {
      loc <- sub(pat, "\\1", msg, perl = TRUE)
      why <- sub(pat, "\\2", msg, perl = TRUE)
      found[[length(found) + 1L]] <<- tibble::tibble(location = loc, message = why)
      logger::log_error("Fetch failed for location ", loc, ": ", why)
      invokeRestart("muffleWarning")
    }
  })
  none <- tibble::tibble(location = character(), message = character())
  list(value = value, failures = dplyr::bind_rows(none, found))
}

log_fetch_summary <- function(failures, n_locations) {
  n <- nrow(failures)
  if (n == 0L) {
    logger::log_info("Fetched all ", n_locations, " locations without errors")
  } else {
    logger::log_error(n, " of ", n_locations, " locations failed: ",
                      paste(failures$location, collapse = ", "))
  }
  invisible(failures)
}

# ---- degrading instead of failing ---------------------------------------------

# Fetches never fail a run just because new data is unavailable. A failed location,
# an API that is down or a granule that is not out yet leaves the stored data as it
# was; the problem goes in the log, in RUN_DIR/notes.txt (for the run log and the
# workflow's warnings) and, if it goes on, in the freshness check
# (pipeline/freshness.R), which is what turns the run red. A script still exits 1
# when it cannot produce a valid output at all: no credentials, no stored file.

RUN_NOTES_FILE <- "notes.txt"

# One line for the run's notes, or NULL when nothing failed.
fetch_note <- function(source, failures, n_locations) {
  if (nrow(failures) == 0L) return(NULL)
  paste0(source, ": ", nrow(failures), " of ", n_locations, " locations failed (",
         paste(failures$location, collapse = ", "), ")")
}

add_run_note <- function(text, run_dir = Sys.getenv("RUN_DIR", "run")) {
  dir.create(run_dir, recursive = TRUE, showWarnings = FALSE)
  cat(gsub("[\r\n]+", " ", text), "\n", sep = "", file = file.path(run_dir, RUN_NOTES_FILE), append = TRUE)
  invisible(text)
}

read_run_notes <- function(run_dir = Sys.getenv("RUN_DIR", "run")) {
  f <- file.path(run_dir, RUN_NOTES_FILE)
  if (!file.exists(f)) return(character())
  x <- readLines(f, warn = FALSE)
  x[nzchar(x)]
}

# Evaluate `expr` (the part of a fetch that talks to the source). An error is
# logged and noted and the script carries on with the stored data, exiting 0.
tolerate_fetch_error <- function(source, expr, run_dir = Sys.getenv("RUN_DIR", "run")) {
  tryCatch(expr, error = function(e) {
    logger::log_error(source, " fetch failed: ", conditionMessage(e), "; keeping the stored data")
    add_run_note(paste0(source, ": fetch failed (", conditionMessage(e), ")"), run_dir)
    0L
  })
}

# ---- downloads of the release assets ----------------------------------------

# GET `url` into `dest`; returns the HTTP status (an error status is a value
# here, not an error); throws on a dropped connection or timeout.
http_get_to_file <- function(url, dest) {
  resp <- httr2::request(url) |>
    httr2::req_timeout(FETCH_TIMEOUT_S) |>
    httr2::req_error(is_error = function(r) FALSE) |>
    httr2::req_perform(path = dest)
  httr2::resp_status(resp)
}

# Download a release asset, retrying a few times. Replacing an asset deletes and
# re-uploads it, so for a moment it returns 404 (docs/data-pipeline.md); a 404,
# a 5xx, a 429, a dropped connection and an empty body are all retried, waiting
# `wait`, 2*`wait`, ... seconds. Any other status errors at once. `dest` is
# written only on success (via a .part file), so a failed download never leaves a
# truncated file or replaces a good one.
download_release_asset <- function(url, dest, tries = 4L, wait = 5,
                                   get = http_get_to_file, sleep = Sys.sleep) {
  dir.create(dirname(dest), showWarnings = FALSE, recursive = TRUE)
  part <- paste0(dest, ".part")
  on.exit(unlink(part), add = TRUE)
  retryable <- function(s) s %in% c(404L, 408L, 425L, 429L) || s >= 500L
  reason <- NA_character_
  for (attempt in seq_len(tries)) {
    unlink(part)
    status <- tryCatch(as.integer(get(url, part)), error = function(e) conditionMessage(e))
    if (is.integer(status) && status == 200L) {
      if (file.exists(part) && file.size(part) > 0) {
        file.rename(part, dest)
        return(invisible(dest))
      }
      reason <- "empty file (0 bytes)"
    } else if (is.integer(status)) {
      reason <- paste("HTTP", status)
      if (!retryable(status)) {
        stop("Download of ", url, " failed: ", reason, call. = FALSE)
      }
    } else {
      reason <- status
    }
    if (attempt < tries) {
      logger::log_warn("Download of ", url, " failed (", reason, "); retry ",
                       attempt, " of ", tries - 1L, " in ", wait * attempt, " s")
      sleep(wait * attempt)
    }
  }
  stop("Download of ", url, " failed after ", tries, " tries (last: ", reason, ")",
       call. = FALSE)
}

# ---- HydroVu ----------------------------------------------------------------

# Every gage and piezometer. (The old script fetched piezometers only when a
# flag was switched on; they are fetched on every run now.)
select_hydrovu_locations <- function(locs) {
  locs |>
    dplyr::filter(name %in% sensors$name) |>
    dplyr::select(location_id, name)
}

# The `transform_new` for rhydrovu::hv_sync_file(): adds the site metadata
# columns, in the order the stored file has them. Readings from a location that
# isn't in `locs` or `sensors` are dropped.
hydrovu_transform_new <- function(locs) {
  meta <- sensors |> dplyr::select(name, code, site, type, category)
  function(new, existing) {
    new |>
      dplyr::inner_join(locs, by = dplyr::join_by(location_id)) |>
      dplyr::inner_join(meta, by = dplyr::join_by(name)) |>
      dplyr::relocate(name, code, site, type, category, .after = location_id)
  }
}

# ---- USGS lake level --------------------------------------------------------

usgs_request <- function(url, api_key = Sys.getenv("API_USGS_PAT")) {
  req <- httr2::request(url) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_timeout(USGS_TIMEOUT_S)
  if (nzchar(api_key)) req <- httr2::req_headers(req, `X-Api-Key` = api_key)
  req
}

# Follows the cursor-based `next` links until the result set is exhausted. An
# error response is an error (httr2 raises it), never an empty result.
usgs_fetch_continuous <- function(start_ts, end_ts, site_id = USGS_SITE_ID,
                                  parameter_cd = USGS_PARAMETER_CD,
                                  base_url = USGS_BASE_URL,
                                  api_key = Sys.getenv("API_USGS_PAT")) {
  fmt <- function(x) format(x, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  req <- usgs_request(base_url, api_key) |>
    httr2::req_url_query(
      f                      = "json",
      monitoring_location_id = paste0("USGS-", site_id),
      parameter_code         = parameter_cd,
      time                   = paste0(fmt(start_ts), "/", fmt(end_ts)),
      properties             = "parameter_code,time,value,approval_status",
      skipGeometry           = "true",
      limit                  = USGS_PAGE_LIMIT
    )
  pages <- list()
  repeat {
    body <- req |> httr2::req_perform() |> httr2::resp_body_string() |> jsonlite::fromJSON()
    if (length(body$features) > 0) {
      pages[[length(pages) + 1L]] <- tibble::as_tibble(body$features$properties)
    }
    next_url <- body$links$href[body$links$rel == "next"]
    if (length(next_url) == 0 || length(body$features) == 0) break
    req <- usgs_request(next_url, api_key)
  }
  dplyr::bind_rows(pages)
}

# New rows win, so provisional values are replaced as USGS revises them.
merge_lake_level <- function(existing, new) {
  dplyr::bind_rows(new, existing) |>
    dplyr::distinct(name, timestamp, parm_name, .keep_all = TRUE) |>
    dplyr::arrange(timestamp)
}

# Start `overlap_days` before the newest stored reading (never before
# `min_start`); end now.
usgs_window <- function(existing, min_start = USGS_MIN_START, overlap_days = 2,
                        now = Sys.time()) {
  start <- if (!is.null(existing) && nrow(existing) > 0) {
    max(max(existing$timestamp, na.rm = TRUE) - lubridate::days(overlap_days), min_start)
  } else {
    min_start
  }
  list(start = start, end = lubridate::with_tz(now, lubridate::tz(min_start)))
}
