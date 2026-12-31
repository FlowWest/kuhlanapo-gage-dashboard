# How the Shiny app reads the published data: the cleaned dataset and the NLDAS
# precipitation file from the `data-latest` release, cached on disk. The app does no
# cleaning of its own any more; that happens once per run in CI (scripts/build_data.R).
#
# Needs pipeline/display.R sourced first (DISPLAY_START, SMOOTHED_COLUMNS,
# use_smoothed(); sourcing pipeline/clean.R gives them too) and dplyr attached. Base R only for the downloads, so the app needs
# no extra packages for it.

DATA_RELEASE_URL <- "https://github.com/FlowWest/kuhlanapo-gage-dashboard/releases/download/data-latest"
CLEANED_FILE     <- "gage_cleaned.rds"
PRECIP_FILE      <- "precip_ts.rds"

# The workflow publishes three times a day, 8 hours apart, so a copy this old is at
# most one cache period behind what is published. A refresh is one 15 MB download.
APP_CACHE_TTL_S <- 2 * 60 * 60

# ---- downloading --------------------------------------------------------------

# One try: download.file() to `dest`, an error on any failure (it signals HTTP errors
# such as a 404 as errors).
download_file_once <- function(url, dest, timeout = 120) {
  old <- options(timeout = timeout)
  on.exit(options(old), add = TRUE)
  status <- suppressWarnings(download.file(url, dest, mode = "wb", quiet = TRUE))
  if (!identical(as.integer(status), 0L)) stop("download failed (status ", status, ")", call. = FALSE)
  invisible(dest)
}

# Download `url` to `dest`, retrying a few times. Replacing a release asset deletes
# and re-uploads it, so for a moment it answers 404 (docs/data-pipeline.md); a failed
# try is therefore retried, waiting `wait`, 2*`wait`, ... seconds. `dest` is written
# only on success (through a .part file), so a failed download never replaces a good
# file or leaves a truncated one. An empty download counts as a failure.
download_with_retry <- function(url, dest, tries = 4L, wait = 5,
                                download = download_file_once, sleep = Sys.sleep) {
  dir.create(dirname(dest), showWarnings = FALSE, recursive = TRUE)
  part <- paste0(dest, ".", Sys.getpid(), ".part")
  on.exit(unlink(part), add = TRUE)
  reason <- NA_character_
  for (attempt in seq_len(tries)) {
    unlink(part)
    reason <- tryCatch({
      download(url, part)
      if (file.exists(part) && file.size(part) > 0) NA_character_ else "empty file (0 bytes)"
    }, error = function(e) conditionMessage(e))
    if (is.na(reason)) {
      file.rename(part, dest)
      return(invisible(dest))
    }
    if (attempt < tries) {
      message("[data] download of ", url, " failed (", reason, "); retry ", attempt,
              " of ", tries - 1L, " in ", wait * attempt, " s")
      sleep(wait * attempt)
    }
  }
  stop("Download of ", url, " failed after ", tries, " tries (last: ", reason, ")", call. = FALSE)
}

# ---- the cache -----------------------------------------------------------------

# Missing, or older than `ttl` seconds.
cache_is_stale <- function(path, ttl = APP_CACHE_TTL_S, now = Sys.time()) {
  if (!file.exists(path)) return(TRUE)
  as.numeric(difftime(now, file.mtime(path), units = "secs")) > ttl
}

# The path of published file `name` in `cache_dir`, downloading it from `base_url`
# when the copy is missing or stale. If a refresh fails the stale copy is served (the
# data is a few hours old, not unavailable). With no copy at all a `required` file is
# an error and an optional one is NULL. `offline` (FORCE_LOCAL) never downloads.
get_published_file <- function(name, cache_dir, base_url = DATA_RELEASE_URL,
                               ttl = APP_CACHE_TTL_S, required = TRUE, offline = FALSE,
                               now = Sys.time(), download = download_file_once,
                               tries = 4L, wait = 5, sleep = Sys.sleep) {
  path <- file.path(cache_dir, name)
  if (offline) {
    if (file.exists(path)) return(path)
    if (required) stop("FORCE_LOCAL is on and there is no cached ", name, call. = FALSE)
    return(NULL)
  }
  if (!cache_is_stale(path, ttl, now)) return(path)
  tryCatch({
    message("[data] refreshing ", name)
    download_with_retry(paste0(base_url, "/", name), path, tries = tries, wait = wait,
                        download = download, sleep = sleep)
    path
  }, error = function(e) {
    if (file.exists(path)) {
      message("[data] could not refresh ", name, " (", conditionMessage(e),
              "); serving the older copy")
      path
    } else if (required) {
      stop(e)
    } else {
      message("[data] could not get ", name, ": ", conditionMessage(e))
      NULL
    }
  })
}

# ---- reading ---------------------------------------------------------------------

# The cleaned dataset as the UI used to get it from build_df_pivot(): the plain
# columns, or with `smooth` the smoothed ones in their place. Nothing before the
# shared display start is shown (earlier readings stay in the published file).
load_cleaned <- function(path, smooth = FALSE, display_start = DISPLAY_START) {
  df <- readRDS(path)
  df <- df[df$timestamp >= display_start, , drop = FALSE]
  if (smooth) use_smoothed(df) else df[setdiff(names(df), unname(SMOOTHED_COLUMNS))]
}

# The NLDAS precipitation, or NULL if there is no file or it cannot be read: it is a
# supplementary layer, so its absence must not stop the plots.
load_precip <- function(path) {
  if (is.null(path)) return(NULL)
  tryCatch(readRDS(path), error = function(e) {
    message("[data] precipitation file unreadable: ", conditionMessage(e))
    NULL
  }, warning = function(w) {
    message("[data] precipitation file unreadable: ", conditionMessage(w))
    NULL
  })
}
