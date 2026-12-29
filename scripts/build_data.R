# scripts/build_data.R
#
# The build step of the scheduled run: check the fetched raw files, clean them into
# the one cleaned dataset, check that, and leave gage_cleaned.rds in PUBLISH_DIR next
# to the raw files for scripts/publish_data.sh. Fails closed (exit 1) on any failed
# check, and then writes no cleaned file, so nothing is published.
#
# Each check compares with what is currently published (nothing may go missing,
# no value may turn into NA), so the previous raw and cleaned files are read from
# the data-latest release (DATA_BASE_URL), or from PREVIOUS_DIR (tests, local work).
# A previous file that cannot be found stops the run, unless BUILD_FIRST_RUN=true,
# which skips that comparison for the one run that creates the cleaned file.
#
# It also writes RUN_DIR/run_summary.json (latest reading per source, row counts)
# for the run log (pipeline/runlog.R). RUN_DIR is not published.
#
# Environment: PUBLISH_DIR (default publish), RUN_DIR (default run), DATA_BASE_URL
# (default the data-latest release), PREVIOUS_DIR, BUILD_FIRST_RUN, BUILD_NOW (tests:
# the clock for the "no future readings" check, "YYYY-MM-DD HH:MM:SS" UTC).
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(lubridate)
  library(janitor)
})

source(here::here("global.R"))
source(here::here("pipeline/clean.R"))
source(here::here("pipeline/validate.R"))
source(here::here("pipeline/fetch.R"))
source(here::here("pipeline/runlog.R"))
source(here::here("pipeline/nldas.R"))

PUBLISH_DIR   <- Sys.getenv("PUBLISH_DIR", "publish")
RUN_DIR       <- Sys.getenv("RUN_DIR", "run")
PREVIOUS_DIR  <- Sys.getenv("PREVIOUS_DIR")
DATA_BASE_URL <- Sys.getenv(
  "DATA_BASE_URL",
  "https://github.com/FlowWest/kuhlanapo-gage-dashboard/releases/download/data-latest")
FIRST_RUN     <- identical(Sys.getenv("BUILD_FIRST_RUN"), "true")
NOW           <- if (nzchar(Sys.getenv("BUILD_NOW"))) as.POSIXct(Sys.getenv("BUILD_NOW"), tz = "UTC") else Sys.time()

RAW_FILE     <- "gage_data.rds"
LAKE_FILE    <- paste0("usgs_lake_level_", USGS_SITE_ID, ".rds")
PRECIP_FILE  <- "precip_ts.rds"
CLEANED_FILE <- "gage_cleaned.rds"
SUMMARY_PATH <- file.path(RUN_DIR, "run_summary.json")

init_fetch_logging()

fmt_pt <- function(x) if (length(x) && any(!is.na(x))) format(with_tz(max(x, na.rm = TRUE), "America/Los_Angeles"), "%Y-%m-%d %H:%M") else NA_character_

# The file as last published, or NULL on a declared first run. Anything else that
# goes wrong reading it stops the run.
read_previous <- function(file) {
  local_copy <- file.path(tempdir(), paste0("previous_", file))
  got <- tryCatch({
    if (nzchar(PREVIOUS_DIR)) {
      src <- file.path(PREVIOUS_DIR, file)
      if (!file.exists(src)) stop("not found in ", PREVIOUS_DIR, call. = FALSE)
      file.copy(src, local_copy, overwrite = TRUE)
    } else {
      download_release_asset(paste0(DATA_BASE_URL, "/", file), local_copy)
    }
    TRUE
  }, error = function(e) {
    if (FIRST_RUN) {
      logger::log_warn("No previous ", file, " (", conditionMessage(e), "); BUILD_FIRST_RUN is set, so it is not compared.")
      FALSE
    } else {
      stop("Could not read the previous ", file, " (", conditionMessage(e),
           "). Nothing is published. For the very first run set BUILD_FIRST_RUN=true.", call. = FALSE)
    }
  })
  if (got) readRDS(local_copy) else NULL
}

build <- function() {
  for (f in c(RAW_FILE, LAKE_FILE)) {
    if (!file.exists(file.path(PUBLISH_DIR, f))) stop("The fetch step left no ", f, " in ", PUBLISH_DIR, call. = FALSE)
  }
  raw <- readRDS(file.path(PUBLISH_DIR, RAW_FILE))
  ll  <- readRDS(file.path(PUBLISH_DIR, LAKE_FILE))
  # The newest gage reading: the piezometers are pulled by hand, so their dates say
  # nothing about whether the pipeline is keeping up.
  gage_times <- if ("category" %in% names(raw)) raw$timestamp[raw$category != "Piezometer"] else raw$timestamp
  summary <- list(latest_hydrovu = fmt_pt(gage_times), latest_usgs = fmt_pt(ll$timestamp),
                  rows_raw = nrow(raw), rows_lake_level = nrow(ll))
  precip_path <- file.path(PUBLISH_DIR, PRECIP_FILE)
  precip <- if (file.exists(precip_path)) readRDS(precip_path) else NULL
  if (!is.null(precip)) {
    summary$latest_nldas <- fmt_pt(precip$timestamp_utc)
    summary$rows_precip  <- nrow(precip)
  }
  write_run_summary(summary, SUMMARY_PATH)   # kept even if a check below fails
  if (nrow(ll) == 0L) stop("The lake level file has no rows", call. = FALSE)

  logger::log_info("Checking the fetched data (", format(nrow(raw), big.mark = ","), " HydroVu rows, ",
                   format(nrow(ll), big.mark = ","), " lake level rows)")
  validate_raw(raw, previous = read_previous(RAW_FILE), now = NOW)
  if (is.null(precip)) {
    logger::log_warn("No ", PRECIP_FILE, " in ", PUBLISH_DIR, "; the published precipitation is left as it is")
  } else {
    logger::log_info("Checking the precipitation data (", format(nrow(precip), big.mark = ","), " rows)")
    validate_precip(precip, previous = read_previous(PRECIP_FILE), now = NOW)
  }

  logger::log_info("Cleaning")
  cleaned <- build_cleaned(prep_hydrovu(raw), ll)
  summary$rows_cleaned <- nrow(cleaned)
  write_run_summary(summary, SUMMARY_PATH)

  logger::log_info("Checking the cleaned data (", format(nrow(cleaned), big.mark = ","), " rows)")
  validate_cleaned(cleaned, previous = read_previous(CLEANED_FILE), now = NOW)

  out <- file.path(PUBLISH_DIR, CLEANED_FILE)
  tmp <- paste0(out, ".part")
  saveRDS(cleaned, tmp)
  if (!file.rename(tmp, out)) stop("Could not write ", out, call. = FALSE)
  logger::log_info("Wrote ", out)
  0L
}

run_main(build())
