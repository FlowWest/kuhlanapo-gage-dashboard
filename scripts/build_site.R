# scripts/build_site.R
#
# The site step of the scheduled run (T19): download the cleaned dataset the run has just
# published (or the last good one) from the data-latest release and build the folder
# GitHub Pages serves, SITE_OUT_DIR (default _site): the page files plus freshly
# generated extracts. Nothing is committed; the workflow uploads the folder as the Pages
# artifact. Exits non-zero if the file cannot be had or the extracts cannot be built, and
# then nothing is deployed and the page already live stays as it is.
#
# Environment: DATA_BASE_URL (default the data-latest release), SITE_OUT_DIR,
# CLEANED_PATH (tests, local work: use this file instead of downloading).
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(lubridate)
  library(janitor)
})

source(here::here("global.R"))
source(here::here("pipeline/clean.R"))
source(here::here("pipeline/extracts.R"))
source(here::here("pipeline/fetch.R"))
source(here::here("pipeline/site_build.R"))

DATA_BASE_URL <- Sys.getenv(
  "DATA_BASE_URL",
  "https://github.com/FlowWest/kuhlanapo-gage-dashboard/releases/download/data-latest")
OUT_DIR      <- Sys.getenv("SITE_OUT_DIR", "_site")
CLEANED_PATH <- Sys.getenv("CLEANED_PATH")

init_fetch_logging()

run_site <- function() {
  path <- CLEANED_PATH
  if (!nzchar(path)) {
    path <- file.path(tempdir(), "gage_cleaned.rds")
    logger::log_info("Downloading gage_cleaned.rds from ", DATA_BASE_URL)
    download_release_asset(paste0(DATA_BASE_URL, "/gage_cleaned.rds"), path)
  }
  cleaned <- readRDS(path)
  res <- build_site(cleaned, site_dir = here::here("site"), out_dir = OUT_DIR)
  logger::log_info("Built ", OUT_DIR, ": ", length(list.files(OUT_DIR, recursive = TRUE)),
                   " files, extracts ", paste(basename(res$files), collapse = ", "))
}

tryCatch(run_site(), error = function(e) {
  logger::log_error("Site build failed: ", conditionMessage(e))
  quit(status = 1L)
})
