# Preview the static page locally: writes the extracts from a cleaned dataset into
# site/data/ (git-ignored; deployed pages get theirs generated in CI) and serves
# site/ on http://127.0.0.1:<port>/ (index.html, stage.html, piezo.html).
#
#   Rscript scripts/preview_site.R [cleaned.rds] [port]
#   Rscript scripts/preview_site.R --build-only [cleaned.rds]    (write the extracts and stop)
#
# The cleaned dataset defaults to the Shiny app's cached copy of data-latest,
# .cache/data/gage_cleaned.rds (run the app once, or download the release asset).

args <- commandArgs(trailingOnly = TRUE)
build_only <- "--build-only" %in% args
args <- setdiff(args, "--build-only")
cleaned_path <- if (length(args) >= 1) args[1] else here::here(".cache", "data", "gage_cleaned.rds")
port <- if (length(args) >= 2) as.integer(args[2]) else 8765L

suppressMessages({ library(dplyr); library(tidyr); library(lubridate); library(janitor) })
source(here::here("global.R"))
source(here::here("pipeline", "clean.R"))
source(here::here("pipeline", "extracts.R"))

if (!file.exists(cleaned_path)) stop("No cleaned dataset at ", cleaned_path, call. = FALSE)
out_dir <- here::here("site", "data")
res <- write_extracts(readRDS(cleaned_path), out_dir)
message("Wrote ", paste(basename(res$files), collapse = ", "), " to ", out_dir)

if (!build_only) {
  message("Serving site/ at http://127.0.0.1:", port, "/  (Ctrl+C to stop)")
  httpuv::runServer("127.0.0.1", port, list(
    staticPaths = list("/" = httpuv::staticPath(here::here("site"), indexhtml = TRUE))
  ))
}
