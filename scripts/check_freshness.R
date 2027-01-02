# scripts/check_freshness.R
#
# The last step of a scheduled run, after the data is published. Fails the run (exit 1)
# if a source has fallen behind its limit (pipeline/freshness.R), so GitHub sends its
# failure notification; prints the run's notes as warnings. Does nothing when the build
# left no summary (then an earlier step has already failed the run).
#
# Environment: RUN_DIR (default run); FRESHNESS_NOW (tests: the clock, UTC,
# "YYYY-MM-DD HH:MM:SS").
source(here::here("pipeline/runlog.R"))
source(here::here("pipeline/freshness.R"))

run_dir <- Sys.getenv("RUN_DIR", "run")
now <- if (nzchar(Sys.getenv("FRESHNESS_NOW"))) as.POSIXct(Sys.getenv("FRESHNESS_NOW"), tz = "UTC") else Sys.time()

notes_file <- file.path(run_dir, "notes.txt")
notes <- if (file.exists(notes_file)) readLines(notes_file, warn = FALSE) else character()
for (n in notes[nzchar(notes)]) cat("::warning::", n, "\n", sep = "")

summary <- read_run_summary(file.path(run_dir, "run_summary.json"))
stale <- check_freshness(summary, now)
for (m in stale) cat("::error::", m, "\n", sep = "")
if (length(stale)) quit(status = 1L)
cat("All sources are within their freshness limits.\n")
