# scripts/run_line.R
#
# Print the run-log line for this run (see pipeline/runlog.R); the workflow passes
# it to scripts/append_log.sh. Never fails the job: a log problem must not turn a
# good run into a failed one, so on any error it prints a plain fallback line.
#
# Environment: RUN_STATUS (OK or FAIL), RUN_ID, RUN_DIR (default run), PUBLISH_LOG
# (a file holding publish_data.sh's output, if it ran).
suppressPackageStartupMessages(library(lubridate))
source(here::here("pipeline/runlog.R"))
source(here::here("pipeline/fetch.R"))   # read_run_notes()

line <- tryCatch({
  status  <- Sys.getenv("RUN_STATUS", "FAIL")
  log_f   <- Sys.getenv("PUBLISH_LOG")
  result  <- if (nzchar(log_f) && file.exists(log_f)) paste(readLines(log_f, warn = FALSE), collapse = "\n") else ""
  format_run_line(
    Sys.time(), Sys.getenv("RUN_ID", "unknown"), if (status == "OK") "OK" else "FAIL",
    read_run_summary(file.path(Sys.getenv("RUN_DIR", "run"), "run_summary.json")),
    snapshot = snapshot_from_result(result),
    notes = read_run_notes(Sys.getenv("RUN_DIR", "run")))
}, error = function(e) {
  paste(format(Sys.time(), "%Y-%m-%d %H:%M UTC", tz = "UTC"), "| run", Sys.getenv("RUN_ID", "unknown"),
        "|", if (identical(Sys.getenv("RUN_STATUS"), "OK")) "OK" else "FAIL", "| (no details: ", conditionMessage(e), ")")
})
cat(gsub("[\r\n]+", " ", line), "\n", sep = "")
