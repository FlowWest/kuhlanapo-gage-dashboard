# The run log (R42): the line each scheduled run appends to log.txt on the orphan
# `logs` branch, and the small summary file the build step leaves for it.
# Needs jsonlite. Run history only: nothing reads it back to make a decision.

LOG_TZ <- "America/Los_Angeles"

# One line, no newlines. `summary` is the list from read_run_summary() (empty for
# a run that failed before the build step); missing values show as "-".
# `snapshot` is the weekly snapshot date written by this run, or NA for none.
# `notes` are the run's problems that did not fail it (a location that could not
# be fetched, ...); they are added at the end only when there are some.
format_run_line <- function(time, run_id, status, summary = list(), snapshot = NA, notes = character()) {
  if (!status %in% c("OK", "FAIL")) stop("status must be OK or FAIL", call. = FALSE)
  one_line <- function(x) gsub("[\r\n]+", " ", as.character(x))
  val <- function(x) if (is.null(x) || length(x) == 0L || is.na(x)) "-" else one_line(x)
  t_pt <- format(lubridate::with_tz(time, LOG_TZ), "%Y-%m-%d %H:%M %Z")
  line <- paste0(
    t_pt, " | run ", one_line(run_id), " | ", status,
    " | hydrovu ", val(summary$latest_hydrovu),
    " | usgs ", val(summary$latest_usgs),
    " | nldas ", val(summary$latest_nldas),
    " | rows raw ", val(summary$rows_raw), ", usgs ", val(summary$rows_lake_level),
    ", precip ", val(summary$rows_precip), ", cleaned ", val(summary$rows_cleaned),
    " | snapshot ", if (length(snapshot) != 1L || is.na(snapshot)) "none" else one_line(snapshot))
  notes <- notes[nzchar(notes)]
  if (length(notes)) line <- paste0(line, " | notes ", paste(one_line(notes), collapse = "; "))
  line
}

write_run_summary <- function(summary, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  jsonlite::write_json(summary, path, auto_unbox = TRUE, null = "null")
  invisible(path)
}

read_run_summary <- function(path) {
  if (!file.exists(path)) return(list())
  jsonlite::read_json(path, simplifyVector = FALSE)
}

# The snapshot date from the last line publish_data.sh prints
# ("PUBLISH_RESULT promoted=... snapshot=<release tag>|none archive=..."). The tag is
# `<prefix>-snapshot-<date>`, so the date is its last ten characters; NA if none.
snapshot_from_result <- function(result) {
  m <- regmatches(result, regexpr("snapshot=[^ ]+", result))
  if (!length(m)) return(NA_character_)
  d <- regmatches(m, regexpr("[0-9]{4}-[0-9]{2}-[0-9]{2}$", m))
  if (length(d)) d else NA_character_
}
