# Validation of the fetched (raw) and the cleaned data before anything is
# published (R34). Every check that fails is reported together, in one classed
# error (`pipeline_validation_error`) that carries them in `$failures`, so a
# failed check fails the run (R29) and the previously published data stays live.
#
# Needs global.R and pipeline/clean.R sourced first (for DEPLOYMENT_START and
# SMOOTHED_COLUMNS).

RAW_COLUMNS <- c(
  location_id = "string", name = "string", code = "string", site = "string",
  type = "string", category = "string", parameter_id = "string",
  parameter_name = "string", unit_id = "string", timestamp = "time", value = "number")

CLEANED_COLUMNS <- c(
  category = "string", code = "string", site = "string", timestamp = "time",
  baro = "number", water_temperature = "number", depth = "number",
  air_temperature = "number", lake_level = "number", twg_elev = "number",
  wse_ft_navd88 = "number", gwe_ft_navd88 = "number", gw_depth_ft = "number",
  depth_smooth = "number", gwe_ft_navd88_smooth = "number", gw_depth_ft_smooth = "number")

# a column that is entirely NA is stored as logical; that is still fine for a number
type_ok <- function(x, type) {
  switch(type,
    string = is.character(x) || is.factor(x),
    time   = inherits(x, "POSIXct"),
    number = is.numeric(x) || (is.logical(x) && all(is.na(x))))
}

check_columns <- function(df, spec) {
  if (!is.data.frame(df)) return("the data is not a data frame")
  missing <- setdiff(names(spec), names(df))
  out <- if (length(missing)) paste0("missing column(s): ", paste(missing, collapse = ", ")) else character()
  for (col in intersect(names(spec), names(df))) {
    if (!type_ok(df[[col]], spec[[col]])) {
      out <- c(out, sprintf("column `%s` should be %s but is %s", col,
                            spec[[col]], paste(class(df[[col]]), collapse = "/")))
    }
  }
  out
}

check_time_range <- function(df, now, tolerance_h, from = NULL) {
  ts <- df$timestamp
  if (!inherits(ts, "POSIXct")) return(character())     # already reported as a type failure
  out <- character()
  if (!is.null(from) && any(ts < from, na.rm = TRUE)) {
    out <- c(out, sprintf("%d reading(s) are stamped before the deployment (%s)",
                          sum(ts < from, na.rm = TRUE),
                          format(from, "%Y-%m-%d %H:%M %Z")))
  }
  if (any(ts > now + 3600 * tolerance_h, na.rm = TRUE)) {
    out <- c(out, sprintf("%d reading(s) are stamped in the future (latest %s)",
                          sum(ts > now + 3600 * tolerance_h, na.rm = TRUE),
                          format(max(ts, na.rm = TRUE), "%Y-%m-%d %H:%M %Z")))
  }
  out
}

check_against_previous <- function(df, previous, max_row_drop, by_code) {
  if (is.null(previous)) return(character())
  out <- character()
  if (nrow(df) < nrow(previous) * (1 - max_row_drop)) {
    out <- c(out, sprintf("row count fell from %s to %s (more than %.0f%% down)",
                          format(nrow(previous), big.mark = ","), format(nrow(df), big.mark = ","),
                          100 * max_row_drop))
  }
  if (inherits(df$timestamp, "POSIXct") && inherits(previous$timestamp, "POSIXct") &&
      nrow(df) > 0L && nrow(previous) > 0L) {
    if (max(df$timestamp, na.rm = TRUE) < max(previous$timestamp, na.rm = TRUE)) {
      out <- c(out, sprintf("the latest reading (%s) is older than in the last published data (%s)",
                            format(max(df$timestamp, na.rm = TRUE), "%Y-%m-%d %H:%M %Z"),
                            format(max(previous$timestamp, na.rm = TRUE), "%Y-%m-%d %H:%M %Z")))
    }
    if (by_code && "code" %in% names(df) && "code" %in% names(previous)) {
      latest <- function(d) tapply(d$timestamp, as.character(d$code), max, na.rm = TRUE)
      new_l <- latest(df); old_l <- latest(previous)
      regress <- vapply(names(old_l), function(k) {
        is.na(new_l[k]) || new_l[[k]] < old_l[[k]]
      }, logical(1))
      if (any(regress)) {
        out <- c(out, paste0("the latest reading is older (or missing) compared with the last published data for: ",
                             paste(names(old_l)[regress], collapse = ", ")))
      }
    }
  }
  out
}

abort_if_failed <- function(failures, what) {
  if (length(failures)) {
    rlang::abort(
      paste0("Validation of the ", what, " failed:\n", paste0("- ", failures, collapse = "\n")),
      class = "pipeline_validation_error", failures = failures)
  }
  invisible(TRUE)
}

# Validate the fetched (raw) HydroVu table. Returns TRUE, or signals a
# `pipeline_validation_error`. Readings stamped 1970 are allowed (cleaning drops
# them); readings in the future are not.
# @param previous the raw table as last stored, or NULL
validate_raw <- function(raw, previous = NULL, now = Sys.time(),
                         max_row_drop = 0.05, future_tolerance_h = 24) {
  failures <- check_columns(raw, RAW_COLUMNS)
  if (is.data.frame(raw) && nrow(raw) == 0L) failures <- c(failures, "the data has no rows")
  if (!length(failures)) {
    failures <- c(check_time_range(raw, now, future_tolerance_h),
                  check_against_previous(raw, previous, max_row_drop, by_code = FALSE))
  }
  abort_if_failed(failures, "fetched data")
}

# Validate the cleaned dataset (output of build_cleaned()). Returns TRUE, or
# signals a `pipeline_validation_error`.
# @param previous the cleaned dataset as last published, or NULL on the first run
# @param max_row_drop the largest fall in row count that is accepted (a fraction)
validate_cleaned <- function(cleaned, previous = NULL, now = Sys.time(),
                             max_row_drop = 0.05, future_tolerance_h = 24) {
  failures <- check_columns(cleaned, CLEANED_COLUMNS)
  if (is.data.frame(cleaned) && nrow(cleaned) == 0L) failures <- c(failures, "the data has no rows")
  if (!length(failures)) {
    failures <- c(check_time_range(cleaned, now, future_tolerance_h, from = DEPLOYMENT_START),
                  check_against_previous(cleaned, previous, max_row_drop, by_code = TRUE))
  }
  abort_if_failed(failures, "cleaned data")
}
