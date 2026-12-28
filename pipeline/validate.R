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

# ---- comparison with the last published data ---------------------------------
#
# The data may only grow. The index of a reading is the columns that identify it
# (the key below); every key that was published must still be there, and no value
# that was present may have turned into NA. Both tolerances default to (almost)
# nothing: a deliberate change that loses readings is made by publishing with
# `previous = NULL`, which skips this comparison.

RAW_KEY     <- c("location_id", "parameter_id", "timestamp")
CLEANED_KEY <- c("code", "timestamp")
CLEANED_VALUES <- names(CLEANED_COLUMNS)[CLEANED_COLUMNS == "number"]
VALIDATE_TZ <- "America/Los_Angeles"

# The listed columns as a plain tibble, with factors as character so that stored
# (factor) and fresh (character) tables compare equal.
take_cols <- function(d, cols) {
  cols <- unique(cols)
  dplyr::as_tibble(lapply(d[cols], function(x) if (is.factor(x)) as.character(x) else x))
}

code_label <- function(x) ifelse(is.na(x), "(no code)", as.character(x))
fmt_time <- function(x) format(x, "%Y-%m-%d %H:%M %Z", tz = VALIDATE_TZ)

check_duplicates <- function(df, key) {
  n <- nrow(df) - vctrs::vec_unique_count(take_cols(df, key))
  if (n > 0L) {
    sprintf("%s duplicate reading(s): more than one row for the same %s",
            format(n, big.mark = ","), paste(key, collapse = " / "))
  } else {
    character()
  }
}

# Every key in `previous` must still be in `df`, within `max_lost` (a fraction of
# the previous rows). Reports how many are missing per site and over what times.
check_lost_readings <- function(df, previous, key, max_lost) {
  need <- unique(c(key, "code"))
  lacking <- setdiff(need, names(previous))
  if (length(lacking)) {
    return(sprintf("the last published data lacks column(s) needed for the comparison: %s",
                   paste(lacking, collapse = ", ")))
  }
  lost <- dplyr::anti_join(take_cols(previous, need), take_cols(df, key), by = key)
  if (nrow(lost) == 0L || nrow(lost) <= max_lost * nrow(previous)) return(character())
  by_site <- split(lost$timestamp, code_label(lost$code))
  parts <- vapply(names(by_site), function(k) {
    sprintf("%s: %s (%s to %s)", k, format(length(by_site[[k]]), big.mark = ","),
            fmt_time(min(by_site[[k]])), fmt_time(max(by_site[[k]])))
  }, character(1))
  sprintf("%s previously published reading(s) are missing from the new data (%.2f%% of them): %s",
          format(nrow(lost), big.mark = ","), 100 * nrow(lost) / nrow(previous),
          paste(parts, collapse = "; "))
}

# Among readings in both tables, values that were present and are now NA, per
# column and site. Readings that are new since the last publication are not counted.
check_new_na <- function(df, previous, key, cols, max_new_na) {
  cols <- intersect(cols, intersect(names(df), names(previous)))
  need <- unique(c(key, "code"))
  if (!length(cols) || length(setdiff(need, names(previous)))) return(character())
  p <- dplyr::rename_with(take_cols(previous, c(need, cols)), ~ paste0(.x, ".prev"), dplyr::all_of(cols))
  n <- dplyr::rename_with(take_cols(df, c(key, cols)),       ~ paste0(.x, ".new"),  dplyr::all_of(cols))
  m <- dplyr::inner_join(p, n, by = key, relationship = "many-to-many")
  site <- code_label(m$code)
  out <- character()
  for (cl in cols) {
    was  <- !is.na(m[[paste0(cl, ".prev")]])
    flip <- was & is.na(m[[paste0(cl, ".new")]])
    if (!any(flip)) next
    was_n <- tapply(was, site, sum)
    flip_n <- tapply(flip, site, sum)
    bad <- names(flip_n)[flip_n > 0 & flip_n > max_new_na * was_n]
    if (length(bad)) {
      out <- c(out, sprintf("values that were present are now NA in `%s`: %s", cl,
                            paste(sprintf("%s (%s of %s)", bad, format(flip_n[bad], big.mark = ","),
                                          format(was_n[bad], big.mark = ",")), collapse = "; ")))
    }
  }
  out
}

check_against_previous <- function(df, previous, key, value_cols, by_code, max_lost, max_new_na) {
  if (is.null(previous)) return(character())
  out <- c(check_lost_readings(df, previous, key, max_lost),
           check_new_na(df, previous, key, value_cols, max_new_na))
  if (inherits(df$timestamp, "POSIXct") && inherits(previous$timestamp, "POSIXct") &&
      nrow(df) > 0L && nrow(previous) > 0L) {
    if (max(df$timestamp, na.rm = TRUE) < max(previous$timestamp, na.rm = TRUE)) {
      out <- c(out, sprintf("the latest reading (%s) is older than in the last published data (%s)",
                            format(max(df$timestamp, na.rm = TRUE), "%Y-%m-%d %H:%M %Z"),
                            format(max(previous$timestamp, na.rm = TRUE), "%Y-%m-%d %H:%M %Z")))
    }
    if (by_code && "code" %in% names(df) && "code" %in% names(previous)) {
      latest <- function(d) tapply(d$timestamp, as.character(d$code), max, na.rm = TRUE)
      new_l <- latest(df)
      old_l <- latest(previous)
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
# @param previous the raw table as last stored, or NULL (first run, or a deliberate
#   change that skips the comparison)
# @param max_lost the fraction of the previous readings that may be missing (default 0)
# @param max_new_na the fraction of a site's present values that may have turned into
#   NA (default 1%; in practice 0 when the data only grows)
validate_raw <- function(raw, previous = NULL, now = Sys.time(),
                         max_lost = 0, max_new_na = 0.01, future_tolerance_h = 24) {
  failures <- check_columns(raw, RAW_COLUMNS)
  if (is.data.frame(raw) && nrow(raw) == 0L) failures <- c(failures, "the data has no rows")
  if (!length(failures)) {
    failures <- c(check_time_range(raw, now, future_tolerance_h),
                  check_duplicates(raw, RAW_KEY),
                  check_against_previous(raw, previous, RAW_KEY, "value", by_code = FALSE,
                                         max_lost = max_lost, max_new_na = max_new_na))
  }
  abort_if_failed(failures, "fetched data")
}

# Validate the cleaned dataset (output of build_cleaned()). Returns TRUE, or
# signals a `pipeline_validation_error`.
# @param previous the cleaned dataset as last published, or NULL on the first run
#   (or for a deliberate change that skips the comparison)
# @param max_lost, max_new_na as for validate_raw()
validate_cleaned <- function(cleaned, previous = NULL, now = Sys.time(),
                             max_lost = 0, max_new_na = 0.01, future_tolerance_h = 24) {
  failures <- check_columns(cleaned, CLEANED_COLUMNS)
  if (is.data.frame(cleaned) && nrow(cleaned) == 0L) failures <- c(failures, "the data has no rows")
  if (!length(failures)) {
    failures <- c(check_time_range(cleaned, now, future_tolerance_h, from = DEPLOYMENT_START),
                  check_duplicates(cleaned, CLEANED_KEY),
                  check_against_previous(cleaned, previous, CLEANED_KEY, CLEANED_VALUES, by_code = TRUE,
                                         max_lost = max_lost, max_new_na = max_new_na))
  }
  abort_if_failed(failures, "cleaned data")
}
