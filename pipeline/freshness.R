# How far behind a source may fall before the run goes red.
#
# The fetch scripts keep the stored data and carry on when a source has nothing new
# or cannot be reached (new data from one source is better than none), so a failed
# fetch alone never fails the run. This is the other half: once a source's newest
# reading is older than its limit below, the run fails (after publishing whatever
# is good), so GitHub's failure notification reaches someone.
#
# The limits are in hours, in one place:
#   hydrovu  Vulinks upload every 8 hours, so 24 h is two missed uploads in a row.
#            Judged on the gages only; the piezometers are pulled by hand.
#   usgs     Near-real-time values, normally a few hours old.
#   nldas    NLDAS-2 posts days late ("usually ~5 days, sometimes 7+"), so 10 days.
FRESHNESS_MAX_AGE_H <- c(hydrovu = 24, usgs = 24, nldas = 240)

FRESHNESS_TZ <- "America/Los_Angeles"

# `summary` is the run summary (pipeline/runlog.R): latest_<source> as
# "YYYY-MM-DD HH:MM" in Pacific time. Returns one message per source that is over its
# limit; a source with no date is not judged.
check_freshness <- function(summary, now = Sys.time(), max_age_h = FRESHNESS_MAX_AGE_H) {
  out <- character()
  for (src in names(max_age_h)) {
    latest <- summary[[paste0("latest_", src)]]
    if (is.null(latest) || length(latest) != 1L || is.na(latest)) next
    t <- as.POSIXct(latest, tz = FRESHNESS_TZ, format = "%Y-%m-%d %H:%M")
    if (is.na(t)) next
    age <- as.numeric(difftime(now, t, units = "hours"))
    if (age > max_age_h[[src]]) {
      out <- c(out, sprintf("%s is stale: its newest reading is %s (%.0f hours old; the limit is %s hours)",
                            src, latest, age, format(max_age_h[[src]])))
    }
  }
  out
}
