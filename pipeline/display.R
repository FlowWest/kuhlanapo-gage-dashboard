# What both views and the Shiny app share about the cleaned dataset, kept apart from
# pipeline/clean.R so the deployed app does not carry the cleaning code. clean.R calls
# rhydrovu, and a deploy would install it just because the file is in the bundle; this
# file needs no packages. pipeline/clean.R sources it, so scripts and tests that source
# clean.R get these too.

# Where both views start showing data: the start of the deployment record, chosen
# by the product owner. Readings before it stay in the dataset; this is exported
# as metadata for the views to apply, never applied by cleaning.
DISPLAY_START <- as.POSIXct("2025-12-05 08:00", tz = "America/Los_Angeles")

# Columns the `?smooth` view uses in place of the plain ones (the daily
# groundwater cycle suppressed; identical to the plain column for stage gages).
SMOOTHED_COLUMNS <- c(depth         = "depth_smooth",
                      gwe_ft_navd88 = "gwe_ft_navd88_smooth",
                      gw_depth_ft   = "gw_depth_ft_smooth")

# Use the smoothed columns in place of the originals (and drop them): what the
# app does for `?smooth`. A no-op if there are no smoothed columns.
use_smoothed <- function(df) {
  have <- SMOOTHED_COLUMNS[SMOOTHED_COLUMNS %in% names(df)]
  for (col in names(have)) df[[col]] <- df[[have[[col]]]]
  df[setdiff(names(df), unname(have))]
}
