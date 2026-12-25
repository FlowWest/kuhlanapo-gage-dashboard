# The cleaning step of the data pipeline: raw HydroVu readings + lake level in,
# the cleaned, pivoted gage/piezometer series out. The one place the cleaning
# happens, shared by the app, the report and (later) the daily pipeline.
#
# Needs global.R sourced first (sites, sensors, piezo metadata) and dplyr, tidyr,
# lubridate and janitor attached. The troll QA functions live in rhydrovu; this
# file only says which KuhlaʼNapo values to call them with.

# KuhlaʼNapo troll-QA values, passed explicitly so a change to a rhydrovu default
# can never change the published numbers. These equal the values the dashboard
# has always used (the golden-master test in tests/testthat guards that).
# Argument names are checked against rhydrovu in tests/testthat/test-clean-structure.R.
KUHLANAPO_QA <- list(
  # rhydrovu::submerged_depth_ft(): when was the transducer under water?
  submerged = list(
    plateau_step_psi = 2,    # a pressure jump this big in one step...
    plateau_max_hr   = 12,   # ...that returns within this many hours is a field visit
    wet_on_ft        = 0.14, # wet when depth rises above this (hysteresis)
    wet_off_ft       = 0.07, # stays wet until it falls to this or below
    min_wet_run      = 4,    # readings; shorter wet runs are dropped
    air_window_ft    = 0.15, # near-zero cluster used to find the sensor's air zero
    min_air_n        = 30,   # readings needed to estimate the air zero
    kpa_per_ft       = 2.99,
    air_temp_k       = 288.15
  ),
  # rhydrovu::clean_piezo_depth(): spikes and dips from pulling a troll
  piezo = list(
    hard_max    = 18,  # ft; deeper readings are invalid
    jump_thresh = 1,   # ft; a step this big marks a spike or dip
    max_gap_min = 60   # minutes; longest gap still treated as one event
  ),
  # rhydrovu::remove_diurnal(): the ?smooth series
  diurnal = list(
    periods_h = c(24, 12),
    win_h     = 96,
    step_h    = 12,
    k         = 96L,
    min_n     = 150
  )
)

# Rename pre-rhydrovu HydroVu columns (id, parameterId, unitId, parm_name) to
# the standardized rhydrovu names. A no-op on data already in the new schema;
# only needed while the deployed app may still see an old-schema gage_data.rds
# (upstream on the data branch, or in its on-disk cache).
standardize_hydrovu_cols <- function(df) {
  if (is.null(df) || "location_id" %in% names(df)) return(df)
  df |>
    rename(any_of(c(location_id = "id", parameter_id = "parameterId",
                    unit_id = "unitId", parameter_name = "parm_name"))) |>
    mutate(across(any_of("location_id"), \(x) sprintf("%.0f", x)))
}

# Shrink the raw HydroVu table to what build_df_pivot() actually uses: only the
# four parameters it pivots, only the columns it reads, and low-cardinality
# strings as factors. The full table is ~1.8M rows of mostly-repeated strings,
# which made readRDS() (~8 s), the refresh merge/save (~15 s) and memory (~250 MB
# vs ~65 MB) the dominant load costs; the pivoted output is identical.
# Idempotent, so it is safe on an already-slimmed (or old-schema) table.
slim_hydrovu <- function(df) {
  if (is.null(df)) return(df)
  df |>
    filter(parameter_name %in% c("Depth", "Temperature", "Baro", "Pressure")) |>
    select(name, code, site, type, category, parameter_name, timestamp, value) |>
    mutate(across(c(name, code, site, type, parameter_name), as.factor))
}

# standardize_hydrovu_cols() then slim_hydrovu(): the one prep applied to the
# raw table both when reading the cache and when merging in an upstream refresh.
prep_hydrovu <- function(df) slim_hydrovu(standardize_hydrovu_cols(df))

# Build the cleaned, pivoted gage/piezometer time series used by both app.R
# and data-raw/report_figures.Rmd. Keeping this in one place means the two
# can never drift out of sync the way the piezometer depth cleaning did.
# `ts_data`/`ll_data` must already be resolved data frames (call reactives
# like `ts_data()` before passing them in).
#
# build_pivot_both() does the work and returns the plain series plus, in one pass,
# the same series with the daily groundwater cycle suppressed (`depth_smooth`,
# `gwe_ft_navd88_smooth`, `gw_depth_ft_smooth`). build_df_pivot() below is the
# interface the app and report use. With `with_smooth = FALSE` the smoothed
# columns are just copies of the plain ones, and the slow smoothing is skipped.
build_pivot_both <- function(ts_data, ll_data, with_smooth = TRUE) {

  # 2025BAROK01 (the BaroTroll) is the shared, gap-free atmospheric Baro
  # reference for all piezometers (not the SGMC stage gages). Pulled out as
  # its own lookup -- rather than left in the main per-device pivot below --
  # since it shares a `code`/`site` with PZ-B4's primary troll and would
  # otherwise collide with that device's own readings at pivot_wider().
  # It logs on its own :05/:20/:35/:50 schedule rather than the piezometers'
  # :00/:15/:30/:45 one, so its timestamps are rounded onto their grid before
  # the join below -- an exact-timestamp join against the raw schedule would
  # almost never match.
  barotroll_baro <- ts_data |>
    filter(name == "2025BAROK01", parameter_name == "Baro") |>
    mutate(timestamp = lubridate::round_date(timestamp, "15 minutes")) |>
    summarise(baro_fallback = mean(value), .by = timestamp)

  ts_data |>
    filter(name != "2025BAROK01") |>
    inner_join(sites |> select(code, category)) |>
    filter(parameter_name %in% c("Depth", "Temperature", "Baro", "Pressure")) |>
    mutate(parameter_name_modified = case_when(
      parameter_name == "Temperature" & type == "vulink" ~ "Air Temperature",
      parameter_name == "Temperature" ~ "Water Temperature",
      TRUE ~ parameter_name
    )) |>
    # convert units. also, depth readings less than zero are invalid
    mutate(value = case_when(
      parameter_name == "Depth" ~ if_else(value > 0, value / 0.3048, 0),
      parameter_name == "Temperature" ~ value * 9 / 5 + 32,
      parameter_name == "Baro" ~ value,
      # baromerged (gauge) pressure and baro both stay in psi
      parameter_name == "Pressure" ~ value
    )) |>
    select(category, code, site, timestamp, parameter_name_modified, value) |>
    pivot_wider(names_from = parameter_name_modified, values_from = value) |>
    clean_names() |>
    # pivot_wider() orders rows by first appearance, so a timestamp only one
    # device logged (e.g. a VuLink reading with no matching troll reading)
    # lands at the end of its site's rows. Re-sort so the lag()/lead() checks
    # below see neighbors in time order and plotly doesn't draw a line from
    # the series end back to that orphan point.
    arrange(category, code, site, timestamp) |>
    # fill gaps in a piezometer's own Baro reading from the BaroTroll, the
    # source of truth for all piezometers -- so a gap in one device's own
    # Baro channel (e.g. PZ-C3's 2026-02-05 to 2026-03-15 gap) doesn't read
    # as missing data for that date. Stage gages keep their own Baro as-is.
    left_join(barotroll_baro, by = "timestamp") |>
    mutate(baro = if_else(category == "Piezometer", coalesce(baro, baro_fallback), baro)) |>
    select(-baro_fallback) |>
    # if troll is freezing, depth reading is invalid
    group_by(category, code, site) |>
    mutate(depth = if_else((water_temperature > 32) &
                             coalesce(lag(water_temperature) > 32, TRUE),
                           depth, NA)) |>
    ungroup() |>
    # don't show troll temp if there is no water
    mutate(water_temperature = if_else(depth > 0, water_temperature, NA)) |>
    mutate(site = factor(site, levels = unique(sensors$site))) |>
    mutate(timestamp = with_tz(timestamp, "America/Los_Angeles")) |>
    #############
    # LAKE LEVELS
    left_join(ll_data |> select(timestamp, lake_level = value), by = join_by(timestamp)) |>
    ##############################
    # GAGE WATER SURFACE ELEVATION
    left_join(sites |> select(code, twg_elev), by = join_by(code)) |>
    mutate(wse_ft_navd88 = if_else(depth > 0, depth + twg_elev, NA)) |>
    #################################
    # GROUNDWATER DEPTH AND ELEVATION
    # correct piezometer for well depth and calculate piezometer GWE
    inner_join(sensors |> filter(type == "troll") |> select(code, name), by = join_by(code)) |>
    join_piezo_meta() |>
    # mask readings taken while a transducer wasn't submerged (dry well, or
    # pulled to the surface) and re-reference depth to the sensor's air zero
    # with baro adjusted to the transducer's elevation
    mutate(z_baro_ft = baro_meta$z_baro_ft_navd88[1]) |>
    arrange(category, name, timestamp) |>
    mutate(depth_wet = if_else(category == "Piezometer",
                               rlang::exec(rhydrovu::submerged_depth_ft, timestamp, pressure, baro,
                                           z_baro_ft, tdx_ft_navd88, !!!KUHLANAPO_QA$submerged),
                               depth),
           .by = c(category, name)) |>
    mutate(depth = depth_wet,
           water_temperature = if_else(category == "Piezometer" & is.na(depth_wet),
                                       NA, water_temperature)) |>
    select(-depth_wet, -z_baro_ft, -pressure) |>
    # remove piezometer depth readings caused by trolls being pulled from
    # the well for maintenance
    group_by(category, site) |>
    mutate(depth = if_else(category == "Piezometer",
                           rlang::exec(rhydrovu::clean_piezo_depth, timestamp, depth,
                                         !!!KUHLANAPO_QA$piezo),
                           depth)) |>
    # a second depth with the daily groundwater cycle suppressed, for display
    # (see remove_diurnal); the app uses it with ?smooth
    mutate(depth_smooth = if (with_smooth && first(category) == "Piezometer") rlang::exec(rhydrovu::remove_diurnal, timestamp, depth, !!!KUHLANAPO_QA$diurnal) else depth) |>
    ungroup() |>
    # calculate groundwater elevation
    # depth of 0 means the water is below the transducer (dry well), so the
    # true groundwater elevation is unknown -- show a gap, not a flatline at
    # the transducer elevation
    mutate(gwe_ft_navd88 = if_else(category == "Piezometer" & depth > 0,
                                   tdx_ft_navd88 + depth,
                                   NA),
           gw_depth_ft = if_else(category == "Piezometer",
                                 gse_ft_navd88 - gwe_ft_navd88,
                                 NA),
           # the same two, from the smoothed depth
           gwe_ft_navd88_smooth = if_else(category == "Piezometer" & depth_smooth > 0,
                                          tdx_ft_navd88 + depth_smooth,
                                          NA),
           gw_depth_ft_smooth = if_else(category == "Piezometer",
                                        gse_ft_navd88 - gwe_ft_navd88_smooth,
                                        NA)
           ) |>
    select(-name, -gse_ft_navd88, -tdx_ft_navd88)
}

# The pivoted series used by app.R and data-raw/report_figures.Rmd. With
# `smooth = TRUE` the depth and groundwater columns hold the smoothed values;
# the columns are the same either way.
build_df_pivot <- function(ts_data, ll_data, smooth = FALSE) {
  out <- build_pivot_both(ts_data, ll_data, with_smooth = smooth)
  if (smooth) {
    for (col in names(SMOOTHED_COLUMNS)) out[[col]] <- out[[SMOOTHED_COLUMNS[[col]]]]
  }
  out[setdiff(names(out), SMOOTHED_COLUMNS)]
}


# ---- the cleaned dataset ----------------------------------------------------

# Readings stamped before the network's first real reading are invalid (21 rows
# are stamped 1970-01-01) and are dropped. Real readings from 2025-12-03 11:00 PT (19:00 UTC)
# on are kept.
DEPLOYMENT_START <- as.POSIXct("2025-12-03", tz = "America/Los_Angeles")

# Where both views start showing data: the start of the deployment record, chosen
# by the product owner. Readings before it stay in the dataset; this is exported
# as metadata for the views to apply, never applied by cleaning.
DISPLAY_START <- as.POSIXct("2025-12-05 08:00", tz = "America/Los_Angeles")

# Columns the `?smooth` view uses in place of the plain ones (the daily
# groundwater cycle suppressed; identical to the plain column for stage gages).
SMOOTHED_COLUMNS <- c(depth         = "depth_smooth",
                      gwe_ft_navd88 = "gwe_ft_navd88_smooth",
                      gw_depth_ft   = "gw_depth_ft_smooth")

cleaned_metadata <- function() {
  list(deployment_start = DEPLOYMENT_START,
       display_start    = DISPLAY_START,
       smoothed_columns = SMOOTHED_COLUMNS)
}

# One dataset holding both variants: the columns `build_df_pivot(smooth = FALSE)`
# gives, plus the smoothed ones (`SMOOTHED_COLUMNS`), computed in one pass.
build_cleaned <- function(ts_data, ll_data) {
  ts_data |>
    filter(timestamp >= DEPLOYMENT_START) |>
    build_pivot_both(ll_data, with_smooth = TRUE) |>
    relocate(all_of(unname(SMOOTHED_COLUMNS)), .after = last_col())
}
