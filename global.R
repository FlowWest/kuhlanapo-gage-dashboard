library(tidyverse)
library(janitor)

sites <- tribble(
  ~category,    ~code,   ~site,                 ~site_label,                  ~site_descrip,                    ~twg_elev,
  "Stage Gage", "MC-01", "Lower Manning Creek", "Manning Creek West Branch",  "5400 ft DS Soda Bay Rd",         1327.83,   
  "Stage Gage", "MC-03", "Upper Manning Creek", "Manning Creek Mainstem",     "3800 ft DS Soda Bay Rd",         1329.39,   
  "Stage Gage", "MC-02", "Secondary Channel",   "Secondary Channel",          "4300 ft DS Soda Bay Rd",         1331.89,   
  "Piezometer", "PZ-A1", "Piezometer A1",       "Piezometer A1",              "E, 300 ft S of Clear Lake",   NA,        
  "Piezometer", "PZ-A2", "Piezometer A2",       "Piezometer A2",              "E, 1000 ft S of Clear Lake",  NA,        
  "Piezometer", "PZ-A3", "Piezometer A3",       "Piezometer A3",              "E, 2000 ft S of Clear Lake",  NA,        
  "Piezometer", "PZ-B1", "Piezometer B1",       "Piezometer B1",              "W, 800 ft S of Clear Lake",   NA,        
  "Piezometer", "PZ-B2", "Piezometer B2",       "Piezometer B2",              "W, 1400 ft S of Clear Lake",  NA,        
  "Piezometer", "PZ-B3", "Piezometer B3",       "Piezometer B3",              "W, 2600 ft S of Clear Lake",  NA,        
  "Piezometer", "PZ-B4", "Piezometer B4",       "Piezometer B4",              "W, 3500 ft S of Clear Lake",  NA,        
  "Piezometer", "PZ-C1", "Piezometer C1",       "Piezometer C1",              "W, 1000 ft W of Transect B",  NA,        
  "Piezometer", "PZ-C2", "Piezometer C2",       "Piezometer C2",              "W, 1500 ft W of Transect B",  NA,        
  "Piezometer", "PZ-C3", "Piezometer C3",       "Piezometer C3",              "W, 2400 ft W of Transect B",  NA,        
) |>
  mutate(category = as_factor(category))

sensors <- tribble(
  ~code,   ~name,           ~type,
  "MC-01", "2025SGMC01",    "troll",
  "MC-01", "2025SGMC01_VL", "vulink",
  "MC-03", "2025SGMC03",    "troll",
  "MC-03", "2025SGMC03_VL", "vulink",
  "MC-02", "2025SGMC02",    "troll",
  "MC-02", "2025SGMC02_VL", "vulink",
  "PZ-A1", "2025PZA01",     "troll",
  "PZ-A2", "2025PZA02",     "troll",
  "PZ-A3", "2025PZA03",     "troll",
  "PZ-B1", "2025PZB01",     "troll",
  "PZ-B2", "2025PZB02",     "troll",
  "PZ-B3", "2025PZB03",     "troll",
  "PZ-B4", "2025PZB04",     "troll",
  "PZ-C1", "2025PZC01",     "troll",
  "PZ-C2", "2025PZC02",     "troll",
  "PZ-C3", "2025PZC03",     "troll",
  "PZ-B4", "2025BAROK01",   "barotroll"
) |> 
  mutate(across(everything(), as.character)) |>
  inner_join(sites |>
               select(code, category, site), 
             by = join_by(code))

gages <- sensors |>
  filter(category == "Stage Gage") 

piezos <- sensors |>
  filter(category == "Piezometer") 

site_labels <- sites |>
  select(code, site_label) |>
  deframe()

site_descrips <- sites |>
  select(code, site_descrip) |>
  deframe()

sites_stage <- sites |> filter(category == "Stage Gage")

site_colors <- RColorBrewer::brewer.pal(n = length(sites_stage$code), name = "Paired")
names(site_colors) <- sites_stage$code

sites_piezo <- sites |> filter(category == "Piezometer")

piezo_colors <- tribble(
  ~code, ~color,
  "PZ-A1", "#c90074", 
  "PZ-A2", "#ff731c", 
  "PZ-A3", "#ffd28f", 
  "PZ-B1", "#001284", 
  "PZ-B2", "#007793", 
  "PZ-B3", "#55abf2", 
  "PZ-B4", "#d2e0ff", 
  "PZ-C1", "#47d09c", 
  "PZ-C2", "#acf186", 
  "PZ-C3", "#e2e592", 
) |> deframe()

piezo_meta <- tribble(
  # effective_date: first date (America/Los_Angeles) a row applies. NA = applies
  # from the beginning of record. Readings are never retroactively re-referenced.
  ~name,        ~gse_ft_navd88,  ~tdx_ft_navd88, ~effective_date,
  "2025PZA01",  1329.250,        1323.550,       NA,
  "2025PZA02",  1326.214,        1321.964,       NA,
  "2025PZA02",  1326.254,        1322.024,       ymd("2026-11-17"),
  "2025PZA03",  1328.249,        1321.604,       NA,
  "2025PZA03",  1328.319,        1321.789,       ymd("2026-11-17"),
  "2025PZB01",  1326.417,        1322.147,       NA,
  "2025PZB02",  1326.019,        1323.079,       NA,
  "2025PZB03",  1329.669,        1322.189,       NA,
  "2025PZB04",  1331.618,        1322.918,       NA,
  "2025PZC01",  1330.484,        1322.609,       NA,
  "2025PZC02",  1328.072,        1323.287,       NA,
  "2025PZC03",  1333.552,        1327.207,       NA,
) |>
  mutate(effective_date = as.Date(effective_date),
         # start of the effective day, local time; -Inf = start of record
         effective_from = if_else(is.na(effective_date),
                                  as.POSIXct(-Inf, tz = "America/Los_Angeles"),
                                  force_tz(as.POSIXct(effective_date), "America/Los_Angeles")))

# Elevation (ft NAVD88) of each barometric-reference Troll, used to adjust baro
# to each transducer's elevation (see submerged_depth_ft()). NA means no
# elevation correction is applied.
# 2025BAROK01 hangs at the PZ-B4 site, ~3 ft above B4's ground surface
# (1331.618 ft). APPROXIMATE -- replace with the surveyed elevation. The
# transducer elevations (tdx_ft_navd88 in piezo_meta, 1321.6-1327.2) are
# ~7-13 ft below that, i.e. a correction of about 0.01 ft of water.
baro_meta <- tribble(
  ~name,         ~z_baro_ft_navd88,
  "2025BAROK01", 1331.618 + 3,
)

# Attach the piezometer survey values in effect at each reading's timestamp.
# Needs `name` and `timestamp` columns; adds gse_ft_navd88 and tdx_ft_navd88.
join_piezo_meta <- function(df) {
  df |>
    left_join(piezo_meta |> select(name, gse_ft_navd88, tdx_ft_navd88, effective_from),
              by = join_by(name, closest(timestamp >= effective_from))) |>
    select(-effective_from)
}

match_lab_lightness <- function(in_color,
                                template_color = NULL,
                                out_L = NULL) {
  
  if (!requireNamespace("colorspace", quietly = TRUE)) {
    stop("Package 'colorspace' is required.")
  }
  
  # Input validation
  if (is.null(template_color) && is.null(out_L)) {
    stop("Supply either 'template_color' or 'out_L'.")
  }
  if (!is.null(template_color) && !is.null(out_L)) {
    stop("Supply only one of 'template_color' or 'out_L', not both.")
  }
  
  # Convert input color to LAB
  lab_in <- as(
    colorspace::hex2RGB(in_color),
    "LAB"
  )@coords
  
  # Determine target L*
  if (!is.null(template_color)) {
    lab_template <- as(
      colorspace::hex2RGB(template_color),
      "LAB"
    )@coords
    target_L <- lab_template[1]
  } else {
    target_L <- out_L
  }
  
  # Replace L*, preserve a* and b*
  lab_out <- lab_in
  lab_out[1] <- target_L
  
  # Convert back to hex
  hex_out <- colorspace::hex(
    colorspace::LAB(
      L = lab_out[1],
      A = lab_out[2],
      B = lab_out[3]
    )
  )
  
  return(hex_out)
}

interpolate_idw_at_time <- function(
    idw_obj,
    ts_data,
    t0,
    return_matrix = TRUE,
    clip_distance = 1000
) {
  sites_df <- idw_obj$sites
  site_ids <- as.character(sites_df$id)
  weights_raw <- idw_obj$weights_raw
  dims <- idw_obj$dims
  
  # ---- 1. Extract last observation per site ----
  last_obs <- ts_data |>
    filter(code %in% site_ids, timestamp <= t0) |>
    arrange(code, desc(timestamp)) |>
    group_by(code) |>
    slice_head(n = 1) |>
    ungroup()
  
  # initialize vectors
  z_last <- setNames(rep(NA_real_, length(site_ids)), site_ids)
  age_minutes <- setNames(rep(NA_real_, length(site_ids)), site_ids)
  
  if (nrow(last_obs) > 0) {
    z_last[last_obs$code] <- last_obs$value
    age_minutes[last_obs$code] <-
      as.numeric(difftime(t0, last_obs$timestamp, units = "mins"))
  }
  
  # ---- 2. Age-weight computation ----
  tau <- sites_df$tau_minutes
  max_age <- sites_df$max_age_minutes
  
  age_weight <- rep(0, length(site_ids))
  valid_age <- !is.na(age_minutes)
  
  age_weight[valid_age] <- exp(-age_minutes[valid_age] / tau[valid_age])
  age_weight[valid_age & age_minutes > max_age] <- 0
  
  # invalidate missing values
  invalid <- is.na(z_last) | age_weight == 0
  if (all(invalid)) {
    out <- rep(NA_real_, nrow(weights_raw))
    if (return_matrix) {
      return(matrix(out, nrow = dims[1], ncol = dims[2], byrow = FALSE))
    }
    return(out)
  }
  
  # ---- 3. Apply age-weighted IDW ----
  # scale columns of raw weights by age weights
  weights_eff <- sweep(weights_raw, 2, age_weight, `*`)
  weights_eff[, invalid] <- 0
  
  denom <- rowSums(weights_eff)
  denom[denom == 0] <- NA_real_
  
  z_eff <- z_last
  z_eff[invalid] <- 0
  
  numer <- as.vector(weights_eff %*% z_eff)
  z_grid <- numer / denom
  z_grid[is.nan(z_grid)] <- NA_real_
  
  z_grid[idw_obj$min_dist > clip_distance] <- NA_real_
  
  # ---- 4. Return ----
  if (return_matrix) {
    matrix(z_grid, nrow = dims[1], ncol = dims[2], byrow = FALSE)
  } else {
    z_grid
  }
}

# Wet/dry state with hysteresis: a reading becomes wet when depth rises above
# `on` and stays wet until it falls to `off` or below. A single cutoff makes a
# series that hovers near it flicker in and out; the gap between on and off
# stops that. Short wet runs (< min_run readings) are then dropped; short dry
# runs stay dry -- those are real air readings.
wet_state <- function(depth_ft, on, off, min_run = 4) {
  n <- length(depth_ft)
  wet <- logical(n)
  state <- FALSE
  for (i in seq_len(n)) {
    d <- depth_ft[i]
    if (is.na(d)) {
      state <- FALSE
    } else if (state) {
      state <- d > off
    } else {
      state <- d > on
    }
    wet[i] <- state
  }
  r <- rle(wet)
  wet & rep(r$lengths, r$lengths) >= min_run
}

# Mask piezometer readings taken while the transducer was not submerged -- dry
# well or troll pulled to the surface; both become NA, so they aren't told apart.
#
# `pressure_psi` is the troll's baromerged (gauge) pressure and `baro_psi` the
# barometric pressure it was merged against. diff_ft = (P_trans - P_baro_adj) /
# 2.99 kPa/ft is the water depth over the sensor plus a sensor-specific zero
# offset (`air_zero`), which is estimated empirically per call (i.e. per
# sensor) as the mode of the near-zero cluster -- not the median, which gets
# dragged up by genuine shallow water.
#
# Elevation correction: baro is taken at z_baro_ft and the transducer sits at
# z_trans_ft (same vertical datum). Baro is adjusted to the transducer's
# elevation, P_baro_adj = P_baro * exp(g dz / (R T)), dz = z_baro - z_trans (m).
# This assumes the baromerge itself applied NO elevation term (it subtracts
# baro as logged). A constant elevation difference is also absorbed by
# air_zero, so with both active the explicit term only matters for the part
# air_zero can't see (poorly constrained air_zero, or z_trans changing between
# deployments). If z_baro_ft is NA no elevation correction is applied.
#
# Returns water depth above the sensor (ft), NA wherever not submerged (or
# inside a field-visit pressure plateau, see below).
# Inputs must be ordered by time within a single sensor.
submerged_depth_ft <- function(timestamp, pressure_psi, baro_psi, z_baro_ft, z_trans_ft,
                               plateau_step_psi = 2, plateau_max_hr = 12,
                               wet_on_ft = 0.14, wet_off_ft = 0.07, min_wet_run = 4,
                               air_window_ft = 0.15, min_air_n = 30,
                               kpa_per_ft = 2.99, air_temp_k = 288.15) {
  psi_to_kpa <- 6.894757
  p_gauge <- pressure_psi * psi_to_kpa
  p_baro  <- baro_psi * psi_to_kpa

  # Task 2: adjust baro to the transducer's elevation (skip if unknown)
  dz_m <- (z_baro_ft - z_trans_ft) * 0.3048
  adj  <- ifelse(is.na(dz_m) | is.na(p_baro), 0,
                 p_baro * (exp(9.80665 * dz_m / (287.05 * air_temp_k)) - 1))
  # (P_trans_abs - P_baro_adj) with P_trans_abs = P_gauge + P_baro
  diff_ft <- (p_gauge - adj) / kpa_per_ft

  # air zero. Preferred: readings taken at the surface -- a sudden drop to
  # ~0 from over 1 ft of water within the previous 3 readings (troll pulled).
  # These are unambiguous even for a well that never dries out, where the
  # near-zero cluster is real shallow water, not the instrument's air offset.
  # Fallback: mode of the density of near-zero readings (a dry well's stable
  # plateau). If neither is available, no offset is removed.
  near_zero <- !is.na(diff_ft) & abs(diff_ft) <= air_window_ft
  prev_hi <- pmax(dplyr::lag(diff_ft, 1), dplyr::lag(diff_ft, 2),
                  dplyr::lag(diff_ft, 3), na.rm = TRUE)
  surface <- diff_ft[near_zero & !is.na(prev_hi) & prev_hi > 1]
  near <- diff_ft[near_zero]
  air_zero <- if (length(surface) >= 1) {
    stats::median(surface)
  } else if (length(near) >= min_air_n) {
    dens <- stats::density(near, bw = 0.01, from = -air_window_ft, to = air_window_ft)
    dens$x[which.max(dens$y)]
  } else 0

  depth_ft <- diff_ft - air_zero
  # readings inside a field-visit plateau (below) are forced dry
  bogus <- rep(FALSE, length(depth_ft))

  # Field-visit plateaus: during a download visit the pressure jumps by
  # several psi in one reading -- identically across wells of very different
  # depth, with no temperature change, so it is not a real water column -- and
  # holds for hours until the troll is pulled to the surface or returns to its
  # baseline. No real water level rises 2 psi (~4.6 ft) in 15 minutes, so a
  # step that RETURNS within `plateau_max_hr` is bogus, from the step through
  # the last reading before the return. A step that does not return (troll
  # simply redeployed after a pull) is left alone.
  n <- length(pressure_psi)
  d_p <- c(NA_real_, diff(pressure_psi))
  for (i in which(!is.na(d_p) & d_p > plateau_step_psi)) {
    p_before <- pressure_psi[i - 1]
    midpoint <- p_before + d_p[i] / 2
    later <- which(seq_len(n) > i & timestamp <= timestamp[i] + plateau_max_hr * 3600 &
                     !is.na(pressure_psi) & pressure_psi < midpoint)
    if (length(later)) bogus[i:(min(later) - 1)] <- TRUE
  }

  depth_ft[bogus] <- NA_real_
  wet <- wet_state(depth_ft, wet_on_ft, wet_off_ft, min_wet_run)

  if_else(wet, depth_ft, NA_real_)
}

# Null out piezometer depth readings that don't line up with their nearest
# in-time neighbor -- caused by trolls being pulled from the well for
# periodic data download/recalibration, which shows up as either a single
# round-trip dip/spike or a step change with one bad transition reading.
# A neighbor only counts if it's within `max_gap_min`, so genuine drift
# across a real data gap (sensor offline, not just misreading) isn't flagged.
#
# A neighbor is only trusted as a reference if it's itself corroborated by
# the reading one step further out (e.g. lag_d vs lag(depth, 2)) -- without
# this, two consecutive bad readings that happen to agree with each other
# (common right after a troll is redeployed: a reading or two of transition
# noise before the signal stabilizes) pass the single-neighbor check and
# neither gets flagged. If that corroborating point is unavailable, the
# neighbor is NOT trusted (errs toward nulling at a gap boundary rather
# than letting an unconfirmed transition reading through).
# `timestamp`/`depth` must be ordered by time within one piezometer's series.
clean_piezo_depth <- function(timestamp, depth, hard_max = 18,
                               jump_thresh = 1, max_gap_min = 60) {
  dt_lag  <- as.numeric(difftime(timestamp, lag(timestamp),  units = "mins"))
  dt_lead <- as.numeric(difftime(lead(timestamp), timestamp, units = "mins"))
  lag_d   <- lag(depth)
  lead_d  <- lead(depth)

  dt_lag2  <- as.numeric(difftime(timestamp, lag(timestamp, 2),  units = "mins"))
  dt_lead2 <- as.numeric(difftime(lead(timestamp, 2), timestamp, units = "mins"))
  lag_d2   <- lag(depth, 2)
  lead_d2  <- lead(depth, 2)

  close_lag  <- !is.na(dt_lag)  & dt_lag  <= max_gap_min
  close_lead <- !is.na(dt_lead) & dt_lead <= max_gap_min

  lag_corroborated  <- !is.na(dt_lag2)  & dt_lag2  <= max_gap_min & !is.na(lag_d2)  & abs(lag_d  - lag_d2)  <= jump_thresh
  lead_corroborated <- !is.na(dt_lead2) & dt_lead2 <= max_gap_min & !is.na(lead_d2) & abs(lead_d - lead_d2) <= jump_thresh

  ok_via_lag  <- close_lag  & !is.na(lag_d)  & lag_d  <= hard_max & abs(depth - lag_d)  <= jump_thresh & lag_corroborated
  ok_via_lead <- close_lead & !is.na(lead_d) & lead_d <= hard_max & abs(depth - lead_d) <= jump_thresh & lead_corroborated
  no_close_neighbor <- !close_lag & !close_lead

  case_when(
    depth > hard_max ~ NA_real_,
    no_close_neighbor ~ depth,
    !ok_via_lag & !ok_via_lead ~ NA_real_,
    TRUE ~ depth
  )
}

# Visually suppress the daily (24 h + 12 h) cycle in a piezometer series.
# High-passes the series (minus its centered 24 h mean, so storm steps don't
# leak into the fit), fits sine/cos terms at each period in a rolling window
# (robust: the worst 10% of residuals are dropped and the fit repeated),
# interpolates the coefficients between window centers and subtracts the
# fitted wave from the RAW series. Real events pass through untouched, unlike
# a plain 24 h running mean, which smears them. Assumes a regular ~15 min
# series ordered by time within one piezometer.
remove_diurnal <- function(timestamp, y, periods_h = c(24, 12), win_h = 96,
                           step_h = 12, k = 96L, min_n = 150) {
  tt <- as.numeric(timestamp) / 3600
  hp <- y - data.table::frollmean(y, k, align = "center", na.rm = TRUE)
  ok <- !is.na(hp)
  if (sum(ok) < min_n) return(y)
  X <- do.call(cbind, lapply(periods_h, \(p) cbind(sin(2 * pi * tt / p), cos(2 * pi * tt / p))))
  cen <- seq(min(tt[ok]), max(tt[ok]), by = step_h)
  lo <- findInterval(cen - win_h / 2, tt) + 1L
  hi <- findInterval(cen + win_h / 2, tt)
  cf <- matrix(NA_real_, length(cen), ncol(X))
  for (i in seq_along(cen)) {
    ii <- lo[i]:hi[i]
    ii <- ii[ok[ii]]
    if (length(ii) < min_n) next
    b <- qr.coef(qr(X[ii, ]), hp[ii])
    r <- abs(hp[ii] - X[ii, ] %*% b)
    keep <- ii[r <= quantile(r, 0.9)]
    cf[i, ] <- qr.coef(qr(X[keep, ]), hp[keep])
  }
  g <- !is.na(cf[, 1])
  if (sum(g) < 2) return(y)
  comp <- rowSums(sapply(seq_len(ncol(X)), \(j) approx(cen[g], cf[g, j], tt, rule = 2)$y * X[, j]))
  y - comp
}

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

# Storage-only compaction for the published gage_data.rds: repeated strings
# (device/site/parameter names, ids, units) as factors. Lossless -- every row
# and column is kept -- but readRDS() of the factor form is ~6x faster and the
# file a little smaller, because a factor stores each distinct string once.
# unfactor_hydrovu_strings() reverses it, so rhydrovu (and anything else that
# expects plain character columns) sees the schema it always has.
factor_hydrovu_strings <- function(df) {
  dplyr::mutate(df, dplyr::across(dplyr::where(is.character), as.factor))
}
unfactor_hydrovu_strings <- function(df) {
  dplyr::mutate(df, dplyr::across(
    dplyr::where(is.factor) & !dplyr::any_of("category"), as.character))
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
build_df_pivot <- function(ts_data, ll_data, smooth = FALSE) {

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
                               submerged_depth_ft(timestamp, pressure, baro, z_baro_ft, tdx_ft_navd88),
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
                           clean_piezo_depth(timestamp, depth),
                           depth)) |>
    # optionally suppress the daily groundwater cycle for display (see
    # remove_diurnal); the app turns it on with ?smooth
    mutate(depth = if (smooth && first(category) == "Piezometer") remove_diurnal(timestamp, depth) else depth) |>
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
                                 NA)
           ) |>
    select(-name, -gse_ft_navd88, -tdx_ft_navd88)
}


## TRANSECT CROSS SECTIONS =====================================================

transects <- c(A = "Transect A", B = "Transect B", C = "Transect C")

# Piezometers along each transect, in order from its start (the lake end for
# A and B; C runs west from PZ-B2, which it shares with B)
transect_sites <- tribble(
  ~transect, ~code,
  "A", "PZ-A1", "A", "PZ-A2", "A", "PZ-A3",
  "B", "PZ-B1", "B", "PZ-B2", "B", "PZ-B3", "B", "PZ-B4",
  "C", "PZ-B2", "C", "PZ-C1", "C", "PZ-C2", "C", "PZ-C3",
) |>
  mutate(transect_pos = row_number(), .by = transect)

# Well at station 0 on each transect (B and C share PZ-B2, so they line up)
transect_zero <- c(A = "PZ-A1", B = "PZ-B2", C = "PZ-B2")

# Compass direction each transect runs in, from its first well to its last
# (the way its stations increase): "North", "South", "East" or "West", by
# whichever of the east/north components is larger
transect_heading <- function(tr) {
  xy <- site_coords[match(transect_sites$code[transect_sites$transect == tr],
                          site_coords$code), ]
  dx <- xy$x_ft[nrow(xy)] - xy$x_ft[1]
  dy <- xy$y_ft[nrow(xy)] - xy$y_ft[1]
  if (abs(dx) > abs(dy)) {
    if (dx > 0) "East" else "West"
  } else {
    if (dy > 0) "North" else "South"
  }
}
opposite_heading <- c(North = "South", South = "North", East = "West", West = "East")

# "A2" for one transect; "A2 (A), B2 (B, C)" for several
zero_label <- function(trs) {
  z <- sub("^PZ-", "", transect_zero[trs])
  if (length(unique(z)) == 1) return(z[1])
  paste(vapply(unique(z), \(w) sprintf("%s (%s)", w, paste(trs[z == w], collapse = ", ")),
               character(1)), collapse = ", ")
}

# Piezometer positions (ft, NAD83(2011) California State Plane Zone II,
# EPSG:6418), as in data-raw/idw_precomputed.rds
site_coords <- tribble(
  ~code,   ~x_ft,        ~y_ft,
  "PZ-A1", 6305747.537,  2136054.416,
  "PZ-A2", 6305752.098,  2135253.469,
  "PZ-A3", 6305753.814,  2134222.733,
  "PZ-B1", 6304370.438,  2136760.471,
  "PZ-B2", 6304397.927,  2136098.060,
  "PZ-B3", 6304486.650,  2134937.161,
  "PZ-B4", 6304506.063,  2134033.722,
  "PZ-C1", 6303454.197,  2135989.477,
  "PZ-C2", 6302945.446,  2135883.486,
  "PZ-C3", 6302087.570,  2135668.835,
)

# Terrain profiles, one polyline per transect ordered from its start: columns
# transect, x_ft, y_ft (same coordinates as site_coords), elev_ft_navd88 (see
# data-raw/prep_transect_profiles.R). Where a transect has a profile, its
# ground line comes from the profile, and each well's station is its position
# along the profile line (projected onto the nearest point of it), measured
# from the transect's zero well (transect_zero). Without one, the ground line
# joins the surveyed well ground surfaces, and stations are straight-line
# distances from the first well, shifted so the zero well is at 0.
transect_profile_file <- here::here("data", "transect_profiles.csv")
transect_profiles <- if (file.exists(transect_profile_file)) {
  readr::read_csv(transect_profile_file, show_col_types = FALSE) |>
    mutate(station_ft = c(0, cumsum(sqrt(diff(x_ft)^2 + diff(y_ft)^2))),
           .by = transect)
} else {
  NULL
}

# Station (distance along the polyline px, py) of the point on the polyline
# nearest to each (x, y)
polyline_station <- function(px, py, x, y) {
  x0 <- head(px, -1); y0 <- head(py, -1)
  dx <- diff(px); dy <- diff(py)
  len2 <- pmax(dx^2 + dy^2, 1e-9)
  cum <- c(0, cumsum(sqrt(dx^2 + dy^2)))
  vapply(seq_along(x), function(k) {
    t <- pmin(pmax(((x[k] - x0) * dx + (y[k] - y0) * dy) / len2, 0), 1)
    i <- which.min((x0 + t * dx - x[k])^2 + (y0 + t * dy - y[k])^2)
    cum[i] + t[i] * sqrt(len2[i])
  }, numeric(1))
}

transect_profile <- function(tr) {
  if (is.null(transect_profiles)) return(NULL)
  prof <- transect_profiles[transect_profiles$transect == tr, ]
  if (nrow(prof) > 1) prof else NULL
}

# One row per transect and well, with its station and its surveyed ground
# surface and transducer elevations (latest survey values)
xsec_sites <- transect_sites |>
  inner_join(site_coords, by = join_by(code)) |>
  left_join(sensors |> filter(type == "troll") |> select(code, name), by = join_by(code)) |>
  left_join(piezo_meta |>
              slice_max(effective_from, n = 1, by = name) |>
              select(name, gse_ft_navd88, tdx_ft_navd88),
            by = join_by(name)) |>
  arrange(transect, transect_pos) |>
  mutate(
    # station of the zero well along the profile line
    profile_offset_ft = {
      prof <- transect_profile(transect[1])
      z <- which(code == transect_zero[[transect[1]]])
      if (!is.null(prof)) polyline_station(prof$x_ft, prof$y_ft, x_ft[z], y_ft[z]) else 0
    },
    station_ft = {
      prof <- transect_profile(transect[1])
      z <- which(code == transect_zero[[transect[1]]])
      if (!is.null(prof)) {
        polyline_station(prof$x_ft, prof$y_ft, x_ft, y_ft) - profile_offset_ft
      } else {
        d <- sqrt((x_ft - x_ft[1])^2 + (y_ft - y_ft[1])^2)
        d - d[z]
      }
    }, .by = transect) |>
  select(-name)

# Ground line per transect: the terrain profile where there is one, otherwise
# the well ground surfaces
transect_ground <- function(tr) {
  prof <- transect_profile(tr)
  if (!is.null(prof)) {
    offset <- xsec_sites$profile_offset_ft[xsec_sites$transect == tr][1]
    return(tibble(station_ft = prof$station_ft - offset, elev = prof$elev_ft_navd88,
                  from_profile = TRUE))
  }
  xsec_sites |>
    filter(transect == tr, !is.na(gse_ft_navd88)) |>
    transmute(station_ft, elev = gse_ft_navd88, from_profile = FALSE)
}

# Reading nearest in time to t0 (within window_min) at each piezometer,
# preferring readings that have a water level. A piezometer whose readings
# near t0 all lack one is dry at the sensor (or its troll was out of the well).
# The lake level is the reading nearest t0, as attribute "lake_level". It comes
# from any row, not just the piezometers': lake_level is joined on exact
# timestamps, and the lake gage's :00/:15/:30/:45 schedule rarely matches the
# piezometers' own.
xsec_snapshot <- function(df, t0, window_min = 30) {
  near <- df |>
    filter(timestamp >= t0 - window_min * 60, timestamp <= t0 + window_min * 60) |>
    mutate(dt = abs(as.numeric(difftime(timestamp, t0, units = "mins"))))
  lake <- near |> filter(!is.na(lake_level)) |> slice_min(dt, n = 1, with_ties = FALSE)
  out <- near |>
    filter(category == "Piezometer") |>
    arrange(code, is.na(gwe_ft_navd88), dt) |>
    slice_head(n = 1, by = code) |>
    transmute(code = as.character(code), timestamp, elev = gwe_ft_navd88,
              temp = water_temperature)
  attr(out, "lake_level") <- if (nrow(lake) > 0) lake$lake_level else NA_real_
  out
}

# Stacked cross-section panels, one per transect, sharing the distance axis.
#   transects_shown  transect ids, top to bottom
#   snap             xsec_snapshot() at t0
#   env              per-well water level range over the selected dates
#                    (code, lo, hi); sets the vertical span (the band it
#                    used to draw is commented out)
#   temp_profile     add a small panel on top: water temperature at t0 by
#                    station, for the first transect shown (meant for the
#                    single-transect view)
#   temp_range       that panel's y range (the range over the selected
#                    dates, so it holds still as the time changes)
# Stations run from each transect's zero well (transect_zero), on a reversed
# x axis. The water table is shaded below as the aquifer.
# The lake level at t0 is a horizontal line, filled in where it is above the
# ground.
xsec_plot <- function(transects_shown, snap, env, temp_profile = FALSE,
                      temp_range = NULL, mobile = FALSE) {

  lake <- attr(snap, "lake_level")
  n <- length(transects_shown)
  gap <- if (n > 1) 0.08 else 0
  # room at the top for the temperature panel
  temp_h <- if (temp_profile) 0.17 else 0
  avail <- 1 - if (temp_profile) temp_h + 0.09 else 0
  h <- (avail - (n - 1) * gap) / n

  label_of <- function(code) sub("^PZ-", "", code)

  # every panel gets the same vertical span (centered on its own data), so
  # slopes compare between panels by eye
  panel_vals <- lapply(transects_shown, function(tr) {
    codes <- xsec_sites$code[xsec_sites$transect == tr]
    c(transect_ground(tr)$elev, xsec_sites$tdx_ft_navd88[xsec_sites$transect == tr],
      env$lo[env$code %in% codes], env$hi[env$code %in% codes],
      snap$elev[snap$code %in% codes], lake)
  })
  spans <- vapply(panel_vals, \(v) if (any(is.finite(v))) diff(range(v, na.rm = TRUE)) else NA_real_,
                  numeric(1))
  span <- max(5, spans, na.rm = TRUE) * 1.12

  # no modebar: it would sit on the legend (drag to zoom, double-click resets)
  p <- plot_ly() |>
    config(displayModeBar = FALSE, scrollZoom = FALSE)
  layout_args <- list()
  annotations <- list()
  dir_annotations <- list()

  for (k in seq_len(n)) {
    tr <- transects_shown[k]
    xa <- if (k == 1) "x" else paste0("x", k)
    ya <- if (k == 1) "y" else paste0("y", k)
    first <- k == 1 # legend entries come from the first panel only
    st <- xsec_sites |>
      filter(transect == tr) |>
      left_join(snap, by = join_by(code)) |>
      left_join(env, by = join_by(code))
    ground <- transect_ground(tr)

    # ground surface, shaded down to the bottom of the panel
    if (nrow(ground) > 0) {
      p <- add_trace(p, x = ground$station_ft, y = ground$elev, xaxis = xa, yaxis = ya,
                     type = "scatter", mode = "lines", fill = "tozeroy",
                     fillcolor = "rgba(128,128,128,0.18)",
                     line = list(color = "#707070", width = 1.5,
                                 dash = if (any(ground$from_profile)) "solid" else "dash"),
                     name = if (any(ground$from_profile)) "Ground (terrain)"
                            else "Ground (joined at wells)",
                     legendgroup = "ground", showlegend = first,
                     hoverinfo = "skip")
    }

    # lake: filled from the ground up to the lake level wherever the lake is
    # higher (a copy of the ground line for the fill to start from, then the
    # lake surface over it), and a line at the lake level across the panel
    if (!is.na(lake) && nrow(ground) > 1) {
      p <- add_trace(p, x = ground$station_ft, y = ground$elev, xaxis = xa, yaxis = ya,
                     type = "scatter", mode = "lines", line = list(width = 0),
                     showlegend = FALSE, hoverinfo = "skip")
      p <- add_trace(p, x = ground$station_ft, y = pmax(ground$elev, lake),
                     xaxis = xa, yaxis = ya, type = "scatter", mode = "lines",
                     fill = "tonexty", fillcolor = "rgba(33,113,181,0.35)",
                     line = list(width = 0),
                     name = "Lake (where above ground)", legendgroup = "lakefill",
                     showlegend = first, hoverinfo = "skip")
    }
    if (!is.na(lake)) {
      xr <- range(c(ground$station_ft, st$station_ft), na.rm = TRUE)
      p <- add_trace(p, x = xr, y = c(lake, lake), xaxis = xa, yaxis = ya,
                     type = "scatter", mode = "lines",
                     line = list(color = "black", width = 1.5, dash = "dash"),
                     name = sprintf("Lake level (%.2f ft)", lake), legendgroup = "lake",
                     showlegend = first,
                     text = sprintf("Clear Lake level: %.2f ft NAVD88", lake), hoverinfo = "text")
    }

    # range of groundwater levels over the selected dates (commented out: too
    # busy; the aquifer shading below the water table replaces it)
    # band <- st |> filter(!is.na(lo), !is.na(hi)) |> arrange(station_ft)
    # if (nrow(band) > 1) {
    #   p <- add_trace(p, x = c(band$station_ft, rev(band$station_ft)),
    #                  y = c(band$hi, rev(band$lo)), xaxis = xa, yaxis = ya,
    #                  type = "scatter", mode = "lines", fill = "toself",
    #                  fillcolor = "rgba(66,146,198,0.15)", line = list(width = 0),
    #                  name = "Range over selected dates", legendgroup = "band",
    #                  showlegend = first, hoverinfo = "skip")
    # }

    # well casings: ground surface down to the transducer, labeled at the top
    p <- add_trace(p,
                   x = as.vector(rbind(st$station_ft, st$station_ft, NA)),
                   y = as.vector(rbind(st$gse_ft_navd88, st$tdx_ft_navd88, NA)),
                   xaxis = xa, yaxis = ya, type = "scatter", mode = "lines",
                   line = list(color = "rgba(90,90,90,0.5)", width = 2),
                   name = "Well, to transducer", legendgroup = "casing",
                   showlegend = first, hoverinfo = "skip")
    p <- add_trace(p, x = st$station_ft, y = st$gse_ft_navd88, xaxis = xa, yaxis = ya,
                   type = "scatter", mode = "text", text = label_of(st$code),
                   textposition = "top center",
                   textfont = list(size = 10, color = "#555555"),
                   showlegend = FALSE, hoverinfo = "skip")

    # water table at the selected time, shaded below (down past the bottom of
    # the panel) as the saturated aquifer
    wt <- st |> filter(!is.na(elev)) |> arrange(station_ft)
    if (nrow(wt) > 1) {
      p <- add_trace(p, x = wt$station_ft, y = wt$elev, xaxis = xa, yaxis = ya,
                     type = "scatter", mode = "lines",
                     fill = "tozeroy", fillcolor = "rgba(66,146,198,0.15)",
                     line = list(color = "#2171b5", width = 2.5),
                     name = "Water table at selected time", legendgroup = "wt",
                     showlegend = first, hoverinfo = "skip")
    }

    # one marker trace per well
    for (i in seq_len(nrow(st))) {
      s <- st[i, ]
      when <- if (!is.na(s$timestamp)) format(s$timestamp, "%b %d %H:%M") else ""
      if (!is.na(s$elev)) {
        y <- s$elev
        marker <- list(symbol = "circle", size = 13, color = piezo_colors[[s$code]],
                       line = list(color = "black", width = 1))
        hover <- paste0(
          "<b>", site_labels[[s$code]], "</b> (", when, ")",
          sprintf("<br>GWE: %.2f ft", s$elev),
          sprintf("<br>Depth to water: %.2f ft", s$gse_ft_navd88 - s$elev),
          if (!is.na(s$temp)) sprintf("<br>Water temp: %.1f °F", s$temp),
          if (!is.na(lake))
            sprintf("<br>Lake − GW: %+.2f ft", lake - s$elev),
          sprintf("<br>Station %.0f ft from %s", s$station_ft,
                  label_of(transect_zero[[tr]])))
      } else if (!is.na(s$timestamp)) {
        # readings near the selected time, but none with water over the sensor
        y <- s$tdx_ft_navd88
        marker <- list(symbol = "triangle-down-open", size = 11, color = "#7f7f7f",
                       line = list(width = 2))
        hover <- paste0("<b>", site_labels[[s$code]], "</b> (", when, ")",
                        "<br>Dry at the transducer: GW below ",
                        sprintf("%.2f ft", s$tdx_ft_navd88),
                        "<br>(or the troll was out of the well)")
      } else {
        # no reading near the selected time
        y <- coalesce(s$tdx_ft_navd88 + 1, s$gse_ft_navd88 - 1)
        if (is.na(y)) next
        marker <- list(symbol = "x-thin-open", size = 9, color = "#9e9e9e",
                       line = list(width = 1.5, color = "#9e9e9e"))
        hover <- paste0("<b>", site_labels[[s$code]], "</b><br>No reading within 30 min")
      }
      p <- add_trace(p, x = s$station_ft, y = y, xaxis = xa, yaxis = ya,
                     type = "scatter", mode = "markers", marker = marker,
                     meta = s$code, name = site_labels[[s$code]],
                     showlegend = FALSE, text = hover, hoverinfo = "text")
    }

    # axes
    vals <- panel_vals[[k]]
    mid <- if (any(is.finite(vals))) mean(range(vals, na.rm = TRUE)) else 0
    top <- avail - (k - 1) * (h + gap)
    layout_args[[if (k == 1) "xaxis" else paste0("xaxis", k)]] <- c(
      list(anchor = ya, domain = c(0, 1), zeroline = FALSE,
           autorange = "reversed",
           gridcolor = "rgba(0,0,0,0.08)",
           title = if (k == n) list(text = paste0("Station (ft) from ",
                                                  zero_label(transects_shown)),
                                    standoff = 4) else ""),
      if (k > 1) list(matches = "x"))
    layout_args[[if (k == 1) "yaxis" else paste0("yaxis", k)]] <- list(
      anchor = xa, domain = c(top - h, top), range = mid + c(-span, span) / 2,
      fixedrange = TRUE, zeroline = FALSE, gridcolor = "rgba(0,0,0,0.08)",
      title = list(text = "Elev (ft)", standoff = 4, font = list(size = 11)))

    # panel title, with the head difference from the lake to the first well
    first_well <- st |> slice_min(transect_pos, n = 1, with_ties = FALSE)
    summary <- if (is.na(lake) || is.na(first_well$elev)) {
      ""
    } else {
      dh <- lake - first_well$elev
      sprintf("lake − %s: %+.2f ft (%s)", label_of(first_well$code), dh,
              if (dh > 0) "lake above GW" else "GW above lake")
    }
    # (with the temperature panel this is the single-transect view, whose
    # heading names the transect, so the panel is just "Elevation")
    panel_name <- if (temp_profile) "Elevation" else
      paste0(transects[[tr]], " (", paste(label_of(st$code), collapse = "–"), ")")
    annotations[[k]] <- list(
      x = 0, xref = "paper", xanchor = "left",
      y = top, yref = "paper", yanchor = "bottom",
      text = paste0("<b>", panel_name, "</b>  ",
                    "<span style='color:#666'>", summary, "</span>"),
      showarrow = FALSE, font = list(size = if (mobile) 10 else 12))

    # compass directions in the panel's top corners: the axis is reversed,
    # so higher stations (the way the transect runs) are on the left
    toward <- transect_heading(tr)
    dir_label <- function(txt, x, anchor) list(
      x = x, xref = "paper", xanchor = anchor,
      y = top, yref = "paper", yanchor = "top",
      text = paste0("<b>", txt, "</b>"), showarrow = FALSE,
      font = list(size = if (mobile) 9 else 11, color = "#555555"),
      bgcolor = "rgba(255,255,255,0.7)")
    dir_annotations <- c(dir_annotations, list(
      dir_label(paste("\u2190", toward), 0.005, "left"),
      dir_label(paste(opposite_heading[[toward]], "\u2192"), 0.995, "right")))
  }

  # temperature panel on top: water temperature at t0 along the (first)
  # transect, on the same station axis -- a line through the wells' dots
  if (temp_profile) {
    tr <- transects_shown[1]
    xa <- paste0("x", n + 1)
    ya <- paste0("y", n + 1)
    tp <- xsec_sites |>
      filter(transect == tr) |>
      left_join(snap, by = join_by(code)) |>
      filter(!is.na(temp)) |>
      arrange(station_ft)
    if (nrow(tp) > 1) {
      p <- add_trace(p, x = tp$station_ft, y = tp$temp, xaxis = xa, yaxis = ya,
                     type = "scatter", mode = "lines",
                     line = list(color = "#555555", width = 1.5),
                     showlegend = FALSE, hoverinfo = "skip")
    }
    for (i in seq_len(nrow(tp))) {
      p <- add_trace(p, x = tp$station_ft[i], y = tp$temp[i], xaxis = xa, yaxis = ya,
                     type = "scatter", mode = "markers",
                     marker = list(symbol = "circle", size = 11,
                                   color = piezo_colors[[tp$code[i]]],
                                   line = list(color = "black", width = 1)),
                     showlegend = FALSE, hoverinfo = "text",
                     text = sprintf("<b>%s</b><br>Water temp: %.1f °F",
                                    site_labels[[tp$code[i]]], tp$temp[i]))
    }
    yr <- if (length(temp_range) == 2 && all(is.finite(temp_range))) {
      pad <- max(0.5, diff(temp_range) * 0.15)
      temp_range + c(-pad, pad)
    }
    layout_args[[paste0("xaxis", n + 1)]] <- list(
      anchor = ya, domain = c(0, 1), matches = "x", autorange = "reversed",
      showticklabels = FALSE,
      zeroline = FALSE, gridcolor = "rgba(0,0,0,0.08)")
    layout_args[[paste0("yaxis", n + 1)]] <- c(
      list(anchor = xa, domain = c(1 - temp_h, 1), fixedrange = TRUE,
           zeroline = FALSE, gridcolor = "rgba(0,0,0,0.08)", nticks = 4,
           title = list(text = "°F", standoff = 4, font = list(size = 11))),
      if (!is.null(yr)) list(range = yr))
    annotations[[n + 1]] <- list(
      x = 0, xref = "paper", xanchor = "left",
      y = 1, yref = "paper", yanchor = "bottom",
      text = "<b>Water temperature</b>",
      showarrow = FALSE, font = list(size = if (mobile) 10 else 12))
  }

  do.call(layout, c(list(p), layout_args, list(
    annotations = c(annotations, dir_annotations),
    hovermode = "closest",
    dragmode = if (mobile) "pan" else "zoom",
    showlegend = !mobile,
    legend = list(orientation = "h", x = 1, xanchor = "right", y = 1.0, yanchor = "bottom",
                  font = list(size = 10), bgcolor = "rgba(255,255,255,0)"),
    margin = list(t = if (mobile) 45 else 50, b = 40, l = 55, r = 15)
  )))
}

## TIME SLIDER =================================================================

# A time slider with step buttons (-1 day, -1 hour, play/pause, +1 hour,
# +1 day, latest) for picking the time shown in a snapshot view.
#   bounds   reactive c(min, max) POSIXct the slider spans
#   default  reactive POSIXct to start at (and the "Latest" button's target)
# Returns a reactive with the selected time, debounced so dragging the slider
# doesn't redraw at every step it passes over.
time_slider_ui <- function(id) {
  ns <- NS(id)
  btn <- function(input_id, label, title, icon = NULL) {
    actionButton(ns(input_id), label, icon = icon, title = title,
                 class = "btn-sm btn-outline-secondary")
  }
  div(
    class = "time-slider",
    div(class = "time-slider-input", uiOutput(ns("slider"))),
    div(
      class = "btn-group time-slider-steps", role = "group",
      btn("back_day", "−1d", "Back one day"),
      btn("back_hr", "−1h", "Back one hour"),
      btn("play", NULL, "Play / pause", icon = icon("play")),
      btn("fwd_hr", "+1h", "Forward one hour"),
      btn("fwd_day", "+1d", "Forward one day"),
      btn("latest", "Latest", "Latest time with readings at every site")
    )
  )
}

time_slider_server <- function(id, bounds, default, play_ms = 700, debounce_ms = 300) {
  moduleServer(id, function(input, output, session) {

    output$slider <- renderUI({
      b <- bounds()
      req(length(b) == 2, all(is.finite(b)), b[2] > b[1])
      cur <- isolate(input$t)
      value <- if (!is.null(cur) && cur >= b[1] && cur <= b[2]) cur else default()
      sliderInput(session$ns("t"), NULL, min = b[1], max = b[2], value = value,
                  timeFormat = "%Y-%m-%d %H:%M", step = 900, ticks = FALSE,
                  width = "100%")
    })
    # the toolbar is in a collapsed accordion on phones, and hidden outputs
    # are suspended -- but the views need the slider's value
    outputOptions(output, "slider", suspendWhenHidden = FALSE)

    # The time last asked for, so quick repeated clicks add up instead of each
    # starting from the slider's value before the previous click reached it
    target <- reactiveVal(NULL)
    observeEvent(input$t, target(as.numeric(input$t)))

    set_time <- function(t) {
      b <- as.numeric(bounds())
      req(length(b) == 2, length(t) == 1)
      v <- min(max(as.numeric(t), b[1]), b[2])
      target(v)
      # (timeFormat again: an update without it reverts the labels to the default)
      updateSliderInput(session, "t", value = as.POSIXct(v, origin = "1970-01-01", tz = "UTC"),
                        timeFormat = "%Y-%m-%d %H:%M")
    }

    # step by the number of new clicks: clicks that land between two updates
    # from the browser arrive as one change of the button's count
    step_button <- function(id, secs) {
      last <- 0
      observeEvent(input[[id]], {
        n <- input[[id]] - last
        last <<- input[[id]]
        set_time(target() + n * secs)
      })
    }
    step_button("back_day", -86400)
    step_button("back_hr", -3600)
    step_button("fwd_hr", 3600)
    step_button("fwd_day", 86400)
    observeEvent(input$latest, set_time(default()))

    # play: advance about 1/200 of the slider's span per tick (at least an
    # hour), starting over from the beginning if already at the end
    playing <- reactiveVal(FALSE)
    set_playing <- function(on) {
      playing(on)
      updateActionButton(session, "play", icon = icon(if (on) "pause" else "play"))
    }
    observeEvent(input$play, {
      b <- as.numeric(bounds())
      if (!playing() && !is.null(target()) && target() >= b[2]) set_time(b[1])
      set_playing(!playing())
    })
    observe({
      req(playing())
      invalidateLater(play_ms)
      isolate({
        b <- as.numeric(bounds())
        step <- max(3600, ceiling((b[2] - b[1]) / 200 / 3600) * 3600)
        nxt <- target() + step
        if (nxt >= b[2]) set_playing(FALSE)
        set_time(nxt)
      })
    })

    debounce(reactive(input$t), debounce_ms)
  })
}

