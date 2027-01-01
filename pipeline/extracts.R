# Public extracts for the static page (R3-R5, R9, R11-R13, R17): one JSON file per
# plot at display resolution, holding the whole record from the display start so
# every window preset works without another request, plus a metadata file.
#
#   streamgages.json          depth (ft) per gage at the gages' own 15-minute step,
#                             whole record from the display start
#   groundwater.json          smoothed groundwater elevation (ft NAVD88) per
#                             piezometer, plus Clear Lake level, at the
#                             piezometers' own 15-minute step, snapped to the nearest step
#   meta.json                 labels, colours, units, datum, data-through dates,
#                             window bounds, optional coordinates
#
# Format: {"t": [epoch seconds...], "series": {"MC-01": [...]}} with values rounded
# to 2 decimals (what the app shows; halves the size) and `null` for a gap. Every
# step between the first and last reading is present, so a missing stretch is a
# break in the line, never an interpolated one. Dry streams are 0; missing data is
# null. Times in meta.json are ISO 8601 in Pacific time.
#
# Needs global.R and pipeline/clean.R sourced first.

EXTRACT_TZ <- "America/Los_Angeles"
EXTRACT_SIZE_LIMIT_KB <- 700      # warn-only budget for the gzipped extracts (R17)
EXTRACT_DECIMALS <- 2             # the precision the app shows in tooltips

iso_pt <- function(x) {
  sub("(\\d\\d)$", ":\\1", format(with_tz(x, EXTRACT_TZ), "%Y-%m-%dT%H:%M:%S%z"))
}

# ---- windows (R11-R13) -----------------------------------------------------

# A window for each water year (1 October to 30 September, named for the year it ends
# in) that the record touches: from 1 October, or the display start if the record began
# later, to the next 1 October, or the latest reading for the year still running.
water_year_windows <- function(end, display_start) {
  end <- with_tz(end, EXTRACT_TZ)
  display_start <- with_tz(display_start, EXTRACT_TZ)
  wy_of <- function(x) year(x) + as.integer(month(x) >= 10)
  out <- list()
  for (y in seq(wy_of(display_start), wy_of(end))) {
    from <- as.POSIXct(sprintf("%d-10-01", y - 1L), tz = EXTRACT_TZ)
    to   <- as.POSIXct(sprintf("%d-10-01", y), tz = EXTRACT_TZ)
    s <- if (from < display_start) display_start else from
    e <- if (to > end) end else to
    if (s < e) out[[length(out) + 1L]] <- list(wy = y, start = s, end = e)   # nothing yet in a year that only just began
  }
  out
}

# Default window, the five presets and the water-year windows for one plot. `end` is
# that plot's latest reading; no start is earlier than `display_start`. For the
# streamgages, `flowing` says whether any gage had depth > 0 in the last 30 days: if so
# the default is 30 days, otherwise 12 months. Groundwater defaults to 12 months (or
# the whole record if shorter, which the display start clip gives).
plot_windows <- function(kind = c("streamgages", "groundwater"), end, display_start, flowing = NA) {
  kind <- match.arg(kind)
  end <- with_tz(end, EXTRACT_TZ)
  clip <- function(x) if (x < display_start) display_start else x

  months_back <- end %m-% months(12)
  presets <- list(`1d` = end - days(1), `7d` = end - days(7), `30d` = end - days(30),
                  `12m` = months_back, all = display_start)
  default <- if (kind == "streamgages" && isTRUE(flowing)) end - days(30) else months_back

  list(end = end,
       default_start = clip(default),
       presets = lapply(presets, clip),
       water_years = water_year_windows(end, display_start))
}

# ---- tables ------------------------------------------------------------------

# Mean of `value` per code per `step_s`-second bin, on a complete regular grid from
# `from` to `to` (bin starts, epoch seconds); a bin with no reading is NA.
bin_series <- function(df, value, codes, step_s, from, to) {
  grid <- seq(as.numeric(from), as.numeric(to), by = step_s)
  out <- list()
  b <- df |>
    filter(!is.na(.data[[value]])) |>
    mutate(bin = round(as.numeric(timestamp) / step_s) * step_s) |>
    summarise(v = mean(.data[[value]]), .by = c(code, bin))
  for (cd in codes) {
    x <- b[b$code == cd, ]
    out[[cd]] <- round(x$v[match(grid, x$bin)], EXTRACT_DECIMALS)
  }
  list(t = grid, series = out)
}

# Pacific offsets are whole hours, so epoch/900 lines up with Pacific 15-minute steps.
# Readings go to the nearest step (the same rule clean.R uses for the gages, which
# are therefore unchanged). The piezometers log every 15 minutes too, but some on a
# 5-minute phase (:05, :20, :35, :50), so they are snapped to the shared time axis;
# a step with two readings (a logger clock change) is their mean.

extract_tables <- function(cleaned, display_start = cleaned_metadata()$display_start) {
  d <- cleaned |>
    mutate(timestamp = with_tz(timestamp, EXTRACT_TZ)) |>
    filter(timestamp >= display_start)

  gages  <- d |> filter(category == "Stage Gage")
  pzs    <- d |> filter(category == "Piezometer")
  gage_codes  <- sort(as.character(sites$code[sites$category == "Stage Gage"]))
  piezo_codes <- sort(as.character(sites$code[sites$category == "Piezometer"]))

  g_end <- max(gages$timestamp); p_end <- max(pzs$timestamp)
  q15  <- function(x) round(as.numeric(x) / 900) * 900

  streamgages <- bin_series(gages, "depth", gage_codes, 900, q15(min(gages$timestamp)), q15(g_end))

  gw <- bin_series(pzs, "gwe_ft_navd88_smooth", piezo_codes, 900, q15(min(pzs$timestamp)), q15(p_end))
  lake <- d |> mutate(code = "lake_level") |>
    (\(x) bin_series(x, "lake_level", "lake_level", 900, gw$t[1], gw$t[length(gw$t)]))()
  gw$series$lake_level <- lake$series$lake_level

  list(streamgages = streamgages, groundwater = gw,
       ends = list(streamgages = g_end, groundwater = p_end),
       flowing = any(gages$depth[gages$timestamp > g_end - days(30)] > 0, na.rm = TRUE))
}

# ---- metadata ----------------------------------------------------------------

extract_metadata <- function(tables, generated_at, coords = NULL,
                             display_start = cleaned_metadata()$display_start) {
  colors <- c(site_colors, piezo_colors)
  loc <- sites |>
    transmute(code = as.character(code), label = site_label, description = site_descrip,
              category = as.character(category), color = unname(colors[as.character(code)]))
  if (!is.null(coords)) {
    loc <- left_join(loc, coords[c("code", "lon", "lat")], by = "code")
  }
  win <- function(kind, end, flowing = NA) {
    w <- plot_windows(kind, end, display_start, flowing)
    list(end = iso_pt(w$end), default_start = iso_pt(w$default_start),
         presets = lapply(w$presets, iso_pt),
         water_years = lapply(w$water_years, function(y) list(wy = y$wy, start = iso_pt(y$start), end = iso_pt(y$end))))
  }
  list(
    generated_at = iso_pt(generated_at),
    timezone = EXTRACT_TZ,
    display_start = iso_pt(display_start),
    units = list(depth = "ft", elevation = "ft NAVD88", lake_level = "ft NAVD88"),
    datum = list(label = "ft NAVD88", secondary_label = "ft Rumsey", rumsey_offset_ft = 1320.74),
    lake_level = list(label = "Clear Lake level (USGS 11450000)"),
    locations = loc,
    streamgages = list(
      data_through = iso_pt(tables$ends$streamgages),
      flowing_last_30_days = tables$flowing,
      windows = win("streamgages", tables$ends$streamgages, tables$flowing)),
    groundwater = list(
      data_through = iso_pt(tables$ends$groundwater),
      windows = win("groundwater", tables$ends$groundwater))
  )
}

# ---- size check (R17) ------------------------------------------------------------

# Gzipped size of the extracts. Over `limit_kb` it WARNS (a warning, never an error,
# so it can't fail a build or block publishing) and, under GitHub Actions, adds a
# workflow annotation. The page is built to a 1 MB budget; see plan.md, Risks.
check_extract_size <- function(dir, limit_kb = EXTRACT_SIZE_LIMIT_KB) {
  files <- list.files(dir, pattern = "\\.json$", full.names = TRUE)
  gz_kb <- vapply(files, function(f) {
    length(memCompress(readBin(f, "raw", file.size(f)), "gzip")) / 1024
  }, numeric(1))
  names(gz_kb) <- basename(files)
  total <- sum(gz_kb)
  over <- total > limit_kb
  msg <- sprintf("public extracts are %.0f KB gzipped (budget %.0f KB); see plan.md, Risks, for the fallback",
                 total, limit_kb)
  if (over) {
    if (identical(Sys.getenv("GITHUB_ACTIONS"), "true")) {
      cat("::warning title=Extract size::", msg, "\n", sep = "")
    }
    rlang::warn(msg, class = "extract_size_warning")
  } else {
    message(sprintf("public extracts: %.0f KB gzipped (budget %.0f KB)", total, limit_kb))
  }
  invisible(list(total_kb = total, files_kb = gz_kb, limit_kb = limit_kb, over_limit = over))
}

# ---- writing -------------------------------------------------------------------

write_json_file <- function(x, path) {
  jsonlite::write_json(x, path, auto_unbox = TRUE, na = "null", digits = NA, pretty = FALSE)
}

# Write the two extracts and meta.json into `out_dir`. `coords` is an optional
# data frame (code, lon, lat) added to the locations in meta.json. Returns the file
# paths, the metadata and the size check.
write_extracts <- function(cleaned, out_dir, generated_at = Sys.time(), coords = NULL) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  tb <- extract_tables(cleaned)
  as_json <- function(x) list(t = I(x$t), series = lapply(x$series, I))

  files <- file.path(out_dir, c("streamgages.json", "groundwater.json", "meta.json"))
  write_json_file(as_json(tb$streamgages),        files[1])
  write_json_file(as_json(tb$groundwater), files[2])
  meta <- extract_metadata(tb, generated_at, coords)
  write_json_file(meta, files[3])

  list(files = files, meta = meta, sizes = check_extract_size(out_dir))
}
