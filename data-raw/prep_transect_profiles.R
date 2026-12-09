# data-raw/prep_transect_profiles.R
#
# Terrain cross sections along the transects, for the app's Cross Section view.
#
# Samples the DEM at TERRAIN_PATH along each transect line and writes
# data/transect_profiles.csv (transect, x_ft, y_ft, elev_ft_navd88), which
# global.R reads at startup. The default DEM is the baseline terrain from the
# RAS model, clipped to the preserve and copied (with its sidecars) into
# data-raw:
#   Y:/Shared/Active_Projects/114-01_KuhlaNapo_Preserve/CAD/fromGIS/
#     20260812_Baseline_DEM_from_RAS/baseline_median5_20260812_merged_3ft_LCLT_clip.tif
# Point TERRAIN_PATH at any other DEM to sample that one instead.
#
# The transect line runs through the wells in transect order (transect_sites
# in global.R), extended EXTEND_START_FT back past the first well (toward the
# lake on A and B) and EXTEND_END_FT past the last one. The app projects each
# well onto this line and measures distance from the first well, so the
# extension shows at negative distances.
#
# Assumes the DEM's elevations are ft NAVD88. site_coords and the DEM are both
# EPSG:6418; points are transformed to the DEM's CRS regardless.
#
# Run from the project root: Rscript data-raw/prep_transect_profiles.R

library(tidyverse)
library(terra)

source(here::here("global.R"))

## CONFIG ======================================================================

TERRAIN_PATH <- here::here("data-raw", "baseline_median5_20260812_merged_3ft_LCLT_clip.tif")

SITE_CRS <- "EPSG:6418"   # CRS of site_coords in global.R
EXTEND_START_FT <- 400    # back past the first well (toward the lake on A and B)
EXTEND_END_FT   <- 100    # past the last well
STEP_FT <- 3              # sample spacing (the DEM's cell size)

OUT_FILE <- here::here("data", "transect_profiles.csv")

## SAMPLE ALONG THE TRANSECTS ==================================================

dem <- rast(TERRAIN_PATH)

# Points every `step` along the polyline (x, y), ends included
densify <- function(x, y, step) {
  seg <- sqrt(diff(x)^2 + diff(y)^2)
  cum <- c(0, cumsum(seg))
  s <- unique(c(seq(0, max(cum), by = step), max(cum)))
  tibble(x_ft = approx(cum, x, s)$y, y_ft = approx(cum, y, s)$y)
}

# Moves the point (x1, y1) `d` further along the direction from (x0, y0)
extend <- function(x0, y0, x1, y1, d) {
  len <- sqrt((x1 - x0)^2 + (y1 - y0)^2)
  c(x1 + d * (x1 - x0) / len, y1 + d * (y1 - y0) / len)
}

lines <- transect_sites |>
  inner_join(site_coords, by = join_by(code)) |>
  arrange(transect, transect_pos) |>
  reframe({
    n <- length(x_ft)
    start <- extend(x_ft[2], y_ft[2], x_ft[1], y_ft[1], EXTEND_START_FT)
    end   <- extend(x_ft[n - 1], y_ft[n - 1], x_ft[n], y_ft[n], EXTEND_END_FT)
    densify(c(start[1], x_ft, end[1]), c(start[2], y_ft, end[2]), STEP_FT)
  }, .by = transect)

pts <- sf::st_as_sf(lines, coords = c("x_ft", "y_ft"), crs = SITE_CRS, remove = FALSE) |>
  sf::st_transform(crs(dem))
lines$elev_ft_navd88 <- terra::extract(dem, vect(pts), method = "bilinear")[[2]]

missing <- lines |> summarise(n_na = sum(is.na(elev_ft_navd88)), n = n(), .by = transect)
print(missing)
if (any(missing$n_na > 0)) warning("Some profile points fall outside the DEM (NA elevations)")

lines |>
  mutate(across(c(x_ft, y_ft), \(v) round(v, 1)),
         elev_ft_navd88 = round(elev_ft_navd88, 2)) |>
  write_csv(OUT_FILE)
message("Wrote ", OUT_FILE, " (", nrow(lines), " points)")
