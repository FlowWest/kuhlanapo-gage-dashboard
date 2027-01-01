# One-off: builds site/geo/*.geojson, the map layers of the public page, from the
# GeoJSON of the existing map app (FlowWest/kuulanapo-restoration-map, src/data/).
# Run it only to refresh the layers; the results are committed and are the page's
# single source (see site/geo/README.md).
#
#   Rscript scripts/prepare_site_geo.R <directory holding the map app's src/data/*.json>
#
# What it does: keeps geometry and a name, gives gages and piezometers the project's
# short codes (2025SGMC01 -> MC-01, 2025PZA01 -> PZ-A1), and rounds coordinates to
# 6 decimals (about 0.1 m) so the files stay small.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1) stop("usage: Rscript scripts/prepare_site_geo.R <source dir>", call. = FALSE)
src <- args[1]
out <- here::here("site", "geo")
dir.create(out, showWarnings = FALSE, recursive = TRUE)

read <- function(f) jsonlite::fromJSON(file.path(src, f), simplifyVector = FALSE)
r6 <- function(x) round(as.numeric(x), 6)
round_coords <- function(x) {            # nested lists of [lon, lat] pairs
  if (is.list(x) && length(x) && !is.list(x[[1]])) as.list(r6(unlist(x)[1:2])) else lapply(x, round_coords)
}
feature <- function(geometry, properties) {
  geometry$coordinates <- round_coords(geometry$coordinates)
  list(type = "Feature", properties = properties, geometry = geometry)
}
collection <- function(features) list(type = "FeatureCollection", features = features)
write_geo <- function(x, f) {
  jsonlite::write_json(x, file.path(out, f), auto_unbox = TRUE, digits = NA, pretty = FALSE)
  message(sprintf("%-22s %2d features, %5.1f KB", f, length(x$features), file.size(file.path(out, f)) / 1024))
}

# boundary and streams: geometry plus the stream name
write_geo(collection(lapply(read("project_boundary.json")$features,
                            function(f) feature(f$geometry, list()))), "boundary.geojson")
write_geo(collection(lapply(read("stream_lines.json")$features,
                            function(f) feature(f$geometry, list(name = f$properties$name)))), "streams.geojson")

# gages: 2025sgmc01 -> MC-01
write_geo(collection(lapply(read("stage_gage_locations_approx.json")$features, function(f) {
  id <- toupper(f$properties$ID %||% f$properties$id)
  code <- sub("^2025SGMC0?([0-9]+)$", "MC-0\\1", id)
  if (!grepl("^MC-0[1-3]$", code)) stop("unexpected gage id: ", id, call. = FALSE)
  feature(f$geometry, list(code = code, name = f$properties$name))
})), "gages.geojson")

# piezometers: 2025PZA01 -> PZ-A1
write_geo(collection(lapply(read("piezometer_locations_2025dec.json")$features, function(f) {
  code <- sub("^2025PZ([A-C])0([0-9])$", "PZ-\\1\\2", f$properties$PointName)
  if (!grepl("^PZ-[A-C][1-4]$", code)) stop("unexpected piezometer name: ", f$properties$PointName, call. = FALSE)
  feature(f$geometry, list(code = code))
})), "piezometers.geojson")
