# The public extracts (R3-R5, R9, R11-R13, R17): one file per plot at display
# resolution, plus a metadata file. JSON, times as epoch seconds, gaps as null.

suppressMessages({
  library(dplyr); library(tidyr); library(lubridate); library(janitor)
})
source(test_path("../../global.R"), local = FALSE)
source(test_path("../../pipeline/clean.R"), local = FALSE)
source(test_path("../../pipeline/extracts.R"), local = FALSE)

PT <- "America/Los_Angeles"
fx <- function(f) readRDS(test_path("fixtures", f))
cleaned <- build_cleaned(prep_hydrovu(fx("raw_gage_slice.rds")), fx("lake_level_slice.rds"))
generated <- as.POSIXct("2026-07-26 08:10", tz = PT)

out_dir <- withr::local_tempdir()
res <- write_extracts(cleaned, out_dir, generated_at = generated)
read_json <- function(f) jsonlite::fromJSON(file.path(out_dir, f), simplifyVector = TRUE)
epoch <- function(t) as.POSIXct(t, origin = "1970-01-01", tz = PT)

gage_codes  <- c("MC-01", "MC-02", "MC-03")
piezo_codes <- c("PZ-A1", "PZ-A2", "PZ-A3", "PZ-B1", "PZ-B2", "PZ-B3", "PZ-B4", "PZ-C1", "PZ-C2", "PZ-C3")

# ---- files and schema ------------------------------------------------------

test_that("one file per plot and a metadata file are written", {
  expect_setequal(basename(res$files),
                  c("streamgages.json", "groundwater.json", "meta.json"))
  expect_true(all(file.exists(res$files)))
})

test_that("each extract has times and one aligned series per location, all locations present", {
  x <- read_json("streamgages.json")
  expect_named(x, c("t", "series"), ignore.order = TRUE)
  expect_setequal(names(x$series), gage_codes)
  expect_true(all(lengths(x$series) == length(x$t)))
  g <- read_json("groundwater.json")
  expect_setequal(names(g$series), c(piezo_codes, "lake_level"))
  expect_true(all(lengths(g$series) == length(g$t)))
})

test_that("times are increasing whole epoch seconds", {
  for (f in c("streamgages.json", "groundwater.json")) {
    t <- read_json(f)$t
    expect_true(all(diff(t) > 0), info = f)
    expect_true(all(t == round(t)), info = f)
  }
})

# ---- resolution and Pacific time ---------------------------------------------

test_that("groundwater is the whole record at the piezometers' own 15-minute step, to the latest piezometer reading", {
  t <- epoch(read_json("groundwater.json")$t)
  pz <- cleaned |> filter(category == "Piezometer", timestamp >= cleaned_metadata()$display_start)
  expect_true(all(diff(as.numeric(t)) == 900))
  expect_equal(min(t), round_date(min(pz$timestamp), "15 minutes"))
  expect_equal(max(t), round_date(max(pz$timestamp), "15 minutes"))
})

test_that("a piezometer logging off the 15-minute grid is snapped to the nearest step, on the shared time axis", {
  # some loggers run on a :05/:20/:35/:50 phase; shift one piezometer by 5 minutes
  on_grid <- cleaned |>
    filter(category == "Piezometer", !is.na(gwe_ft_navd88_smooth), as.numeric(timestamp) %% 900 == 0) |> slice(1)
  expect_equal(nrow(on_grid), 1L)
  off <- cleaned |> mutate(timestamp = if_else(code == on_grid$code, timestamp + minutes(5), timestamp))
  d <- withr::local_tempdir()
  write_extracts(off, d, generated_at = generated)
  g <- jsonlite::fromJSON(file.path(d, "groundwater.json"))
  expect_true(all(diff(g$t) == 900))
  expect_true(all(g$t %% 900 == 0))
  # the reading that was on the grid moved to :05 and comes back to its own step
  expect_equal(g$series[[on_grid$code]][match(as.numeric(on_grid$timestamp), g$t)],
               round(on_grid$gwe_ft_navd88_smooth, 2))
})

test_that("the streamgage extract is the whole record at the gages' own 15-minute step, to the latest gage reading", {
  x <- read_json("streamgages.json")
  t <- epoch(x$t)
  gage <- cleaned |> filter(category == "Stage Gage", timestamp >= cleaned_metadata()$display_start)
  expect_true(all(diff(as.numeric(t)) == 900))
  expect_equal(max(t), max(gage$timestamp))
  expect_equal(min(t), min(gage$timestamp))                 # not trimmed to a recent window
  expect_gt(as.numeric(difftime(max(t), min(t), units = "days")), 60)
})

test_that("streamgage values are the cleaned 15-minute readings themselves, rounded to 2 decimals (the precision the app shows)", {
  mc <- cleaned |> filter(code == "MC-01", !is.na(depth), depth > 0.2) |> slice(5)
  x <- read_json("streamgages.json")
  i <- match(as.numeric(mc$timestamp), x$t)
  expect_false(is.na(i))
  expect_equal(x$series[["MC-01"]][i], round(mc$depth, 2))
})

test_that("groundwater uses the smoothed elevation, plus the lake level", {
  p <- cleaned |> filter(code == "PZ-B2", !is.na(gwe_ft_navd88_smooth)) |>
    mutate(bin = round_date(timestamp, "15 minutes")) |> add_count(bin) |> filter(n == 1) |> slice(100)
  g <- read_json("groundwater.json")
  expect_equal(g$series[["PZ-B2"]][match(as.numeric(p$bin), g$t)], round(p$gwe_ft_navd88_smooth, 2))
  expect_true(any(!is.na(g$series$lake_level)))
})

# ---- gaps ------------------------------------------------------------------

test_that("dry streams are zero, and missing data is a gap (null), never zero", {
  x <- read_json("streamgages.json")$series
  expect_true(any(x[["MC-01"]] == 0, na.rm = TRUE))      # dry = zero
  expect_true(all(is.na(x[["MC-02"]])))                  # no data at all = all gaps
})

test_that("a dry well and a missing stretch stay gaps in the groundwater series", {
  g <- read_json("groundwater.json")$series
  c3 <- g[["PZ-C3"]]
  expect_gt(sum(is.na(c3)), 100)               # dry well: masked, no flatline
  expect_false(any(c3 == 0, na.rm = TRUE))
  # steps with no reading between two readings are gaps, not interpolated
  b2 <- cleaned |> filter(code == "PZ-B2")
  hole <- b2$timestamp[2000] + hours(0)
  cut <- cleaned |> filter(!(code == "PZ-B2" & timestamp >= floor_date(hole, "day") & timestamp < floor_date(hole, "day") + days(2)))
  d2 <- withr::local_tempdir()
  write_extracts(cut, d2, generated_at = generated)
  gg <- jsonlite::fromJSON(file.path(d2, "groundwater.json"))
  t <- epoch(gg$t)
  inside <- t >= floor_date(hole, "day") + hours(1) & t < floor_date(hole, "day") + days(2) - hours(1)
  expect_true(all(is.na(gg$series[["PZ-B2"]][inside])))
})

# ---- the display start -----------------------------------------------------

test_that("readings before the display start are not in the extracts", {
  early <- cleaned |> filter(code == "MC-01") |> slice(1) |>
    mutate(timestamp = as.POSIXct("2025-12-03 12:00", tz = PT), depth = 9.99)
  d <- withr::local_tempdir()
  write_extracts(bind_rows(early, cleaned), d, generated_at = generated)
  x <- jsonlite::fromJSON(file.path(d, "streamgages.json"))
  expect_gte(min(epoch(x$t)), cleaned_metadata()$display_start)
  expect_false(any(x$series[["MC-01"]] == 9.99, na.rm = TRUE))
})

# ---- metadata ---------------------------------------------------------------

test_that("metadata carries labels, colours, units, data-through dates and window bounds", {
  m <- read_json("meta.json")
  expect_equal(m$timezone, PT)
  expect_equal(m$generated_at, "2026-07-26T08:10:00-07:00")
  expect_equal(m$display_start, "2025-12-05T08:00:00-08:00")      # winter offset
  expect_equal(m$units$depth, "ft")
  expect_match(m$datum$label, "NAVD88")
  expect_equal(m$datum$rumsey_offset_ft, 1320.74)

  loc <- m$locations
  expect_setequal(loc$code, c(gage_codes, piezo_codes))
  mc1 <- loc[loc$code == "MC-01", ]
  expect_equal(mc1$label, "Manning Creek West Branch")
  expect_equal(mc1$color, unname(site_colors["MC-01"]))
  expect_equal(mc1$category, "Stage Gage")
  b2 <- loc[loc$code == "PZ-B2", ]
  expect_equal(b2$color, unname(piezo_colors["PZ-B2"]))
  expect_equal(b2$category, "Piezometer")

  latest_g <- max(cleaned$timestamp[cleaned$category == "Stage Gage"])
  latest_p <- max(cleaned$timestamp[cleaned$category == "Piezometer"])
  expect_equal(m$streamgages$data_through, format(latest_g, "%Y-%m-%dT%H:%M:%S%z") |> sub("(\\d\\d)$", ":\\1", x = _))
  expect_equal(m$groundwater$data_through,  format(latest_p, "%Y-%m-%dT%H:%M:%S%z") |> sub("(\\d\\d)$", ":\\1", x = _))
  expect_named(m$streamgages$windows$presets, c("1d", "7d", "30d", "12m", "all"), ignore.order = TRUE)
  wy <- m$streamgages$windows$water_years                    # read as a table: wy, start, end
  expect_gte(nrow(wy), 1)
  expect_true(all(c("wy", "start", "end") %in% names(wy)))
  expect_true(all(wy$start < wy$end))
  expect_true(!is.null(m$groundwater$windows$default_start))
})

test_that("coordinates are included only when supplied", {
  expect_false("lon" %in% names(read_json("meta.json")$locations))
  coords <- tibble::tibble(code = c("MC-01", "PZ-B2"), lon = c(-122.65, -122.66), lat = c(39.02, 39.03))
  d <- withr::local_tempdir()
  write_extracts(cleaned, d, generated_at = generated, coords = coords)
  m <- jsonlite::fromJSON(file.path(d, "meta.json"))$locations
  expect_equal(m$lon[m$code == "MC-01"], -122.65)
  expect_true(is.na(m$lat[m$code == "MC-03"]))
})

# ---- window logic (R11-R13) -------------------------------------------------

end <- as.POSIXct("2026-07-25 11:45", tz = PT)
ds  <- as.POSIXct("2025-12-05 08:00", tz = PT)

test_that("streamgages default to 30 days if any gage flowed in them, else 12 months", {
  wet <- plot_windows("streamgages", end, ds, flowing = TRUE)
  dry <- plot_windows("streamgages", end, ds, flowing = FALSE)
  expect_equal(wet$default_start, end - days(30))
  expect_equal(dry$default_start, as.POSIXct("2025-12-05 08:00", tz = PT))   # 12 months back is before the display start
  expect_equal(plot_windows("streamgages", as.POSIXct("2027-03-10 06:00", tz = PT), ds, flowing = FALSE)$default_start,
               as.POSIXct("2026-03-10 06:00", tz = PT))
})

test_that("groundwater defaults to 12 months, or the full record if shorter", {
  expect_equal(plot_windows("groundwater", as.POSIXct("2027-03-10 06:00", tz = PT), ds)$default_start,
               as.POSIXct("2026-03-10 06:00", tz = PT))
  expect_equal(plot_windows("groundwater", end, ds)$default_start, ds)
})

test_that("presets end at the latest reading and never start before the display start", {
  w <- plot_windows("groundwater", as.POSIXct("2026-12-20 12:00", tz = PT), ds)
  expect_equal(w$end, as.POSIXct("2026-12-20 12:00", tz = PT))
  expect_equal(w$presets[["1d"]],  as.POSIXct("2026-12-19 12:00", tz = PT))
  expect_equal(w$presets[["7d"]],  as.POSIXct("2026-12-13 12:00", tz = PT))
  expect_equal(w$presets[["30d"]], as.POSIXct("2026-11-20 12:00", tz = PT))
  expect_equal(w$presets[["12m"]], as.POSIXct("2025-12-20 12:00", tz = PT))
  expect_equal(w$presets[["all"]], ds)
  short <- plot_windows("groundwater", as.POSIXct("2025-12-10 12:00", tz = PT), ds)
  expect_equal(short$presets[["30d"]], ds)
  expect_equal(short$presets[["12m"]], ds)
})

test_that("there are five fixed presets and no Water Year to Date one (each water year has its own window)", {
  w <- plot_windows("groundwater", end, ds)
  expect_named(w$presets, c("1d", "7d", "30d", "12m", "all"), ignore.order = TRUE)
})

test_that("each water year the record touches has a window, from 1 October to the next or to the latest reading", {
  wy_of <- function(e, display_start = ds) plot_windows("groundwater", as.POSIXct(e, tz = PT), display_start)$water_years
  years <- function(x) vapply(x, function(y) y$wy, 1)

  # the record starts on 2025-12-05, partway through water year 2026, and runs into 2027
  w <- wy_of("2026-12-20 12:00")
  expect_equal(years(w), c(2026, 2027))
  expect_equal(w[[1]]$start, ds)                                              # clipped: 1 Oct 2025 is before the display start
  expect_equal(w[[1]]$end,   as.POSIXct("2026-10-01 00:00", tz = PT))         # a finished year ends on the next 1 October
  expect_equal(w[[2]]$start, as.POSIXct("2026-10-01 00:00", tz = PT))
  expect_equal(w[[2]]$end,   as.POSIXct("2026-12-20 12:00", tz = PT))         # the current year ends at the latest reading

  # still in water year 2026: one window, ending at the latest reading
  w <- wy_of("2026-09-30 23:45")
  expect_equal(years(w), 2026)
  expect_equal(w[[1]]$end, as.POSIXct("2026-09-30 23:45", tz = PT))
  # a reading exactly on 1 October does not start a new year's window with nothing in it
  expect_equal(years(wy_of("2026-10-01 00:00")), 2026)
  expect_equal(years(wy_of("2026-10-01 00:15")), c(2026, 2027))

  # a longer record has one window per year, each starting on 1 October
  early <- wy_of("2027-01-15 06:00", as.POSIXct("2024-11-20 08:00", tz = PT))
  expect_equal(years(early), c(2025, 2026, 2027))
  expect_equal(early[[1]]$start, as.POSIXct("2024-11-20 08:00", tz = PT))
  expect_equal(early[[2]]$start, as.POSIXct("2025-10-01 00:00", tz = PT))
  expect_equal(early[[2]]$end,   as.POSIXct("2026-10-01 00:00", tz = PT))
})

test_that("the window metadata follows the data: the fixture's gages end dry, and flowed earlier", {
  m <- read_json("meta.json")
  latest_g <- max(cleaned$timestamp[cleaned$category == "Stage Gage"])
  last30 <- cleaned |> filter(category == "Stage Gage", timestamp > latest_g - days(30))
  expect_false(any(last30$depth > 0, na.rm = TRUE))            # the fixture ends dry
  expect_equal(m$streamgages$windows$default_start,
               format(max(latest_g - months(12), cleaned_metadata()$display_start), "%Y-%m-%dT%H:%M:%S%z") |> sub("(\\d\\d)$", ":\\1", x = _))
  # truncate to a time the gages were flowing: 30-day default
  flowing_end <- cleaned |> filter(code == "MC-01", depth > 0) |> pull(timestamp) |> min() + days(3)
  d <- withr::local_tempdir()
  write_extracts(filter(cleaned, timestamp <= flowing_end), d, generated_at = generated)
  m2 <- jsonlite::fromJSON(file.path(d, "meta.json"))
  expect_match(m2$streamgages$windows$default_start,
               format(max(flowing_end - days(30), cleaned_metadata()$display_start), "%Y-%m-%d"))
})

# ---- size check (R17) ---------------------------------------------------------

test_that("the size check reports gzipped sizes and is quiet under the limit", {
  expect_no_warning(s <- check_extract_size(out_dir, limit_kb = 700))
  expect_gt(s$total_kb, 0)
  expect_setequal(names(s$files_kb), basename(res$files))
  expect_lt(s$total_kb, 700)
  expect_false(s$over_limit)
})

test_that("over the limit it warns (a warning, never an error) and annotates under GitHub Actions", {
  withr::local_envvar(GITHUB_ACTIONS = "true")
  expect_warning(s <- check_extract_size(out_dir, limit_kb = 0.001), class = "extract_size_warning")
  expect_no_error(suppressWarnings(check_extract_size(out_dir, limit_kb = 0.001)))
  out <- capture.output(suppressWarnings(check_extract_size(out_dir, limit_kb = 0.001)))
  expect_true(any(grepl("^::warning", out)))
  expect_true(suppressWarnings(check_extract_size(out_dir, limit_kb = 0.001))$over_limit)
})
