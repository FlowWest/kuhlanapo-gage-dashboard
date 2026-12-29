# One-off: NLDAS hours before the published precip_ts.rds starts (Oct 1 to Nov 30,
# 2025), needed for the water year 2026 cumulative line in report_figures.Rmd.
# Needs EARTHDATA_TOKEN in the environment.
library(dplyr)
library(lubridate)
library(httr2)
library(readr)

token <- Sys.getenv("EARTHDATA_TOKEN")
if (!nzchar(token)) stop("EARTHDATA_TOKEN not set in environment")

sites <- tibble::tribble(
  ~site, ~lat,      ~lon,
  "KPD", 39.024924, -122.906493,
  "UMC", 38.995516, -122.934703
)

pull_site <- function(site, lat, lon) {
  url <- paste0("https://api.giovanni.earthdata.nasa.gov/timeseries?",
                "data=NLDAS_FORA0125_H_2_0_Rainf",
                "&location=[", lat, ",", lon, "]",
                "&time=2025-10-01T00:00:00/2025-11-30T23:00:00&version=2.0")
  body <- request(url) |>
    req_headers(authorization = paste("Bearer", token)) |>
    req_timeout(300) |>
    req_perform() |>
    resp_body_string()
  read_csv(I(body), skip = 16, col_names = c("timestamp_utc", "precip_mm"),
           show_col_types = FALSE) |>
    mutate(site = site, .before = 1)
}

fall <- bind_rows(Map(pull_site, sites$site, sites$lat, sites$lon)) |>
  mutate(precip_in = precip_mm / 25.4,
         timestamp = with_tz(timestamp_utc, "America/Los_Angeles"))

dir.create(here::here("data-raw/precip_qpe"), showWarnings = FALSE)
saveRDS(fall, here::here("data-raw/precip_qpe/precip_nldas_1h_fall2025.rds"))
