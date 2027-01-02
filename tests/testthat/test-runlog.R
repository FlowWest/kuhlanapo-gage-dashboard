# The run log (R42): one line per run appended to log.txt on the orphan `logs`
# branch, and the build step (validate, clean, validate) that precedes publishing.
# No network: the logs branch is exercised against a local bare repository.

suppressMessages({
  library(dplyr); library(lubridate)
})
source(test_path("../../pipeline/runlog.R"), local = FALSE)

# ---- the run line ---------------------------------------------------------------

summ <- list(latest_hydrovu = "2026-12-29 08:00", latest_usgs = "2026-12-29 07:45",
             latest_nldas = "2026-12-24 04:00",
             rows_raw = 1870000L, rows_lake_level = 40123L, rows_precip = 18696L, rows_cleaned = 316930L)

test_that("an OK run line has the time in PT, run id, status, latest dates, row counts and snapshot", {
  line <- format_run_line(as.POSIXct("2026-12-29 16:14:05", tz = "UTC"), "123456", "OK", summ, snapshot = "2026-12-29")
  expect_equal(line, paste(
    "2026-12-29 08:14 PST | run 123456 | OK | hydrovu 2026-12-29 08:00 | usgs 2026-12-29 07:45",
    "| nldas 2026-12-24 04:00 | rows raw 1870000, usgs 40123, precip 18696, cleaned 316930 | snapshot 2026-12-29"))
})

test_that("the time is in Pacific time across daylight saving", {
  line <- format_run_line(as.POSIXct("2026-07-01 15:10:00", tz = "UTC"), "9", "OK", summ, snapshot = NA)
  expect_match(line, "^2026-07-01 08:10 PDT \\| run 9 \\| OK ")
  expect_match(line, "snapshot none$")
})

test_that("a failed run with no summary still gives one line, with dashes", {
  line <- format_run_line(as.POSIXct("2026-12-29 16:14:05", tz = "UTC"), "77", "FAIL", list(), snapshot = NA)
  expect_equal(line, paste(
    "2026-12-29 08:14 PST | run 77 | FAIL | hydrovu - | usgs - | nldas - | rows raw -, usgs -, precip -, cleaned - | snapshot none"))
  expect_length(strsplit(line, "\n")[[1]], 1)
})

test_that("notes from the run are added at the end, on the same line", {
  line <- format_run_line(as.POSIXct("2026-12-29 16:14:05", tz = "UTC"), "5", "OK", summ, snapshot = NA,
                          notes = c("hydrovu: 3 of 17 locations failed", "usgs: request failed"))
  expect_match(line, "\\| notes hydrovu: 3 of 17 locations failed; usgs: request failed$")
  expect_length(strsplit(line, "\n")[[1]], 1)
  expect_false(grepl("notes", format_run_line(Sys.time(), "5", "OK", summ, notes = character())))
})

test_that("a status other than OK or FAIL is refused, and the line never holds a newline", {
  expect_error(format_run_line(Sys.time(), "1", "MAYBE", summ), "OK or FAIL")
  expect_false(grepl("\n", format_run_line(Sys.time(), "1\n2", "OK", summ)))
})

test_that("the summary round-trips through its JSON file, and a missing file is an empty summary", {
  d <- withr::local_tempdir()
  p <- file.path(d, "run_summary.json")
  write_run_summary(summ, p)
  expect_equal(read_run_summary(p), summ)
  expect_equal(read_run_summary(file.path(d, "none.json")), list())
})

test_that("snapshot_from_result reads the PUBLISH_RESULT line", {
  expect_equal(snapshot_from_result("PUBLISH_RESULT promoted=5 snapshot=2026-12-29 archive=none"), "2026-12-29")
  # publish_data.sh reports the snapshot's release tag, which ends in the date
  expect_equal(snapshot_from_result("PUBLISH_RESULT promoted=true snapshot=data-snapshot-2026-12-29 archive=2026-12"), "2026-12-29")
  expect_true(is.na(snapshot_from_result("PUBLISH_RESULT promoted=5 snapshot=none archive=none")))
  expect_true(is.na(snapshot_from_result("")))
})

# ---- append to the logs branch ----------------------------------------------------

bash_ok <- nzchar(Sys.which("bash")) && nzchar(Sys.which("git"))
APPEND <- normalizePath(test_path("../../scripts/append_log.sh"), winslash = "/", mustWork = FALSE)

git <- function(dir, ...) {
  out <- suppressWarnings(system2("git", c("-C", shQuote(dir), ...), stdout = TRUE, stderr = TRUE))
  list(status = if (is.null(attr(out, "status"))) 0L else attr(out, "status"), out = as.character(out))
}

new_remote <- function() {
  remote <- withr::local_tempdir(.local_envir = parent.frame())
  system2("git", c("init", "-q", "--bare", "-b", "main", shQuote(remote)))
  # give main a commit so the repository looks like a real one
  seed <- withr::local_tempdir(.local_envir = parent.frame())
  system2("git", c("-C", shQuote(seed), "init", "-q", "-b", "main"))
  writeLines("x", file.path(seed, "README"))
  git(seed, "add", "-A"); git(seed, "-c", "user.name=t", "-c", "user.email=t@t", "commit", "-q", "-m", "seed")
  git(seed, "push", "-q", shQuote(remote), "main")
  remote
}

append_log <- function(remote, line, env = character()) {
  e <- c(LOG_REMOTE = remote, LOG_GIT_NAME = "test", LOG_GIT_EMAIL = "test@example.com", env)
  out <- withr::with_envvar(as.list(e), suppressWarnings(
    system2("bash", c(shQuote(APPEND), shQuote(line, type = "cmd")), stdout = TRUE, stderr = TRUE)))
  list(status = if (is.null(attr(out, "status"))) 0L else attr(out, "status"), out = as.character(out))
}

log_txt <- function(remote) {
  suppressWarnings(system2("git", c("-C", shQuote(remote), "show", "logs:log.txt"), stdout = TRUE, stderr = FALSE))
}

test_that("the first append creates the orphan logs branch with one line and leaves main alone", {
  skip_if_not(bash_ok, "needs bash and git")
  remote <- new_remote()
  main_before <- git(remote, "rev-parse", "main")$out
  r <- append_log(remote, "line one")
  expect_equal(r$status, 0L, info = paste(r$out, collapse = "\n"))
  expect_equal(log_txt(remote), "line one")
  expect_equal(git(remote, "rev-list", "--max-parents=0", "logs")$out, git(remote, "rev-parse", "logs")$out)
  expect_equal(git(remote, "rev-parse", "main")$out, main_before)
})

test_that("later appends add lines in order", {
  skip_if_not(bash_ok, "needs bash and git")
  remote <- new_remote()
  for (l in c("a", "b", "c")) expect_equal(append_log(remote, l)$status, 0L)
  expect_equal(log_txt(remote), c("a", "b", "c"))
})

test_that("a push that loses a race is redone on top of the winner, so no line is lost", {
  skip_if_not(bash_ok, "needs bash and git")
  remote <- new_remote()
  append_log(remote, "first")
  other <- file.path(withr::local_tempdir(), "other")
  hook <- paste0("git clone -q -b logs ", shQuote(remote), " ", shQuote(other),
                 " && echo winner >> ", shQuote(file.path(other, "log.txt")),
                 " && git -C ", shQuote(other), " -c user.name=o -c user.email=o@o commit -qam winner",
                 " && git -C ", shQuote(other), " push -q origin logs")
  r <- append_log(remote, "mine", env = c(APPEND_LOG_BEFORE_PUSH_ONCE = hook))
  expect_equal(r$status, 0L, info = paste(r$out, collapse = "\n"))
  expect_equal(log_txt(remote), c("first", "winner", "mine"))
})

test_that("a line with a newline, or an empty line, is refused and nothing is pushed", {
  skip_if_not(bash_ok, "needs bash and git")
  remote <- new_remote()
  expect_true(append_log(remote, "")$status != 0L)
  expect_true(append_log(remote, "a\nb")$status != 0L)
  expect_equal(git(remote, "branch", "--list", "logs")$out, character())
})

# ---- the build step ----------------------------------------------------------------

BUILD <- normalizePath(test_path("../../scripts/build_data.R"), winslash = "/", mustWork = FALSE)
RSCRIPT <- file.path(R.home("bin"), "Rscript")

run_build <- function(publish, run, previous = NULL, env = character()) {
  # With no previous directory given, use an empty one: nothing published yet, and no
  # network (the real default would try the data-latest release and wait out the retries).
  if (is.null(previous)) previous <- withr::local_tempdir()
  e <- c(PUBLISH_DIR = publish, RUN_DIR = run, BUILD_NOW = "2026-08-01 12:00:00",
         PREVIOUS_DIR = previous, env)
  out <- withr::with_envvar(as.list(e), suppressWarnings(
    system2(RSCRIPT, c("--no-environ", shQuote(BUILD), "2>&1"), stdout = TRUE, stderr = TRUE)))
  list(status = if (is.null(attr(out, "status"))) 0L else attr(out, "status"), out = as.character(out))
}

fixture_dirs <- function() {
  publish <- withr::local_tempdir(.local_envir = parent.frame())
  run <- withr::local_tempdir(.local_envir = parent.frame())
  file.copy(test_path("fixtures/raw_gage_slice.rds"), file.path(publish, "gage_data.rds"))
  file.copy(test_path("fixtures/lake_level_slice.rds"), file.path(publish, "usgs_lake_level_11450000.rds"))
  list(publish = publish, run = run)
}

test_that("build_data.R validates, writes gage_cleaned.rds and a run summary on a first run", {
  d <- fixture_dirs()
  r <- run_build(d$publish, d$run, env = c(BUILD_FIRST_RUN = "true"))
  expect_equal(r$status, 0L, info = paste(r$out, collapse = "\n"))
  expect_true(file.exists(file.path(d$publish, "gage_cleaned.rds")))
  s <- read_run_summary(file.path(d$run, "run_summary.json"))
  expect_gt(s$rows_cleaned, 0)
  expect_equal(s$rows_cleaned, nrow(readRDS(file.path(d$publish, "gage_cleaned.rds"))))
})

test_that("without a previous cleaned file and without BUILD_FIRST_RUN the build fails closed", {
  d <- fixture_dirs()
  prev <- withr::local_tempdir()      # empty: nothing published before
  r <- run_build(d$publish, d$run, previous = prev)
  expect_equal(r$status, 1L)
  expect_match(paste(r$out, collapse = "\n"), "previous|first run", ignore.case = TRUE)
  expect_false(file.exists(file.path(d$publish, "gage_cleaned.rds")))
})

test_that("a build that would lose published readings fails and writes no cleaned file", {
  d <- fixture_dirs()
  prev <- withr::local_tempdir()
  file.copy(file.path(d$publish, "gage_data.rds"), file.path(prev, "gage_data.rds"))
  file.copy(file.path(d$publish, "usgs_lake_level_11450000.rds"), file.path(prev, "usgs_lake_level_11450000.rds"))
  # the new raw file is missing its last day that the published one has
  raw <- readRDS(file.path(d$publish, "gage_data.rds"))
  saveRDS(raw[raw$timestamp < max(raw$timestamp) - 86400, ], file.path(d$publish, "gage_data.rds"))
  r <- run_build(d$publish, d$run, previous = prev, env = c(BUILD_FIRST_RUN = "true"))
  expect_equal(r$status, 1L)
  expect_match(paste(r$out, collapse = "\n"), "missing|lost|no longer", ignore.case = TRUE)
  expect_false(file.exists(file.path(d$publish, "gage_cleaned.rds")))
})

test_that("the summary's HydroVu date is the newest gage reading, not a piezometer's", {
  d <- fixture_dirs()
  raw <- readRDS(file.path(d$publish, "gage_data.rds"))
  # piezometer readings are pulled by hand, so a late one must not make the gages look fresh
  late <- raw[raw$category == "Piezometer", ][1, ]
  late$timestamp <- max(raw$timestamp) + 86400
  saveRDS(rbind(raw, late), file.path(d$publish, "gage_data.rds"))
  r <- run_build(d$publish, d$run, env = c(BUILD_FIRST_RUN = "true"))
  s <- read_run_summary(file.path(d$run, "run_summary.json"))
  gage_max <- max(raw$timestamp[raw$category != "Piezometer"])
  expect_equal(s$latest_hydrovu, format(lubridate::with_tz(gage_max, "America/Los_Angeles"), "%Y-%m-%d %H:%M"))
})

test_that("a dry stream is not mistaken for missing data: the date follows readings, not their values", {
  d <- fixture_dirs()
  raw <- readRDS(file.path(d$publish, "gage_data.rds"))
  gage <- raw$category != "Piezometer"
  last_days <- raw$timestamp > max(raw$timestamp[gage]) - 3 * 86400
  # a dry channel: the loggers keep reporting, with depth and pressure at zero
  dry <- gage & last_days & raw$parameter_name %in% c("Depth", "Pressure")
  raw$value[dry] <- 0
  saveRDS(raw, file.path(d$publish, "gage_data.rds"))
  r <- run_build(d$publish, d$run, env = c(BUILD_FIRST_RUN = "true"))
  expect_equal(r$status, 0L, info = paste(r$out, collapse = "\n"))
  s <- read_run_summary(file.path(d$run, "run_summary.json"))
  gage_max <- max(raw$timestamp[gage])
  expect_equal(s$latest_hydrovu, format(lubridate::with_tz(gage_max, "America/Los_Angeles"), "%Y-%m-%d %H:%M"))
  source(test_path("../../pipeline/freshness.R"), local = TRUE)
  expect_equal(check_freshness(s, now = gage_max + 3600, max_age_h = c(hydrovu = 24)), character())
})

precip_fixture <- function(n = 48) {
  ts <- as.POSIXct("2026-07-20 00:00:00", tz = "UTC") + 3600 * (seq_len(n) - 1)
  tibble::tibble(site = rep(c("KPD", "UMC"), each = n), timestamp_utc = rep(ts, 2),
                 precip_mm = 0.1, precip_in = 0.1 / 25.4,
                 timestamp = lubridate::with_tz(rep(ts, 2), "America/Los_Angeles"))
}

test_that("a precipitation file in the publish directory is checked and goes in the summary", {
  d <- fixture_dirs()
  saveRDS(precip_fixture(), file.path(d$publish, "precip_ts.rds"))
  r <- run_build(d$publish, d$run, env = c(BUILD_FIRST_RUN = "true"))
  expect_equal(r$status, 0L, info = paste(r$out, collapse = "\n"))
  s <- read_run_summary(file.path(d$run, "run_summary.json"))
  expect_equal(s$rows_precip, 96L)
  expect_match(s$latest_nldas, "^2026-07-2[01] ")
})

test_that("a rainless spell is not mistaken for missing data: the NLDAS date follows the hours, not the rain", {
  d <- fixture_dirs()
  p <- precip_fixture(); p$precip_mm <- 0; p$precip_in <- 0
  saveRDS(p, file.path(d$publish, "precip_ts.rds"))
  r <- run_build(d$publish, d$run, env = c(BUILD_FIRST_RUN = "true"))
  expect_equal(r$status, 0L, info = paste(r$out, collapse = "\n"))
  s <- read_run_summary(file.path(d$run, "run_summary.json"))
  expect_match(s$latest_nldas, "^2026-07-2[01] ")
})

test_that("a bad precipitation file stops the build and no cleaned file is written", {
  d <- fixture_dirs()
  p <- precip_fixture(); p$precip_mm[1] <- -5
  saveRDS(p, file.path(d$publish, "precip_ts.rds"))
  r <- run_build(d$publish, d$run, env = c(BUILD_FIRST_RUN = "true"))
  expect_equal(r$status, 1L)
  expect_match(paste(r$out, collapse = "\n"), "negative", ignore.case = TRUE)
  expect_false(file.exists(file.path(d$publish, "gage_cleaned.rds")))
})

test_that("without a precipitation file the build still passes, and the summary has no NLDAS date", {
  d <- fixture_dirs()
  r <- run_build(d$publish, d$run, env = c(BUILD_FIRST_RUN = "true"))
  expect_equal(r$status, 0L, info = paste(r$out, collapse = "\n"))
  s <- read_run_summary(file.path(d$run, "run_summary.json"))
  expect_null(s$latest_nldas)
})
