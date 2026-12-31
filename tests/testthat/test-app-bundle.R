# What the Shiny app needs at deploy time: it must not depend on rhydrovu, which
# shinyapps.io would otherwise install from the branch recorded locally. Cleaning
# (pipeline/clean.R, the only file calling rhydrovu) runs in CI, never in the app.

app_files <- c("app.R", "global.R", "pipeline/display.R", "pipeline/load_cleaned.R")
root <- normalizePath(test_path("../.."), winslash = "/")

# Names the code mentions (not comments): rhydrovu::fn, library(rhydrovu) and
# requireNamespace("rhydrovu") all show up as a package symbol, symbol or string.
packages_used <- function(file) {
  pd <- utils::getParseData(parse(file.path(root, file), keep.source = TRUE))
  unique(gsub("[\"'`]", "", pd$text[pd$token %in% c("SYMBOL_PACKAGE", "SYMBOL", "STR_CONST")]))
}

test_that("the files the app deploys with do not use rhydrovu", {
  for (f in app_files) {
    expect_true(file.exists(file.path(root, f)), info = f)
    expect_false("rhydrovu" %in% packages_used(f), info = f)
  }
})

test_that("display.R holds what the app and loader need from cleaning, without cleaning", {
  env <- new.env()
  sys.source(file.path(root, "pipeline/display.R"), envir = env)
  expect_setequal(ls(env), c("DISPLAY_START", "SMOOTHED_COLUMNS", "use_smoothed"))
  expect_equal(env$DISPLAY_START, as.POSIXct("2025-12-05 08:00", tz = "America/Los_Angeles"))
})

test_that("clean.R takes the same definitions from display.R, so there is one copy", {
  suppressMessages({ library(dplyr); library(tidyr); library(lubridate); library(janitor) })
  env <- new.env(parent = globalenv())
  sys.source(file.path(root, "pipeline/clean.R"), envir = env)
  disp <- new.env()
  sys.source(file.path(root, "pipeline/display.R"), envir = disp)
  expect_identical(get("DISPLAY_START", globalenv()), disp$DISPLAY_START)
  expect_identical(get("SMOOTHED_COLUMNS", globalenv()), disp$SMOOTHED_COLUMNS)
  # not redefined in clean.R itself
  defined_in_clean <- ls(env)
  expect_false(any(c("DISPLAY_START", "SMOOTHED_COLUMNS", "use_smoothed") %in% defined_in_clean))
})

test_that("the deployment bundle holds display.R and load_cleaned.R from pipeline/ and not clean.R", {
  skip_if_not_installed("rsconnect")
  withr::local_dir(root)
  bundled <- rsconnect::listBundleFiles(".")$contents
  pipeline <- sort(grep("^pipeline/", gsub("\\\\", "/", bundled), value = TRUE))
  expect_equal(pipeline, c("pipeline/display.R", "pipeline/load_cleaned.R"))
})
