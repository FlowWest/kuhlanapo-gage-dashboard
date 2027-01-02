# Where the cleaning code lives (R24): once, in pipeline/clean.R, calling the
# rhydrovu troll QA functions with the KuhlaʼNapo values passed explicitly.

suppressMessages({
  library(dplyr); library(tidyr); library(lubridate); library(janitor)
})

test_that("global.R keeps metadata only: no cleaning code", {
  env <- new.env()
  sys.source(test_path("../../global.R"), envir = env)
  moved <- c("build_df_pivot", "wet_state", "submerged_depth_ft", "clean_piezo_depth",
             "remove_diurnal", "prep_hydrovu", "slim_hydrovu", "standardize_hydrovu_cols")
  expect_equal(intersect(moved, ls(env)), character())
  expect_true(all(c("sites", "sensors", "piezo_meta", "join_piezo_meta") %in% ls(env)))
})

test_that("pipeline/clean.R defines build_df_pivot and the prep helpers, and no QA functions of its own", {
  env <- new.env()
  sys.source(test_path("../../global.R"), envir = env)
  sys.source(test_path("../../pipeline/clean.R"), envir = env)
  expect_true(all(c("build_df_pivot", "prep_hydrovu") %in% ls(env)))
  expect_equal(intersect(c("wet_state", "submerged_depth_ft", "clean_piezo_depth",
                           "remove_diurnal"), ls(env)), character())
})

test_that("the KuhlaʼNapo QA values are explicit, and every name is a real rhydrovu argument", {
  env <- new.env()
  sys.source(test_path("../../global.R"), envir = env)
  sys.source(test_path("../../pipeline/clean.R"), envir = env)
  qa <- env$KUHLANAPO_QA
  expect_named(qa, c("submerged", "piezo", "diurnal"), ignore.order = TRUE)
  expect_true(all(names(qa$submerged) %in% names(formals(rhydrovu::submerged_depth_ft))))
  expect_true(all(names(qa$piezo)     %in% names(formals(rhydrovu::clean_piezo_depth))))
  expect_true(all(names(qa$diurnal)   %in% names(formals(rhydrovu::remove_diurnal))))
  # every tunable is spelled out here rather than inherited from a package default
  skip_args <- c("timestamp", "pressure_psi", "baro_psi", "z_baro_ft", "z_trans_ft", "depth", "y")
  for (f in c("submerged_depth_ft", "clean_piezo_depth", "remove_diurnal")) {
    key <- c(submerged_depth_ft = "submerged", clean_piezo_depth = "piezo", remove_diurnal = "diurnal")[[f]]
    tunables <- setdiff(names(formals(getExportedValue("rhydrovu", f))), skip_args)
    expect_setequal(names(qa[[key]]), tunables)
  }
})
