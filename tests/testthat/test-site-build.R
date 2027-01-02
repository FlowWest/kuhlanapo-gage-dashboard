# T19: building the folder that GitHub Pages serves (R18, R22, R32). build_site() copies
# the page files and writes the extracts next to them, so the extracts are generated on
# every run and never committed. The workflow job that deploys it is checked as text.

suppressMessages({
  library(dplyr); library(tidyr); library(lubridate); library(janitor)
})
source(test_path("../../global.R"), local = FALSE)
source(test_path("../../pipeline/clean.R"), local = FALSE)
source(test_path("../../pipeline/extracts.R"), local = FALSE)
source(test_path("../../pipeline/site_build.R"), local = FALSE)

fx <- function(f) readRDS(test_path("fixtures", f))
cleaned <- build_cleaned(prep_hydrovu(fx("raw_gage_slice.rds")), fx("lake_level_slice.rds"))
generated <- as.POSIXct("2026-07-26 08:10", tz = "America/Los_Angeles")

site_src <- normalizePath(test_path("../../site"))
built <- function() {
  out <- file.path(withr::local_tempdir(.local_envir = parent.frame()), "_site")
  res <- build_site(cleaned, site_dir = site_src, out_dir = out, generated_at = generated)
  list(out = out, res = res)
}

test_that("the folder holds the three pages, their code, styles, vendored libraries, layers and captions", {
  b <- built()
  for (f in c("index.html", "stage.html", "piezo.html", "style.css", "captions.html",
              "app.js", "data.js", "map.js", "mapdata.js", "plots.js", "plotdata.js",
              "linking.js", "notes.js", "notedata.js")) {
    expect_true(file.exists(file.path(b$out, f)), info = f)
  }
  expect_true(dir.exists(file.path(b$out, "vendor")) && length(list.files(file.path(b$out, "vendor"))) > 0)
  expect_true(dir.exists(file.path(b$out, "geo")) && length(list.files(file.path(b$out, "geo"), "\\.geojson$")) > 0)
})

test_that("the extracts are written into data/ beside the pages", {
  b <- built()
  expect_setequal(list.files(file.path(b$out, "data")), c("streamgages.json", "groundwater.json", "meta.json"))
  meta <- jsonlite::fromJSON(file.path(b$out, "data", "meta.json"), simplifyVector = FALSE)
  expect_true(!is.null(meta$streamgages$data_through))
  expect_setequal(basename(b$res$files), c("streamgages.json", "groundwater.json", "meta.json"))
})

test_that("a stale data/ folder in the source is never copied: only freshly written extracts are served", {
  src <- withr::local_tempdir()
  file.copy(list.files(site_src, full.names = TRUE), src, recursive = TRUE)
  dir.create(file.path(src, "data"), showWarnings = FALSE)
  writeLines("{}", file.path(src, "data", "stale.json"))
  writeLines("{}", file.path(src, "data", "meta.json"))
  out <- file.path(withr::local_tempdir(), "_site")
  build_site(cleaned, site_dir = src, out_dir = out, generated_at = generated)
  expect_false(file.exists(file.path(out, "data", "stale.json")))
  meta <- jsonlite::fromJSON(file.path(out, "data", "meta.json"), simplifyVector = FALSE)
  expect_true(!is.null(meta$streamgages))            # the real meta.json, not the stale {}
})

test_that("building again replaces the folder instead of mixing with an earlier build", {
  out <- file.path(withr::local_tempdir(), "_site")
  build_site(cleaned, site_dir = site_src, out_dir = out, generated_at = generated)
  writeLines("old", file.path(out, "left-over.txt"))
  build_site(cleaned, site_dir = site_src, out_dir = out, generated_at = generated)
  expect_false(file.exists(file.path(out, "left-over.txt")))
})

test_that("a source folder without the pages is an error, and nothing is left at the output", {
  empty <- withr::local_tempdir()
  out <- file.path(withr::local_tempdir(), "_site")
  expect_error(build_site(cleaned, site_dir = empty, out_dir = out, generated_at = generated), "index.html")
  expect_false(dir.exists(out))
})

test_that("the folder is git-ignored", {
  ig <- readLines(test_path("../../.gitignore"))
  expect_true("_site/" %in% ig)
})

test_that("the app bundle does not carry the site build code", {
  expect_true("site_build.R" %in% readLines(test_path("../../pipeline/.rscignore")))
})

# ---- the workflow job (text checks: it cannot be run here) -------------------------

wf <- paste(readLines(test_path("../../.github/workflows/update-data.yml")), collapse = "\n")
job_block <- function(name) {
  m <- regmatches(wf, regexpr(sprintf("(?s)\n  %s:\n.*?(?=\n  [a-z_]+:\n|$)", name), wf, perl = TRUE))
  expect_length(m, 1)
  m
}

# Two jobs: `site` builds and uploads the folder (no secrets, no environment, so it can be
# proven from any branch) and `pages` deploys it (the only job with Pages permissions).
test_that("a site job builds after the update job and uploads the folder as the Pages artifact", {
  j <- job_block("site")
  expect_match(j, "needs: [gate, update]", fixed = TRUE)
  expect_match(j, "needs.gate.outputs.run == 'true'", fixed = TRUE)
  expect_match(j, "scripts/build_site.R", fixed = TRUE)
  expect_match(j, "actions/upload-pages-artifact@")
  expect_match(j, "path: _site", fixed = TRUE)
})

test_that("the site job builds even when the update job ends red (a stale source), but not when the gate skipped the run", {
  j <- job_block("site")
  expect_match(j, "!cancelled()", fixed = TRUE)
  expect_match(j, "needs.update.result != 'skipped'", fixed = TRUE)
})

test_that("the site job reads the real release, has no secrets, no environment and no write access, and never commits", {
  j <- job_block("site")
  expect_match(j, "releases/download/${{ env.PREFIX }}-latest", fixed = TRUE)
  expect_false(grepl("secrets\\.", j))
  expect_false(grepl("\n    environment:", j))
  expect_false(grepl("permissions:", j))                       # inherits contents: read
  expect_false(grepl("git (add|commit|push)", j))
})

test_that("a pages job deploys the artifact in the github-pages environment, only for the real data", {
  j <- job_block("pages")
  expect_match(j, "needs: [gate, site]", fixed = TRUE)
  expect_match(j, "needs.site.result == 'success'", fixed = TRUE)
  expect_match(j, "(inputs.release_prefix || 'data') == 'data'", fixed = TRUE)   # a scratch run is never public
  expect_match(j, "environment:\n      name: github-pages", fixed = FALSE)
  expect_match(j, "actions/deploy-pages@")
  expect_false(grepl("actions/checkout", j, fixed = TRUE))      # it runs no repository code
})

test_that("only the pages job can write to Pages, and nothing has write access to the repository but the update job", {
  expect_match(wf, "permissions:\n  contents: read\n", fixed = FALSE)          # the top-level default
  expect_equal(lengths(regmatches(wf, gregexpr("pages: write", wf, fixed = TRUE))), 1)
  expect_equal(lengths(regmatches(wf, gregexpr("id-token: write", wf, fixed = TRUE))), 1)
  j <- job_block("pages")
  expect_match(j, "pages: write", fixed = TRUE)
  expect_match(j, "id-token: write", fixed = TRUE)
  expect_false(grepl("contents: write", j, fixed = TRUE))
  expect_false(grepl("secrets\\.", j))
  expect_equal(lengths(regmatches(wf, gregexpr("contents: write", wf, fixed = TRUE))), 1)   # the update job
})

test_that("every action in the workflow is pinned by commit SHA", {
  uses <- regmatches(wf, gregexpr("uses: [^\n]+", wf))[[1]]
  expect_gt(length(uses), 5)
  expect_true(all(grepl("@[0-9a-f]{40}( |$)", uses)), info = paste(uses[!grepl("@[0-9a-f]{40}( |$)", uses)], collapse = "; "))
})

