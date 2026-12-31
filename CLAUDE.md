# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this is

A Shiny app (deployed to shinyapps.io as `flowwest/kuhlanapo-gage-dashboard`) showing stream stage, groundwater and precipitation for the KuhlaʼNapo restoration site near Clear Lake, CA. It is plain R with no `renv.lock`, no `tests/` and no linter config, and there is no PR CI. Rscript and pandoc are not on PATH by default on the Windows dev machine; Rscript is under `C:\Program Files\R\R-4.4.1\bin`, and pandoc is bundled inside RStudio's Quarto install.

## Commands

- Run the app locally: `shiny::runApp()` from the repo root (the app uses `here::here()`, so run it from the project root). Set `FORCE_LOCAL <- T` in `app.R` to use `.cache/` data only.
- URL parameters: `?mode=stage` or `?mode=piezo` selects a view, and `?smooth` suppresses the daily groundwater cycle. These are the views embedded on the Land Trust's Wix page, so keep them working.
- Fetch scripts (need `HYDROVU_CLIENT_ID` and `HYDROVU_CLIENT_SECRET` in the environment, e.g. `.Renviron`): `Rscript scripts/fetch_hydrovu.R`, `scripts/fetch_usgs_lake_level.R`, `scripts/fetch_nldas_giovanni.R`. These and the three old workflows feed the `data` branch that the deployed app reads. **Do not edit them** until the transition (T22) deletes them; the lightweight view's fetch scripts are new files named `scripts/fetch_data_*.R` that write only to release assets.
- Report figures: knit `data-raw/report_figures.Rmd` with `rmarkdown::render()`.
- Deploy: `rsconnect::deployApp()`. Always ask the user before deploying or changing anything on prod. The dev app has its own `.dcf` under `rsconnect/`. The app no longer uses rhydrovu (cleaning runs in CI), so a deploy does not install it.

## Architecture

**Data flow today.** Three GitHub Actions workflows (`.github/workflows/`) fetch HydroVu, USGS lake level (site 11450000) and NLDAS precipitation. Each commits an RDS file to the **`data` branch**, not `main`, under `data/` (`gage_data.rds`, `usgs_lake_level_11450000.rds`, `precip_ts.rds`). The workflows check out `data` and use a rebase-retry push loop, because they race each other. HydroVu and USGS run twice a day in UTC and gate on the Pacific hour. The deployed (production) Shiny app still downloads these files from the GitHub raw URLs (24 h TTL, forced refresh after 8 AM PT) until T21 deploys the new one; the app on the integration branch reads the `data-latest` release instead (see `app.R` below). The `.cache/` and `data/` copies on `main` are only local working copies.

**Cleaning happens once per scheduled run in CI, not in the app.** It is split like this:
- `global.R` holds metadata shared by the app, the report and the scripts: site, sensor and color metadata (`sites`, `sensors`, `piezo_colors`, `piezo_meta`, with `join_piezo_meta()`). `piezo_meta` has survey elevations with `effective_date`s, and readings are never retroactively re-referenced.
- `pipeline/clean.R` holds `build_df_pivot()` (raw HydroVu plus lake level into the pivoted data the UI uses), the raw-table prep helpers (`prep_hydrovu()` etc.) and `KUHLANAPO_QA`, the KuhlaʼNapo values passed explicitly to the QA functions. Source it after `global.R`. `build_cleaned()` there gives the one cleaned dataset (cutoff applied, smoothed columns added). It is the only file that calls rhydrovu, so the deployed app does not carry it: `pipeline/display.R` holds what the app also needs (`DISPLAY_START`, `SMOOTHED_COLUMNS`, `use_smoothed()`) and `clean.R` sources it.
- `pipeline/validate.R` holds `validate_raw()` and `validate_cleaned()`, which fail closed with a `pipeline_validation_error` before anything is published. Given the last published data they compare the (code, timestamp) index (nothing published may go missing) and count values that turned into NA; passing `previous = NULL` skips that for a deliberate change.
- `pipeline/extracts.R` holds `write_extracts()`, which writes the static page's JSON (`streamgages.json`, `groundwater.json`, `meta.json`) from the cleaned dataset: every 15-minute step from the display start, 2 decimals, `null` for gaps, plus the window presets and a warn-only gzipped size check.
- `scripts/publish_data.sh` publishes data files as GitHub release assets (`data-latest`, `data-previous`, weekly `data-snapshot-<date>`, monthly `data-archive`) with a staging step and rollback. Its tests run only on request (`PUBLISH_TEST_SCRATCH=1`) against scratch releases. `docs/data-pipeline.md` has the manual restore steps.
- `pipeline/fetch.R` and `scripts/fetch_data_hydrovu.R` / `fetch_data_usgs.R` are the new scheduled fetch (three runs a day): they download the stored file from the `data-latest` release (retrying a 404 or dropped connection), append what is new, and leave the result in `PUBLISH_DIR` (default `publish/`, git-ignored) for `publish_data.sh`. They use `logger`, set timeouts, count and log per-location failures (rhydrovu's `hv_readings()` only warns) and note them for the run log, and exit non-zero only when they cannot produce a valid output (no credentials, no stored file); unavailable new data is not an error. Tests: `tests/testthat/test-fetch.R` (no network). They never write to `data/` or the `data` branch.
- `scripts/build_data.R` (validate, clean, validate; writes `gage_cleaned.rds`), `scripts/append_log.sh` and `scripts/run_line.R` (the run log on the `logs` branch, `pipeline/runlog.R`) and `.github/workflows/update-data.yml` make up the scheduled run: fetch (HydroVu, USGS, and NLDAS rainfall in its own job, `scripts/fetch_data_earthdata.R`, `pipeline/nldas.R`), build, `publish_data.sh`, freshness check (`scripts/check_freshness.R`, `pipeline/freshness.R`), log. Fetches degrade instead of failing: unavailable new data keeps the stored data and is noted, and the run goes red only if a source is past its freshness limit. Tests: `test-runlog.R`, `test-nldas.R`, `test-freshness.R`. See `docs/data-pipeline.md`.
- The troll QA functions live in rhydrovu (not here): `submerged_depth_ft()` (barometric compensation), `wet_state()`, `clean_piezo_depth()` (removes spikes and dips from troll pulls) and `remove_diurnal()` (the `?smooth` series). They need the rhydrovu version from the `lightweight-public-data-view` branch until it reaches rhydrovu `main`; the plain 0.1.0 does not have them.

`app.R` (about 1,100 lines) is UI plus server in one file. It no longer cleans anything: `pipeline/load_cleaned.R` downloads `gage_cleaned.rds` (and `precip_ts.rds` for the optional rainfall layer) from the `data-latest` release into `.cache/data/`, retries a failed download (a 404 while an asset is being replaced), refreshes a copy older than 2 hours (`APP_CACHE_TTL_S`) and serves the older copy if a refresh fails. `load_cleaned()` applies the shared display start (2025-12-05 08:00 PT) and `?smooth`, and the result is held once per process in the `pivot_cache` environment. Tests: `tests/testthat/test-load-cleaned.R` (no network). Memory is tight on the 1 GB shinyapps.io instance, which is why there is no `future` multisession plan (see the comment in `app.R`).

**Not deployed with the app.** `.rscignore` excludes `.github`, `scripts`, `rsconnect`, `.claude`, `.cache`, `tests`, `docs`, `proposals` and `CLAUDE.md`. `rsconnect` only matches top-level names there, so `pipeline/.rscignore` holds back the `pipeline/` files the app does not use (only `display.R` and `load_cleaned.R` go with the app, so a deploy no longer installs rhydrovu; `tests/testthat/test-app-bundle.R` guards that). `data-raw/` has its own `.rscignore` too, and it holds the report, the IDW grid prep and one-off migration scripts.

**External packages.** HydroVu access goes through `github::FlowWest/rhydrovu` (`hv_connect`, `hv_readings`, `hv_compute_windows`, `hv_append`). The same package is used by `butte-creek-gage-dashboard`, so changes to it must stay backwards compatible. Raw HydroVu files are stored with string columns as factors (`factor_hydrovu_strings()` / `unfactor_hydrovu_strings()`) because that reads about 6x faster.

## In-flight work

The `proposals/` folder holds the intent, spec and plan for a lightweight public data view and a pipeline cleanup (cleaning once a day in CI, data in release assets instead of the `data` branch, a static GitHub Pages view embedded in Wix). Read `proposals/lightweight-public-data-view/spec.md` before touching the workflows, the data layer in `app.R`, or `pipeline/clean.R`, because the spec constrains them (for example, the cleaned dataset must keep matching what the app builds today).

## Proposals

Each change in `proposals/<name>/` has `intent.md`, `spec.md` and `plan.md`, plus here `tickets.md` and `create_issues.sh`. Status is a single line in each file's header (`draft`, `accepted`, `rejected`, `shipped`, `superseded`). Only change a status when the user explicitly says so. Keep `plan.md` in sync with the code as the work changes, and when the change is merged set all the proposal's files to `shipped`. Do not run `create_issues.sh` until the plan is `accepted`.

## Conventions

- Git: one-line commit messages, no rebasing (merge to reconcile divergence), and PRs against `main`, except that the lightweight public data view work uses `lightweight-public-data-view` as the integration branch (branch from it, PR into it, close issues by hand). Never merge to `main` without the owner's express permission.
- Dates and times shown to users are in `America/Los_Angeles`.
- Site codes, colors, units and datum labels (ft NAVD88, with a secondary ft Rumsey axis, zero at 1320.74 ft NAVD88) are the project standard. Take them from `global.R` rather than redefining them.
