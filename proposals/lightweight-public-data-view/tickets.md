# Tickets: lightweight public data view

One ticket per branch and PR. Each ticket is developed test-first: write the "Tests first" items as failing tests, make them pass, then clean up. Branch from `lightweight-public-data-view` and open the PR against it, name the branch as shown, one-line commit messages, no rebasing. Close the issue by hand after the merge to it. Nothing merges to `main` without the owner's express permission. `R<n>` refers to requirements in [spec.md](spec.md); "step n" refers to [plan.md](plan.md). `create_issues.sh` turns each `## T..` section into a GitHub issue: T03–T05 in the FlowWest/rhydrovu repo, everything else in this repo.

## T01: Test harness and golden-master baseline for the cleaning pipeline
Branch: `t01-golden-master`. Depends on: none. Requirements: R26, R28 (baseline).

Add testthat and capture today's cleaning output as a golden master, before any refactoring.

Tests first:
- A fixture slice of raw data (a few devices covering a troll pull, a dry well, a pressure plateau, a baro gap) saved under `tests/testthat/fixtures/`.
- The saved outputs of today's `build_df_pivot()` for `smooth = FALSE` and `TRUE` on that fixture.
- A test that rebuilds from the fixture and compares with the saved outputs (passes on unchanged code).

Done when: `Rscript -e 'testthat::test_dir("tests/testthat")'` passes on unchanged code, and the fixture is small enough to commit.

## T02: PR checks and repo hygiene (CI tests, gitleaks, pre-commit, Dependabot)
Branch: `t02-ci-hygiene`. Depends on: T01. Requirements: R36, R37, R40.

Tests first: open a throwaway PR that (a) breaks a test and (b) contains a dummy secret, and confirm both are caught, then revert.

Scope:
- `.github/workflows/ci.yml` running the testthat suite on pull requests, with actions pinned by SHA and minimal permissions.
- gitleaks in CI and as a pre-commit hook (`.pre-commit-config.yaml`, `.gitleaks.toml`).
- `.github/dependabot.yml` for the pinned actions.
- Ask the repo owner to turn on branch protection requiring the check (settings change, not done by the PR).

## T03: rhydrovu: tests for the existing fetch, window and append helpers
Branch: `t03-rhydrovu-helper-tests` (in the FlowWest/rhydrovu repo). Depends on: none. Requirements: R33, R41.

Add tests for `hv_compute_windows()`, `hv_append()` and the other helpers this repo uses, before anything in rhydrovu is refactored. No behaviour change.

Done when: tests pass in rhydrovu and describe current behaviour, including edge cases (no existing data, overlap windows).

## T04: rhydrovu: troll QA functions
Branch: `t04-rhydrovu-troll-qa` (in rhydrovu). Depends on: T01, T03. Requirements: R24, R33, R41.

Move `submerged_depth_ft()`, `wet_state()`, `clean_piezo_depth()` and `remove_diurnal()` from this repo's `global.R` into rhydrovu.

Tests first: tests that reproduce the current KuhlaʼNapo outputs on the T01 fixture values (copy the needed fixtures), plus input-validation failures (`cli::cli_abort()`).

Scope: roxygen docs with units, the KuhlaʼNapo defaults (thresholds, 18 ft ceiling, plateau step) exposed as documented arguments, `data.table` added to DESCRIPTION, NEWS.md entry. Existing signatures untouched. Check that butte-creek-gage-dashboard still loads against the branch.

## T05: rhydrovu: file-sync helper, string-factoring helpers, unknown-parameter warning
Branch: `t05-rhydrovu-file-sync` (in rhydrovu). Depends on: T03. Requirements: R33, R41.

Tests first: load, compute windows, fetch (mocked), append and save with and without an existing file; round trip of string factoring; a warning for an unknown `parameter_id`.

Scope: an incremental file-sync helper replacing the pattern duplicated in this repo and butte-creek-gage-dashboard; roxygen, NEWS.md. Additive only.

## T06: Move cleaning into pipeline/clean.R, calling rhydrovu with explicit KuhlaʼNapo values
Branch: `t06-pipeline-clean`. Depends on: T01, T04. Requirements: R24, R26, R28.

Tests first: the T01 golden-master test, pointed at `pipeline/clean.R`, must pass unchanged.

Scope: `build_df_pivot()` moves from `global.R`; the QA functions are called from rhydrovu with the KuhlaʼNapo values passed explicitly; `global.R` keeps metadata only; `data-raw/report_figures.Rmd` sources the new file. Re-knit the report and compare the figures.

## T07: Deployment-date cutoff and smoothed columns in one cleaned dataset
Branch: `t07-cutoff-and-smooth-columns`. Depends on: T06. Requirements: R25, R26, R27.

Tests first:
- Readings before 2025-12-03 (the 21 rows stamped 1970) are dropped; real readings from 2025-12-03 on are kept.
- The unsmoothed columns equal the golden master, apart from the dropped rows.
- The smoothed columns equal the golden `smooth = TRUE` output.
- The display start constant (2025-12-05 08:00 PT) is exported with the dataset metadata, not applied by cleaning.

Scope: a single dataset holding both variants as columns, plus the shared display start. See spec R25 and R26.

## T08: Validation of fetched and cleaned data
Branch: `t08-validation`. Depends on: T07. Requirements: R34, R29.

Tests first: one failing-input test per check: missing column, wrong type, timestamps outside the deployment period, a missing reading (including one hidden by new rows, and a shifted timestamp with the same row count), values turned into NA, duplicate readings, an older latest reading than the last published data. Plus a passing case.

Scope: `pipeline/validate.R`, which signals a classed error so the job fails closed.

## T09: Public extract writer
Branch: `t09-extracts`. Depends on: T07. Requirements: R3–R5, R9, R12–R13, R17.

Tests first: extract schema; gaps kept as gaps; streamgages at their own 15-minute step for the whole record; groundwater at its own 15-minute step; metadata file (labels, colours, coordinates, data-through dates, window bounds); Pacific times.

Scope: `pipeline/extracts.R`. Record the gzipped size of the extracts in the PR. Add a size check that warns (log message and a GitHub Actions `::warning::` annotation) if the gzipped extracts exceed 700 KB, which leaves the page under the 1 MB budget (R17) with room for libraries and map layers. It must never fail the build or block publishing; a test confirms it returns a warning and not an error. Measured at planning: about 104 KB, growing about 115 KB a year. See plan.md, Risks.

## T10: Publish script with staging, promotion, backups and pruning
Branch: `t10-publish-script`. Depends on: T08, T09. Requirements: R29, R32, R35.

Tests first: against a scratch release, test: promote moves the old files to `data-previous`; a failed validation leaves `data-latest` untouched; a weekly snapshot is created and only the last 8 `data-snapshot-*` releases are kept; the monthly `data-archive` release (permanent, as release assets: one file per asset, under 2 GiB, fewer than 1,000 assets per release, or one release per year) is added to and never pruned or deleted by the script; pruning never touches other tags.

Scope: `scripts/publish_data.sh`, `docs/data-pipeline.md` with the manual restore steps. Seeding `data-latest` from the current `data` branch is a one-off that needs the owner's approval.

## T11: Fetch scripts on release assets, with logging, timeouts and exit codes
Branch: `t11-fetch-scripts`. Depends on: T05, T10. Requirements: R22, R31, R38.

Tests first: per-location fetch errors are logged and counted, not dropped; a failed fetch exits non-zero; timeouts are set; downloads of the release assets retry a few times (a 404 or a dropped connection followed by success is retried, repeated failure errors), because replacing an asset leaves a moment in which it returns 404 (see `docs/data-pipeline.md`).

Scope: new scripts `scripts/fetch_data_hydrovu.R` (piezometers fetched on every run, using the rhydrovu file-sync helper) and `scripts/fetch_data_usgs.R`. The existing `fetch_hydrovu.R`, `fetch_usgs_lake_level.R`, `fetch_nldas_giovanni.R` and the old workflows are **not edited**, because the deployed app relies on them until the transition (T22 deletes them). The new scripts write only to release assets (a staging directory for `publish_data.sh`), never to `data/` or the `data` branch. Time a full daily run including PZ-B3 and PZ-C3 and record it in the PR (concern 3).

Done when: `git diff lightweight-public-data-view -- scripts/fetch_hydrovu.R scripts/fetch_usgs_lake_level.R scripts/fetch_nldas_giovanni.R .github/workflows/hydrovu_refresh.yml .github/workflows/usgs_lake_level_refresh.yml .github/workflows/refresh_nldas_giovanni.yml` is empty in the PR, and any `global.R` diff only adds lines. The same rule holds for T12 and T21: new files only, no edits to the old fetch scripts or workflows.

## T12: Single scheduled workflow (three runs a day), with failure notification
Branch: `t12-scheduled-workflow`. Depends on: T10, T11, T02. Requirements: R22, R23, R29, R30, R36.

Scope: `update-data.yml`, run three times a day at 00:10, 08:10 and 16:10 PT (ten minutes after the vulink uploads at 00:00, 08:00 and 16:00), with a PST and a PDT cron for each (six crons) plus a PT-hour check (hours 00, 08 and 16), `workflow_dispatch`, one concurrency group, minimal permissions, pinned actions. Start as manual-only, then enable the schedule. The old workflows keep running meanwhile. Failure notification uses GitHub's standard failed-workflow notifications (R30), so no custom notifier; confirm the person who last edited the cron has Actions notifications enabled. Run log (R42): a final step appends one line per run (time in PT, run ID, OK/FAIL, latest reading date per source, row counts, snapshot written) to `log.txt` on an orphan `logs` branch and commits it, whether the run passed or failed. The workflow creates the `logs` branch if it doesn't exist, and creates the `data-archive` release if it doesn't exist (the archive itself is release assets, not a branch). This is run history only. GitHub disabling the schedule after 60 days of repo inactivity is a known issue not addressed here (spec Out of scope); document the fix in `docs/data-pipeline.md`: commit a change to the workflow's `cron` line to reactivate it.

Added after review (branch `t12b-nldas-and-partial-failure`, same ticket): (1) NLDAS joins the workflow as a job of its own (`scripts/fetch_data_earthdata.R`, `pipeline/nldas.R`, ported from the `data` branch's script, which is the one that runs), handing `precip_ts.rds` to the publishing job; the pipeline serves the Shiny app as well as the page, and the app needs precipitation. (2) Fetches degrade instead of failing: unavailable new data (failed locations, an API down, NLDAS not yet posted) keeps the stored data, is noted in the run log, and does not hold back the other sources; the run goes red only when a source's newest reading is older than its limit (24 h HydroVu gages and USGS, 10 days NLDAS), checked after publishing (`pipeline/freshness.R`).

Done when: a manual run succeeds; a forced failure leaves published data untouched and sends a GitHub failure notification; a source that is unavailable does not fail the run or stop the others publishing, and a source past its freshness limit fails it.

## T13: Page: scaffold, data loading, error state, embed layout
Branch: `t13-page-scaffold`. Depends on: T09. Requirements: R17, R19, R20, R21.

Tests first: unit tests run with R's `V8` package (decided with the product owner: keeps CI R-only, no Node; the page's logic lives in small pure-function modules that need no DOM, loaded into V8 from testthat) for extract parsing and the error path, e.g. a failed fetch shows a short message.

Scope: `site/index.html`, `stage.html`, `piezo.html` (separate files declaring which panels each has, no URL parameter), one shared `app.js` and `style.css`; the combined layout (shared map, both plots) and the two-page layout (controls on the left and the key map on the right in the first row, the plot full width below; on a narrow screen the controls stack above the map), both filling the embed box width; fixed-height layouts per page, starting from these heights (to be agreed with the Land Trust): combined 800 px desktop and 1300 px mobile, stage and piezometer 650 px desktop and 800 px mobile; no external calls other than the basemap tiles; vendored libraries in `site/vendor/`.

## T14: Page: map
Branch: `t14-page-map`. Depends on: T13. Requirements: R2, R15, R16.

Tests first: the marker list from the metadata has 3 gages and 10 piezometers, with the right shapes and colours; each page's declared panels give the right locations (combined 13, stage 3, piezometer 10) and every map includes the stream channels layer.

Scope: Leaflet map with the preserve boundary, stream channels on every map including the stage page's key map (GeoJSON moved from the map repo into `site/geo/`), markers with short-code labels, only the locations each page plots (all 13 on the combined page), Esri light gray basemap with attribution.

## T15: Page: plots, time windows and presets
Branch: `t15-page-plots`. Depends on: T13. Requirements: R3–R6, R9, R11–R13.

Tests first: window logic as pure functions: default windows (30 days wet/dry rule, 12 months), the four fixed presets, one window per water year the record touches (starting 1 October or the display start, ending on the next 1 October or the latest reading), All Data starting at the display start (2025-12-05 08:00 PT) from the metadata file; nothing before it is plotted.

Scope: uPlot Streamgages plot; Groundwater plot with the lake band and the NAVD88 and Rumsey axes; gaps shown as gaps; Pacific time; project colours and units.

## T16: Page: map-plot linking and direct labels
Branch: `t16-page-linking`. Depends on: T14, T15. Requirements: R14, R15, R16.

Tests first: the shared highlight state: hover on a marker highlights its line and dims the others, and the reverse; clearing works; label nudging separates overlapping end-of-line labels; the transect filter: a transect is an ordered list of piezometers (A: PZ-A1 to A3; B: PZ-B1 to B4; C: PZ-C3, C2, C1 and then PZ-B2, so PZ-B2 is on two transects), choosing one shows only its piezometers and the lake band, choosing it again or "All" restores everything, and the stage gages are never filtered.

Transects (added 2026-12-31): on the combined and piezometer pages the map also draws a line through each transect's piezometers (drawn from the marker positions, labelled "Transect A/B/C"; C runs west to east and ends at PZ-B2, which is also on B), with a wide invisible click area. Clicking one filters the groundwater plot to that transect (the y axis rescales to what is shown). Next to the window buttons, "All / A / B / C" chips do the same so the filter works by keyboard and on touch. The stage page has no transects.

## T17: Page: captions, "data through" notes and dashboard link
Branch: `t17-page-captions`. Depends on: T15. Requirements: R7, R8, R10.

Tests first: the "data through" date per plot; the groundwater download explanation shows only when its data is more than 14 days older than the streamgage data; the link opens the full dashboard in a new tab.

Scope: fixed hand-written captions in `site/captions.html`, drafted for Land Trust review. Until they are reviewed the pages do not show them (`SHOW_CAPTIONS = false` in `site/notes.js`; only "Data through" and the dashboard link show, decided 2026-12-31).

## T18: Page: performance, CSP and basic accessibility
Branch: `t18-page-hardening`. Depends on: T16, T17. Requirements: R17, R21, R39.

Scope: Lighthouse and DevTools run at broadband (under 1 MB gzipped excluding tiles, under 2 s); no CDN requests; CSP via a meta tag; page title and a text alternative for the plots. Record the numbers in the PR.

## T19: Pages deploy in the scheduled workflow
Branch: `t19-pages-deploy`. Depends on: T12, T18. Requirements: R18, R22, R32.

Scope: generate the extracts into the Pages artifact on each run (never committed); enable GitHub Pages; confirm the HTTPS URL and that the deploy reaches visitors within about 10 minutes.

Built as two jobs after `update` (a `site` job that builds and uploads, with no secrets, and a `pages` job that deploys) so the build can be proven from a branch. The live deploy can only be confirmed once the workflow is on `main` (schedules and the `github-pages` environment use the default branch).

## T20: Shiny app reads the cleaned dataset (dev app first)
Branch: `t20-shiny-cleaned-data`. Depends on: T07, T10. Requirements: R26, R27.

Tests first: a unit test that the loader returns the same structure the UI got before, for the default and `?smooth` cases; and that a download which fails once (404) and then succeeds is retried instead of failing the app, because replacing a release asset leaves a moment in which it returns 404.

Scope: replace the cache and merge logic in `app.R` with download and cache of one file; move the date picker's minimum and the data filter to the shared display start (2025-12-05 08:00 PT), so Shiny and the page begin together (it is currently 2025-12-06); update `.rscignore`. Deploy only to the dev app (`kuhlanapo-gage-dashboard-dev-gw`) and smoke-test default, `?mode=stage`, `?mode=piezo` and `?smooth`. Check that the page directory is not in the bundle.

Added scope (decided while building): the app also reads `precip_ts.rds` from `data-latest` (optional: the rainfall layer is skipped if it cannot be had); the cache time to live drops from 24 h to 2 h and the forced 8 AM boundary goes, because the data now arrives three times a day; a failed refresh serves the older copy; the bundle check uses `rsconnect::listBundleFiles()` and a `pipeline/.rscignore`. Done when: the unit tests pass, the server logic runs against the real `data-latest` files, the bundle holds only `clean.R` and `load_cleaned.R` from `pipeline/`, and (with your approval) the dev app is deployed and smoke-tested.

## T21: NLDAS publishes to a release asset, then production Shiny deploy
Branch: `t21-nldas-and-prod`. Depends on: T20. Requirements: R27.

Needs the owner's explicit approval before the production deploy. The NLDAS fetch moved into T12's workflow (a job of `update-data.yml`, so there is one writer; `fetch_data_earthdata.R`), so what is left here is making sure the Shiny app's precipitation comes from `data-latest` and the production deploy. The existing NLDAS script and workflow keep feeding the `data` branch, unedited, until T22.

## T22: Land Trust preview, embed swap and retirement of the old pipeline
Branch: `t22-transition`. Depends on: T19, T21. Requirements: R19, spec Transition.

Checklist, each with the owner's approval where it is destructive:
- Send the Land Trust the preview URL and caption text; agree desktop and mobile embed heights.
- The Land Trust's editor swaps the three iframes for the single embed.
- Disable the old HydroVu, USGS and NLDAS workflows, and delete the old `scripts/fetch_hydrovu.R`, `scripts/fetch_usgs_lake_level.R` and `scripts/fetch_nldas_giovanni.R` (the new `fetch_data_*` scripts replace them).
- Delete the `data` branch (irreversible).
- Take down the old map app (kuulanapo-restoration-map).
- Update CLAUDE.md and set Status to `shipped` on intent.md, spec.md and plan.md.
