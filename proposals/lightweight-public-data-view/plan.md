# Plan: lightweight public data view and pipeline cleanup
Source: spec.md (accepted 2026-12-16, commit 658e74d). Author: Skyler Lewis. Status: accepted.

Commands below come from the repo itself and CLAUDE.md. There is no test runner or linter config yet, so this plan adds testthat (`Rscript -e 'testthat::test_dir("tests/testthat")'`). Rscript is at `C:\Program Files\R\R-4.4.1\bin` on the dev machine.

## Files that change

**This repo, pipeline**
- `scripts/fetch_data_hydrovu.R` (new): reads and writes release assets instead of `data/*.rds`; uses the rhydrovu file-sync helper; fetches piezometers on every run (no `UPDATE_PIEZOMETERS` switch); adds `logger`, request timeouts, per-location error logging and a non-zero exit on failure (R22, R31, R38).
- `scripts/fetch_data_usgs.R` (new): same I/O change, `logger`, timeouts, exit codes.
- **The existing `scripts/fetch_hydrovu.R`, `scripts/fetch_usgs_lake_level.R`, `scripts/fetch_nldas_giovanni.R` and the three old workflows are not edited until the transition (step 12).** The deployed app depends on the `data` branch they feed, so the new scripts are added beside them, write only to release assets, and never touch `data/` or the `data` branch. The old scripts are deleted in T22, together with disabling the old workflows. Until then `global.R` keeps everything the old scripts use (`sensors`, `gages`, `factor_hydrovu_strings()`, `unfactor_hydrovu_strings()`).
- `scripts/fetch_data_earthdata.R` and `pipeline/nldas.R` (new, with T12): the NLDAS fetch ported from the script on the `data` branch (the one the workflow actually runs; `main`'s copy is stale), writing to `publish/` instead of the `data` branch. It is a job of `update-data.yml` of its own, because the Earthdata secrets are in a different environment, and hands `precip_ts.rds` to the publishing job as an artifact (spec Pipeline). The existing NLDAS script and workflow keep feeding the `data` branch, unedited, until the transition (T22).
- `pipeline/freshness.R` and `scripts/check_freshness.R` (new, with T12): fetches degrade instead of failing (unavailable new data keeps the stored data and is noted in `run/notes.txt`), so the run goes red only when a source's newest reading is older than its limit (24 h HydroVu gages and USGS, 10 days NLDAS) (R29, R30). `pipeline/fetch.R` gains `tolerate_fetch_error()` and the notes helpers.
- `scripts/build_data.R` (new): the build step. It cleans, validates, and writes the cleaned dataset and the public extracts.
- `scripts/publish_data.sh` (new): release logic using the `gh` CLI. It uploads to a staging release, promotes to `data-latest`, moves the old files to `data-previous`, writes weekly `data-snapshot-<date>` releases of the whole of `data-latest` (keeps 8, prunes only that prefix), and writes the monthly `data-archive` (R29, R35).
- `pipeline/clean.R` (new): `build_df_pivot()` moves here from `global.R`, builds both smoothed and unsmoothed columns, drops invalid pre-deployment readings (before 2025-12-03), and passes the KuhlaʼNapo troll-QA values explicitly (R24, R25).
- `pipeline/validate.R` (new): required columns and types, timestamps within the deployment period, no duplicate readings, and a comparison with the last published data: every published (site, time) reading still present, no values turned into NA, no older latest-reading date (R34).
- `pipeline/extracts.R` (new): writes the public extracts (streamgages and groundwater, both at their own 15-minute step) and the metadata JSON.
- `global.R`: keeps site, sensor and colour metadata and `join_piezo_meta()`. The troll QA functions, `build_df_pivot()` and the prep helpers leave it.
- `data-raw/report_figures.Rmd`: sources `pipeline/clean.R` and reads the downloaded cleaned dataset. Figure output must not change (R28).

**This repo, Shiny**
- `app.R`: the data layer becomes "download one cleaned file and cache it". `read_cached_data`, `refresh_cache_async`, the three `*_data` reactives and `pivot_bundle` are replaced. `?smooth` selects the smoothed columns, and the pivoted structure handed to the UI is unchanged (R27).
- `.rscignore`: add `pipeline`, `site`, `tests`, `proposals`, `docs`, `CLAUDE.md`.

**This repo, public page and CI**
- `site/index.html`, `site/app.js`, `site/style.css`, `site/vendor/` (Leaflet, uPlot, vendored, no CDN), `site/geo/*.geojson` (boundary, streams, piezometers, approximate gages, from the map repo), `site/captions.html` (new): the page (R1–R21, R39).
- `.github/workflows/update-data.yml` (new): one workflow doing fetch, build, publish and Pages deploy, three times a day (00:10, 08:10 and 16:10 PT, ten minutes after the vulink uploads). It has a PST and a PDT cron for each time (six in all) plus a PT-hour check, `workflow_dispatch`, a concurrency group, minimal permissions and actions pinned by SHA (R22, R23, R36). A final step appends a run line to `log.txt` on the orphan `logs` branch (R42). The steps are the two fetch scripts, `scripts/build_data.R` (validates the raw data, builds the cleaned dataset into `gage_cleaned.rds`, validates that; `pipeline/runlog.R` holds the run line and summary), `scripts/publish_data.sh`, then `scripts/run_line.R` and `scripts/append_log.sh` for the log. Dispatch inputs: `release_prefix` (a scratch prefix for a trial run; a prefix with no releases forces a failed run) and `first_run` (the one run that creates `gage_cleaned.rds`). The monthly archive is stored as release assets (R35), not commits.
- `.github/workflows/hydrovu_refresh.yml` and `usgs_lake_level_refresh.yml`: deleted at the end of the transition.
- `.github/workflows/ci.yml` (new): tests and gitleaks on pull requests (R37, R40).
- `.github/dependabot.yml` (new) and `.pre-commit-config.yaml` plus `.gitleaks.toml` (new): R36, R37.
- `tests/testthat/` (new): golden-master, validation, extract and publish-logic tests, with a small fixture under `tests/testthat/fixtures/`.
- `docs/data-pipeline.md` (new): manual run, restore from `data-previous`, snapshot or archive, and how to re-fetch (R35).
- `CLAUDE.md`: updated when the architecture changes, and gets the Proposals section the plan skill expects.

**rhydrovu (separate repo, additive only)**
- `R/troll.R` (new): `submerged_depth_ft()`, `wet_state()`, `clean_piezo_depth()`, `remove_diurnal()` with documented, defaulted arguments, `cli::cli_abort()` and input validation.
- `R/file_sync.R` (new): the load, compute-windows, fetch, append and save helper. Also a string-factoring helper and a warning for unknown `parameter_id`s.
- `tests/testthat/test-troll.R`, `test-file_sync.R`, `NEWS.md`, `DESCRIPTION` (adds `data.table`).

## How the work is delivered

- **Test-driven.** Every ticket starts with failing tests (the "Tests first" list in its ticket), then the smallest code that passes, then cleanup. The first commit on each branch is the failing tests. Browser-only behaviour on the page (layout, linking) gets a short manual checklist in the PR instead, plus unit tests for the pure logic (window maths, label nudging, extract parsing).
- **One branch and one PR per ticket**, branched from `lightweight-public-data-view`, named `t<NN>-<slug>`, one-line commit messages, no rebasing (merge `lightweight-public-data-view` in if needed). PRs target the `lightweight-public-data-view` integration branch (same name in FlowWest/rhydrovu), and nothing merges to `main` without the owner's express permission. Each PR is small enough to review alone and closes its ticket. Tickets are in [tickets.md](tickets.md), and [create_issues.sh](create_issues.sh) opens them with `gh issue create` (T03–T05 in the FlowWest/rhydrovu repo, the rest here).
- **Integration branch.** `lightweight-public-data-view` collects the merged tickets; the reviewed PR #1 to `main` ends the work (rhydrovu's waits for a check that butte-creek-gage-dashboard still loads against it). "Closes #N" only fires on a merge to the default branch, so each issue is closed by hand when its PR merges to the integration branch. GitHub runs cron triggers only from the default branch and lists `workflow_dispatch` workflows only once they are on it, so the scheduled workflow (T12) and Pages deploy (T19) reach `main` early in a small PR, `workflow_dispatch` only, before they are tested for real. CI (T02) runs on PRs to the integration branch as well as `main`. Until rhydrovu's integration branch reaches its `main`, `ci.yml` installs rhydrovu from that branch (T06 needs the troll QA functions), and a deploy of the app needs that rhydrovu version installed locally; point `ci.yml` back at the default branch when rhydrovu merges.
- **Order and dependencies** are in the tickets (`Depends on:`). The steps below are the same work grouped by phase. Tickets T13–T18 (the page) can run in parallel with T10–T12 (publishing) once T09 exists.

## Order of work

Steps map to tickets: 1 = T01, T02; 2 = T03–T05; 3 = T06, T07; 4 = T08, T09; 5 = T10; 6 = T11; 7 = T12, T19; 8 = T02; 9 = T13–T18; 10 = T20, T21; 11–12 = T22.

1. **Golden master before touching anything.** Pick a fixture slice of current raw data (a few devices, with a troll pull, a dry well and a plateau), run today's `build_df_pivot()` with `smooth = FALSE` and `TRUE`, and save both outputs. Add the first testthat file. *Verify:* the test passes against unchanged code.
2. **rhydrovu branch.** Add tests for the existing fetch, compute-windows and append helpers first. Then add the troll functions with tests that reproduce the golden-master values, the file-sync helper, NEWS and `data.table`. Existing signatures stay unchanged. *Verify:* `devtools::test()` in rhydrovu; run the butte-creek-gage-dashboard tests, or at least load its code, against the branch (R33).
3. **Restructure cleaning here.** Create `pipeline/clean.R`, call the rhydrovu functions with explicit KuhlaʼNapo values, emit both variants and apply the deployment cutoff. Move `build_df_pivot()` and the QA functions out of `global.R`. *Verify:* golden-master tests pass; re-knit `report_figures.Rmd` and compare the figures (R26, R28).
4. **Validation and extract writer** (`pipeline/validate.R`, `pipeline/extracts.R`) with tests, including a bad-input case for each check. Record the gzipped extract sizes and add a warn-only size check (see the R17 risk below). *Verify:* tests, plus size under budget.
5. **Publish script.** Write `publish_data.sh` and test it against a throwaway scratch release before pointing it at `data-latest`. Seed `data-latest` once from the current `data` branch files (needs your approval). *Verify:* the dry run promotes, rolls back, snapshots and prunes only `data-snapshot-*` tags.
6. **Fetch scripts** move to release assets, with logging, timeouts and exit codes. *Verify:* run locally against the scratch release; **time a full run including piezometers**, especially PZ-B3 and PZ-C3 (concern 3).
7. **Scheduled workflow**, first with `workflow_dispatch` only, writing to the real release but not yet Pages. Then add the cron triggers, failure notification and the Pages deploy. The old workflows keep running during this step. *Verify:* a manual run, a forced failure that leaves published data untouched (R29), and a notification received.
8. **CI and hygiene**: `ci.yml`, gitleaks pre-commit and CI, Dependabot. Turning on branch protection is a repo setting, so I'll ask you to do it or approve it (R40).
9. **Public page** (can start after step 4 using sample extracts, in parallel with 5–8). Build in this order: data load and error state; map; the two plots with their windows and presets; linking and labels; captions and "data through" notes; embed layout. *Verify:* each item in Proof.
10. **Shiny switch.** Change `app.R`, add the `.rscignore` entries, **deploy to the dev app (`kuhlanapo-gage-dashboard-dev-gw`) first** and confirm the site directory is excluded from the bundle. The app's UI and `?mode` and `?smooth` URLs must behave as today (R27). The prod deploy needs your explicit approval, per the standing rule.
11. **Preview and Land Trust review.** Send the preview URL and caption text. Settle the Wix editor type and desktop and mobile embed heights (concern 1), then swap the embed (a manual step by the Land Trust's editor).
12. **Close the transition**, each with your approval where noted: disable the old workflows, delete the `data` branch (approval), take down the old map app (approval), update CLAUDE.md, and set all three files to `shipped`.

## Risks

- **Riskiest step: 3 (restructuring cleaning), then 10 (Shiny switch).** Cleaning logic is subtle (plateaus, hysteresis, windowed fits), and a silent change would alter published numbers. The golden master is the guard; step 1 must come first. Step 10 touches prod, hence the dev deploy and the approval.
- **rhydrovu is shared.** Other projects pin or install from GitHub; an unreleased branch must not become their default. Keep changes additive, don't bump behaviour, and install from a ref until merged.
- **Release assets are public and have no history.** Bad data would reach the Shiny app and page together. Mitigated by R34 validation, staging, `data-previous`, weekly snapshots and the monthly archive. A pruning bug could delete the wrong release, so the prune is restricted to the `data-snapshot-` prefix and is tested.
- **One writer.** NLDAS is a job of the same workflow that hands its file to the publishing job, so there is a single writer to the release and one promotion; the old NLDAS workflow keeps writing only to the `data` branch until T22.
- **Degrading instead of failing hides a stalled source unless it is watched.** A source that cannot be fetched no longer fails the run, so a permanent break (an expired credential, a retired API) would otherwise be silent. The freshness check (24 h, 24 h, 10 days) fails the run, after publishing the good data, once a source is that far behind. The limits are in `pipeline/freshness.R`. NLDAS posts about five days late (stored file ends 25 Dec on 29 Dec), which is why its limit is 10 days.
- **A short 404 window when an asset is replaced.** Replacing a release asset deletes and re-uploads it, so a reader can get a 404 for that file for a moment. Readers retry: the fetch scripts and the Shiny app retry a failed download a few times, a few seconds apart (T11, T20; tested).
- **Three runs a day shorten what `data-previous` protects.** Each successful run replaces `data-previous` with the set before it, so it reaches back about 8 hours, not a day. A bad set that passes validation is recoverable from `data-previous` only until the next good run; after that use the weekly snapshot (`docs/data-pipeline.md`). The `data-latest` readers see data up to three times a day, so the Shiny app's 24 h cache (T20) is the slowest path to new data and should be reconsidered then.
- **Run cost at three a day.** Each run fetches, cleans (about 317 k rows), validates, publishes and deploys the page, and appends a line to `logs`. That is within the free Actions allowance for a public repository, but the full run is timed in T12 and the cron times are set in one place. GitHub starts scheduled runs late under load, so a run can start some minutes after its cron time; the 10-minute margin after the upload is a floor, not a guarantee.
- **Known issue, not addressed: GitHub can switch off the scheduled workflow.** In a public repository GitHub disables scheduled workflows after 60 days with no repository activity. Today the daily data commits keep the repo active; with release assets there are none, so the scheduled job could stop silently, and failure notifications (R30) can't fire for a job that no longer runs. GitHub's docs don't say whether a commit made with the workflow's own token counts as activity, and no source we found confirmed it, so the `logs` commit (R42) is a run history only and is not relied on as a keep-alive. Regular development and merged Dependabot PRs will usually keep the repo active. The visible "Data through" date on the page shows a stall. Fix if it happens: commit a change to the workflow's `cron` line, which GitHub's docs say reactivates it. T12 documents this.
- **Failure notifications are GitHub's standard ones (R30).** They go to the person who last edited the workflow's cron schedule, if that person has Actions notifications enabled. Check that setting when the workflow is enabled in T12.
- **Pages and the Shiny app are separate deploy targets.** A bad page deploy doesn't affect data, but the page can break on an extract schema change if the R writer and JS reader drift. They live in one PR and are tested together.
- **Fixed Wix height (concern 1, resolved: fixed is fine).** The exact desktop and mobile heights are still unagreed, so the layout may need small rework once they are known. T22 is the checkpoint.
- **Piezometer fetch time (every run, so three times a day)** (concern 3): if the startTime fix doesn't hold, the job runs long. Timed in step 6.
- **Basemap terms** (Esri World Light Gray) are unconfirmed, a spec assumption. Check before go-live; the fallback is another free tile source.
- **Meta CSP is partial.** A `<meta>` CSP can't set `frame-ancestors`, so it doesn't stop the page being framed elsewhere (fine for a public page). It must allow the basemap tile host.
- **Unresolved but planned around:** none open. Concern 6 (cleaning changes take effect at the next run) is accepted as is and documented in `docs/data-pipeline.md`.
- **R17 size budget (measured 2026-12-16).** Prototype extracts built from local data (about 10 months of record, 316,930 rows; re-measured 2026-12-28 with streamgages at their own 15-minute step for the whole record, and groundwater at 15 minutes too, as decided on 2026-12-28) came to about 312 KB gzipped: streamgages 77 KB, groundwater 234 KB, metadata 1 KB. Hourly groundwater would have been 62 KB. Values are rounded to 2 decimals, the precision the app shows. Piezometer readings are snapped to the nearest 15-minute step, because some loggers run on a 5-minute phase. Map layers are about 30 KB raw (about 10 KB gzipped). Leaflet and uPlot plus page code are estimated at 85 KB gzipped, not yet measured. That is roughly 410 KB against the 1 MB budget. The record grows about 375 KB gzipped a year, so the extracts alone would reach the 700 KB warning level after about 1 more year, and the page as a whole would pass 1 MB after about 1.5 years. Mitigation: T09 adds a size check that logs a warning (and a GitHub Actions warning annotation) if the gzipped extracts exceed 700 KB. It never fails the build or blocks publishing, so the page and data keep updating; the run log line records the size so the trend is visible. Fallbacks if that is hit, cheapest first: hourly means for groundwater older than the last few months (the smoothed series changes slowly), or load a recent window first and fetch the full record only for the All Data and Water Year to Date presets. Neither is built now. The 2 s load time (parse and draw about 80,000 points) is not yet measured; T18 checks it.
- **Requirements with weaker proof:** R17 (2 s load) and R19 (fit in the Wix box) depend on real devices and the real Wix page; they're checked manually.

## Proof

| Requirement | Check |
|---|---|
| R26, R27, R28 (cleaned data matches today's, Shiny unchanged, report unchanged) | `tests/testthat/test-clean-golden.R` compares both variants with the saved golden output; re-knit `report_figures.Rmd` and compare the figures; dev-app smoke test of default, `?mode=stage`, `?mode=piezo`, `?smooth` |
| R24, R25, R41 (cleaning exists once, cutoff, rhydrovu quality) | `tests/testthat/test-cutoff.R`; rhydrovu `devtools::test()` and `devtools::check()`; grep shows no duplicate of the QA functions |
| R34, R29 (validation, fail-closed) | `test-validate.R` with one bad-input case per check; forced-failure run in step 7 leaves the previous release intact |
| R35 (backups, restore) | `test-publish.R` against a scratch release, plus a rehearsed restore from `data-previous` and from a snapshot |
| R31, R38 | Fetch tests for per-location error logging; local run exits non-zero on a forced failure |
| R22, R23, R30, R36, R37, R40 | Manual and scheduled runs of the workflow; a failure notification received; `ci.yml` green on a PR; gitleaks flags a planted dummy secret in a test branch |
| R33 | rhydrovu additions are additive: existing signatures unchanged, rhydrovu tests pass, and butte-creek-gage-dashboard still loads against the branch (step 2) |
| R42 | `test-publish.R` or a workflow test of the log line format; after a manual run, `log.txt` on `logs` has one new line with run ID, status, latest dates, row counts |
| R32 | `git count-objects -vH` and clone size unchanged after a week of scheduled runs |
| R1–R16 | `test-extracts.R` for window logic (R11–R13, with fixtures for wet and dry periods and a Water Year boundary); manual checklist in a browser at desktop and mobile widths for map, plots, linking, labels, captions, dates and the dashboard link |
| R17, R18 | Chrome DevTools throttled to broadband and Lighthouse; transferred size under 1 MB gzipped excluding tiles; the HTTPS URL |
| R19, R20, R21 | Embed the preview in a test page at the Wix heights; block the extract URL and see the error message; DevTools network tab shows no HydroVu, USGS or Shiny calls |
| R39 | Network tab shows only same-origin scripts, styles and fonts (plus tiles); CSP meta present |

## Possible later (placeholder, not in this change)

- **CNRFC rainfall via Mesonet as an alternative to NLDAS.** The owner may add it as a second precipitation source. Nothing is built or specified yet. When it is taken up, it would be one more `scripts/fetch_data_*.R` writing its own release asset beside the NLDAS one, with the choice of source made in the cleaning step. The fetch layout (one script per source, one asset per source) already leaves room for it.

## Alternatives considered

- **Moving `build_df_pivot()` into rhydrovu too.** Rejected for now: it is KuhlaʼNapo-specific, and the spec limits the move to the general troll QA functions.
- **Computing the smoothed series on demand in Shiny.** Rejected: it costs the cold-start time we are removing, and the spec says to publish both variants as columns.
- **Plotly for the page.** Rejected: about 3.5 MB breaks the R17 budget; uPlot is about 50 KB.
- **A JS build step or a separate page repo.** Rejected by the spec (R-only CI; one PR for writer and reader).
- **A `R/` folder for pipeline code.** Rejected: Shiny auto-sources `R/` at app start. `pipeline/` stays out of the bundle through `.rscignore`.
