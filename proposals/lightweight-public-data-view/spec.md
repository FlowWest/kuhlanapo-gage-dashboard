# Spec: KuhlaʼNapo lightweight public data view and pipeline cleanup
Source: [intent.md](intent.md) (accepted 2026-12-10, from commit a13e8ee). Author: Sadie Gill and Skyler Lewis, FlowWest. Status: accepted.

## Summary
A static web page, rebuilt three times a day and embedded on the Lake County Land Trust's Wix page, either as one iframe (a combined page) or as two (a stage page and a piezometer page); the layout is chosen with the Land Trust. It shows a map of the monitoring locations linked to two plots, streamgage depth and groundwater elevation with lake level, so community members and donors can see quickly how water on the preserve is behaving. The page links to the full Shiny dashboard. Behind both views, the pipeline is restructured so cleaning runs in CI on each scheduled run (three times a day) and both read the same cleaned output. Everything except the shared rhydrovu functions lives in the single kuhlanapo-gage-dashboard repository.

## Requirements

**Public view: content**
1. The site offers three pages built from the same code and data, so either layout can be embedded: a combined page (`index.html`) with one shared map and both plots, a stage page (`stage.html`) with a key map and the Streamgages plot, and a piezometer page (`piezo.html`) with a key map and the Groundwater plot. Each page is a separate HTML file, not a URL parameter.
2. Every map shows the preserve boundary and the stream channels (so the bifurcation behind the streamgage takeaway is visible) and the locations its page plots: the combined map has all of them, 3 streamgages (MC-01 to MC-03) and 10 piezometers (PZ-A1 to PZ-C3); the stage page's map the 3 streamgages; the piezometer page's map the 10 piezometers.
3. The Streamgages plot shows water depth (ft) per gage, with dry periods as zero and missing data as a gap.
4. The Groundwater plot shows groundwater elevation per piezometer with the Clear Lake level band (USGS 11450000), on a ft NAVD88 axis with a secondary ft Rumsey axis.
5. Piezometer gaps (not yet downloaded, dry well, masked readings) show as gaps, never as interpolated lines or flatlines.
6. The Groundwater plot suppresses the daily cycle using the same logic as the Shiny app's `?smooth` view.
7. Each plot shows "Data through <date>". The Groundwater plot explains periodic field downloads when its data is more than 14 days older than the streamgage data.
8. Each plot has a short plain-language caption stating its takeaway from the intent.
9. Dates and times are in Pacific time. Location names, standard colors, units, and datum labels match the Shiny app and project reports.
10. The page links to the full Shiny dashboard (`https://flowwest.shinyapps.io/kuhlanapo-gage-dashboard/`), opening it in a new tab.

**Public view: time window**
11. Streamgages: the window ends at the latest streamgage reading and covers 30 days if any gage had depth > 0 in those 30 days, otherwise 12 months.
12. Groundwater: the window ends at the latest piezometer reading and covers 12 months, or the full record if shorter.
13. Each plot has a time window control with the presets 1d, 7d, 30d and 12m, then one button for each water year the record touches (WY2026, WY2027, labelled by the year it ends in), then All Data. A water year runs 1 October to 30 September; a finished one ends on 30 September, the running one at that plot's latest reading, and one that began before the display start starts there (the button's hover text says where the data starts). The other windows end at that plot's latest reading (as in R11 and R12). A water year window starts on its 1 October (or the display start, if later). All Data starts at the display start in R25 (2025-12-05 08:00 PT). The defaults are the windows in R11 and R12. A page has no other controls (no variable or plot options). On the stage and piezometer pages the controls sit to the left of the map in the first row, to save height. Interactions are otherwise tooltips, map–plot linking, and the link to the full dashboard.

**Public view: linking and labels**
(Added 2026-12-31, not numbered so the others keep theirs: on the combined and piezometer pages the map draws a line for each piezometer transect (A, B, C; transect C runs west to east and ends at PZ-B2, which is therefore on both B and C) and choosing one, on the map or with the All / A / B / C buttons, shows only that transect's piezometers and the lake level on the groundwater plot; choosing it again, or All, shows everything.)
14. Hovering or tapping a map location highlights its line and dims the others, and the reverse. Moving off or tapping elsewhere clears it.
15. Each map marker matches its line's color, and streamgages and piezometers have different marker shapes.
16. Every marker and every line carries its short code (for example MC-01, PZ-B2) as a text label.

**Public view: performance and embedding**
17. Each page shows its map and plots within 2 s on typical desktop broadband, with under 1 MB transferred (compressed, not counting basemap tiles).
18. The page is served over HTTPS at a stable URL from free hosting.
19. As a Wix embed, each page fills its embed box at any width and fits within the box heights set for Wix's desktop and mobile layouts. Each of the three pages has its own heights, so the Land Trust can embed the combined page once or the stage and piezometer pages separately.
20. If the data can't load, the page shows a short message instead of empty plots.
21. The page contains no credentials and calls no HydroVu, USGS, or Shiny endpoints at view time.

**Pipeline**
22. One scheduled job, run three times a day at 00:10, 08:10 and 16:10 PT (ten minutes after the vulink uploads at 00:00, 08:00 and 16:00 local time), fetches HydroVu (streamgages and piezometers) and USGS lake level, builds the cleaned dataset, and rebuilds and deploys the page.
23. A manual refresh runs the same job on demand, queued with the scheduled run. No data is published from a local machine.
24. The cleaned dataset comes from the existing cleaning logic, which exists exactly once (KuhlaʼNapo pipeline here, troll QA functions in rhydrovu).
25. Cleaning drops only invalid readings timestamped before the network's first real reading (2025-12-03; this removes the 21 rows stamped 1970-01-01). Real readings from 2025-12-03 11:00 PT (19:00 UTC) to 2025-12-05 07:45 PT stay in the cleaned dataset. Both views start at a shared display start of 2025-12-05 08:00 PT (chosen by the product owner as the start of the deployment record; PZ-B1 has no readings until 2026-04-30), so those early readings are kept but not shown.
26. For the same raw data, the cleaned dataset matches what the current Shiny app builds at startup, except for the rows dropped by R25.
27. The Shiny app reads the published cleaned dataset (including the smoothed series for `?smooth`) instead of cleaning at startup, and its UI and URL parameters behave as today, except that its date range starts at the shared display start (R25).
28. The report figures (`report_figures.Rmd`) are unchanged by the restructuring.
29. A failed build or check leaves the previously published data and page live. A source whose new data is unavailable (a location that cannot be fetched, an API that is down, NLDAS not yet posted) does not fail the run or hold back the others: it keeps its stored data, the problem is logged and noted in the run log, and whatever new data the other sources have is published. Data that is wrong, as opposed to unavailable, still fails the run (R34).
30. A failed run is reported through GitHub's standard failed-workflow notifications (to the person who last edited the workflow's schedule, and to repository watchers). No custom notifier is built. Because unavailable data does not fail a run (R29), the run also fails once a source has fallen too far behind: its newest reading is older than 24 hours for HydroVu (gages) and USGS, or 10 days for NLDAS, which posts about five days late. The limits are in one place in the code, so a persistent outage or an expired credential is not silent.
31. Fetch errors for individual locations are logged, not silently dropped.
32. Publishing data adds nothing to the git repository's history.
33. rhydrovu changes are backwards compatible, or are evaluated against butte-creek-gage-dashboard and whychusModel before merging.
34. Before anything is published, the fetched and cleaned data are validated: required columns and types, timestamps within the deployment period, no duplicate readings, and nothing lost compared with the last published data: every published (site, time) reading is still present, no value that was present has turned into NA beyond a small tolerance, and no latest-reading date is older. A failed check counts as a failed run (R29).
35. Validated raw and cleaned files are kept as backups in three layers, and a documented manual step restores from any of them (concern 8): `data-previous` (the last validated set), weekly dated snapshots (the last 8 kept, older ones pruned, touching only tags with the `data-snapshot-` prefix), and a monthly archive in a separate `data-archive` release that is never pruned.
36. Workflow actions are pinned by commit SHA, each job has the minimum permissions it needs, and Dependabot proposes updates to the pinned actions.
37. Secret scanning (gitleaks) runs as a pre-commit hook and in CI.
38. The pipeline logs with `logger`, puts timeouts on fetches, and exits non-zero on failure.
39. The page serves its libraries from its own site (no CDN), and sets a Content Security Policy through a meta tag if GitHub Pages' lack of response headers allows it effectively.
40. Changes reach `main` through pull requests, and a pull request check runs the tests: the cleaned-dataset match (R26), the extract writer, and the moved rhydrovu functions.
41. The functions moved into rhydrovu have roxygen documentation with units, signal errors with `cli::cli_abort()`, validate their inputs, have matching testthat files, and are recorded in NEWS.md.
42. Each run appends one line (time in PT, run ID, OK or FAIL, latest reading date per source, row counts, snapshot written if any, and any notes about data that was unavailable) to `log.txt` on an orphan `logs` branch, and commits it. This keeps a run history beyond the 90-day Actions log retention. It is not a guard against GitHub disabling the schedule (see Out of scope).

## Design

### Overview
```
HydroVu API ─┐                     ┌─> cleaned dataset + raw files (release assets) ─> Shiny app (reads, no cleaning)
USGS API ────┼─> cron workflow  ───┤
NLDAS ───────┘   fetch → clean     └─> public extracts (JSON) ─> static page (GitHub Pages) ─> Wix iframe
```

### Pipeline
- **One workflow, one writer.** A single workflow replaces the HydroVu, USGS and NLDAS workflows. It runs the three fetches, build, and deploy in order and publishes once, which removes today's three-writer race, the rebase-retry loops, and the duplicated PT-hour gating. The page doesn't use precipitation, but the Shiny app does, and the pipeline serves both, so NLDAS is part of it. NLDAS runs as its own job (its secrets live in a separate environment) that hands its file to the one job that publishes. Manual runs go through the same workflow and concurrency group (R23). The fetches degrade instead of failing (R29, R30).
- **Storage: GitHub release assets instead of the `data` branch.** The raw files (HydroVu, lake level, precipitation) and the cleaned dataset are kept as overwritten assets of one release (for example `data-latest`). Shiny, the build step, and local work read stable `releases/download/...` URLs.
  - *Why:* in 11 months the `data` branch has collected 1,141 commits and about 1.9 GB, because compressed RDS files don't delta-compress, so every daily commit adds a near-full copy (about 11 MB today). Every default clone downloads all of it. Release assets are free, public, add no history (R32), and need no new credentials.
  - *Losing history is acceptable, with a safety net:* HydroVu and USGS remain the sources of truth, and the raw files can be rebuilt with a full fetch. A bad but successful run is the larger risk, which R34 and R35 address (concern 8).
  - *Rejected:*
    - Force-pushing a one-commit branch: it rewrites a shared branch daily.
    - Git LFS: the free bandwidth of about 1 GB a month would be used up by Shiny downloads.
    - Actions artifacts: they expire.
    - The Pages site: each run would republish the whole site, tying the data's availability to the page deploy and growing the Pages artifact by about 25 MB. (Release assets in a public repository are just as public, so this isn't about privacy; see Assumptions.)
    - S3: new credentials and cost.
- **Fetch.** Piezometers are fetched on every run (concern 3). All KuhlaʼNapo piezometers are manually downloaded trolls with no telemetry, so on most runs their fetch returns nothing. New field downloads appear in both views at the next run.
- **Build.** Runs the cleaning logic with and without smoothing and publishes one cleaned dataset holding both variants as columns, plus the page's extracts. Measured on the 2026-10-14 data (1.37 M raw rows):
  - Shiny's startup work today is about 7 s to read the raw file plus about 14 s to clean.
  - The cleaned dataset is about 317 k rows, 12.9 MB, and reads in 0.4 s.
  - In CI the build adds well under a minute.
- **Shiny app.** Its data layer shrinks to downloading and caching one file. The pivoted data it hands to the UI keeps the same structure, so the UI doesn't change. Cold start and memory use both drop.
- **Public extracts.** One file per plot, holding the full cleaned record at display resolution so every window preset (R13) works without another request: streamgages at the gages' own 15-minute step, from the start of the display period; groundwater (smoothed) at the piezometers' own 15-minute step, snapped to the nearest step. Gaps are kept as breaks. The default window (R11, R12) is computed by the page from the data's own end date. The exact split is a plan detail. A metadata file carries labels, colors, coordinates, "data through" dates, and window bounds. Measured: about 310 KB gzipped for the full record at 10 months (see plan.md, Risks). It grows with the record, so the size check under R17 matters.
- **Map layers.** The GeoJSON layers come from the existing map app ([FlowWest/kuulanapo-restoration-map](https://github.com/FlowWest/kuulanapo-restoration-map)) and move into this repository as the map's single source:
  - the project boundary;
  - the stream lines, which show the mainstem, West Branch, Secondary Channel and canal, so the bifurcation behind the streamgage takeaway is visible;
  - the surveyed piezometer locations;
  - the approximate streamgage locations.
- **Local work.** The report and the app's local mode get their data by downloading the release assets, not from a checkout of the `data` branch.

### Public page
- Static HTML, CSS, and JavaScript, with Leaflet for the map and a small charting library (for example uPlot, about 50 KB) instead of Plotly.js (about 3.5 MB). *Reason:* R17.
- No JS build toolchain. The existing map app (React, react-leaflet, Tailwind, Vite) contributes its data and styling: the GeoJSON layers, the Esri World Light Gray Canvas basemap, the cased blue stream lines, and the piezometer colors (already the same as `global.R`). All of that works in plain Leaflet, and leaving out Node keeps CI R-only. Its default blue gage pins are replaced by the standard gage colors.
- Pages and layouts: `index.html`, `stage.html` and `piezo.html` share one `app.js`, `style.css`, `vendor/` and `geo/`. Each HTML file only declares which panels it has (map layers, plots), so there is no URL parsing and a layout is a different file. The file names are part of the contract with the embed, so they are not renamed once embedded. *Reason for separate files over a `?view=` parameter:* each page's heights, markup and tests stay plain, and a Wix embed URL needs no query string.
  - **Combined (`index.html`):** one shared map (square) with both plots, each with its caption and "data through" line, plus the full-dashboard link. Wide: the map on the left and the plots stacked on the right; narrow: one column.
  - **Stage and piezometer pages (`stage.html`, `piezo.html`):** a first row with the controls on the left (window presets, "data through", the dashboard link) and the key map (square) on the right, and the plot full width in a second row. On a narrow screen the controls stack above the map. Each map carries only its page's locations, plus the boundary and the stream channels.
  - The Wix embed code sizes the iframe to 100% of the embed box, and the page's own CSS adapts to width. Height is fixed in the Wix editor and can't be changed from inside Wix's sandboxed embed, so each page is designed to its chosen desktop and mobile heights (concern 1).
- Linking: one shared "highlighted location" state drives marker and line styling. The plots don't share an x-axis, because their windows differ.
- Labels: each line is labeled with its short code at its last point, nudged apart where labels would overlap. *Reason:* the codes are short so they can be labeled directly, which keeps the standard colors usable even where some are hard to tell apart.
- Captions describe the general pattern in fixed, hand-written text. They aren't sentences generated from current data, so they stay accurate in any season and don't depend on how recent the data is. Whether to fill a few current numbers into the text is an open question.

### Hosting
- After go-live there are two public views of the same cleaned data:
  - **Lightweight:** `https://flowwest.github.io/kuhlanapo-gage-dashboard/` (GitHub Pages), embedded on the Wix page in place of the three current iframes (`index.html` alone, or `stage.html` and `piezo.html`).
  - **Full-featured:** `https://flowwest.shinyapps.io/kuhlanapo-gage-dashboard/`, unchanged in function.
- The Pages URL follows the repository name. GitHub doesn't redirect Pages URLs after a rename, so renaming the repository would break the embed.
- **Single repository.** The page source lives in kuhlanapo-gage-dashboard with the pipeline and the Shiny app, and is kept out of the Shiny bundle by listing its directory in `.rscignore`, as `scripts` and `.github` already are. That needs confirming with a test deploy to a dev app, per the standing rule to ask before touching prod. Extracts are generated into each Pages deployment and never committed. *Reasons:*
  - The R code that writes the extract format and the JS that reads it change in one pull request.
  - The scheduled job builds and deploys with no cross-repo trigger or token.
  - The page can't fetch release assets at view time. As verified on 2026-12-10, release downloads send no `Access-Control-Allow-Origin` header, so browsers block them. R isn't affected by CORS.
- Pages sends `Cache-Control: max-age=600`, so a deploy reaches visitors within about 10 minutes. The repository is public, and Pages isn't enabled yet.
- *Not chosen:*
  - A separate repository. Worth revisiting only if the page gains its own toolchain or maintainers.
  - A Wix custom element. It needs a Premium plan and a connected domain, for little gain over an iframe.

### Code placement
| Where | What |
|---|---|
| rhydrovu (additive only) | The troll QA functions (`submerged_depth_ft()`, `wet_state()`, `clean_piezo_depth()`, `remove_diurnal()`). An incremental file-sync helper for the load, compute-windows, fetch, append, and save pattern duplicated today in this repo and butte-creek-gage-dashboard. String-factoring storage helpers. A warning for unknown `parameter_id`s. |
| This repository, shared by both views | Site and sensor metadata, survey values, colors, map layers, the KuhlaʼNapo cleaning pipeline (`build_df_pivot()`), and the scheduled build. |
| Public page only | Downsampling for display, window presets, page code, captions (text drafted in plan.md for Land Trust review). |
| Shiny app only | Its existing UI and the simplified data loader. |

The troll QA functions move because they apply to In-Situ trolls in general. Their KuhlaʼNapo-tuned defaults (wet/dry thresholds, jump threshold, plateau step, 18 ft ceiling) become documented arguments, and the KuhlaʼNapo pipeline passes its values explicitly so other projects don't inherit them by accident. rhydrovu gets tests that reproduce the current KuhlaʼNapo output, and adds `data.table` as a dependency. Since cleaning runs only in CI, the deployed Shiny app doesn't need rhydrovu. The functions that are specific to this project stay here for now (`build_df_pivot()`); moving more of them into rhydrovu is a later option if Butte Creek turns out to share them. The parts of rhydrovu most exposed to this refactor are the fetch, compute-windows, and append helpers (if the file-sync helper replaces their use here) and the package's dependencies (`data.table` is new). Since all changes are additive and existing function signatures don't change, the other projects shouldn't notice, and the existing helpers get tests before anything is refactored.

### Transition
The old and new pipelines run in parallel until the Shiny app has switched to release assets and the cleaned-dataset match (R26) is confirmed, so the deployed app never loses its data source. The Land Trust reviews a preview of the page before the Wix embed is swapped (see Open questions). The `data` branch is retired last (concern 4).

## Policy conformance
- **FlowWest draft standards** (https://github.com/FlowWest/flowwest-standards; advisory, since they are drafts): reviewed against `stack-r`, `security-baseline`, and `devops-baseline`. The TypeScript skill isn't applied because the TypeScript map app is being retired, and the page is plain JavaScript with no build step.
- **Project symbology standard (intent constraint):** colors, site labels, units, the Rumsey secondary axis, and the lake band come from `global.R` and the Shiny app (R9). Because some standard colors are hard to tell apart, every line and marker carries its short code (R16).
- **Security (SEC-A03, A04, A08, A10; R-19):** HydroVu and USGS credentials stay in GitHub Actions secrets and are never deployed with the Shiny app. The page is static and holds only data already public through the Shiny app (R21). Pinned actions with minimal permissions and Dependabot (R36), secret scanning (R37), local libraries and a meta CSP where possible (R39), and fail-closed validation (R29, R34) cover the supply-chain, integrity, and error-handling categories. Injection, access control, and authentication don't apply to a static page with no input or login. Mapping SEC rules to R is partial, as the standard itself says.
- **R standards (R-01, R-08, R-12, R-13, R-14, R-21, R-23):** adopted incrementally for new and changed code: tests, pull request checks, `logger`, specific error handling, and validation on read (R34, R38, R40, R41). Adopting the rest across the repo (`renv.lock`, `.lintr`, `air.toml`) is concern 9. The cleaning results must not change (R26), and refactoring is kept separate from result-changing work. Adding `data.table` is justified by speed: the rolling mean runs over about 317 k rows, which is slow in base R.
- **DevOps (DO-04, DO-05, DO-10, adapted from AWS/Azure to GitHub and shinyapps.io):** deploys of the Shiny app and deleting the `data` branch each need explicit approval and stay manual (Out of scope). Rollback is concern 8.
- **Data visualization practice:** the session's dataviz guidance was applied for legibility: direct labels, map–plot linking, and gaps shown as gaps.

## Flagged concerns
1. **Fixed embed height.** The page can adapt to the Wix box's width, but the box height is set in the Wix editor (separately for desktop and mobile), and nothing inside the embed can change it. It's also unconfirmed whether the Land Trust's editor (classic Wix or Wix Studio) allows a percentage-width box. *Owner:* FlowWest and the Land Trust's page editor. *Options:* agreed fixed heights (assumed), or the custom element if the Land Trust already meets its requirements. *Resolved (2026-12-16):* fixed heights are fine, since the page is closer to an interactive figure than a full app. Agreeing the desktop and mobile heights with the Land Trust's page editor is still a task before go-live.
2. **Wet/dry window rule.** The thresholds in R11 and R12 (30 days, depth > 0, 12 months) are proposals. *Owner:* product owner. *Resolved (2026-12-16):* keep as proposed.
3. **Piezometer fetches on every run.** `UPDATE_PIEZOMETERS` is currently `FALSE`. Butte Creek also fetches its manual trolls by hand, but partly because it then refits its groundwater models, and KuhlaʼNapo has none. The remaining risk is run time if the rhydrovu `startTime` fix doesn't hold for PZ-B3 and PZ-C3, so a full run should be timed before the transition. *Owner:* FlowWest (Skyler). *Options:* fetch daily (recommended), or fetch piezometers only on manual runs (R23). *Resolved (2026-12-16):* fetch daily; time a full daily run before the transition.
4. **Retiring the `data` branch.** Deleting the branch stops new clones from downloading its 1.9 GB, but it can't be undone. GitHub may keep the objects until its own cleanup runs, and existing clones keep their copies. *Owner:* FlowWest. *Options:* delete the branch after the transition (recommended), or freeze it as an archive. A third option, suggested in review: rename this repository to `kuhlanapo-gage-dashboard-old`, then create a new `kuhlanapo-gage-dashboard` from main. The Pages URL keeps its current address (`flowwest.github.io/kuhlanapo-gage-dashboard/`), and the old repository and its `data` branch stay intact as the archive, so nothing running today is disrupted during the transition. The costs: the new repository needs the workflows, secrets, and Pages setting recreated; the deployed Shiny app reads its data from raw URLs under the current repository name, so it must be redeployed pointing at the new release assets before the new repository takes the name (GitHub redirects the old name only until another repository reuses it); and existing links and clones of the old name stop redirecting at that point. Open issues and pull requests stay with the old repository. *Resolved (2026-12-16):* delete the branch after the transition, as the last step, with explicit approval at that point.
5. **Retiring the existing map app.** After go-live, `kuulanapo-restoration-map.vercel.app` is no longer embedded. *Owner:* product owner. *Options:* take it down, or leave it up. *Resolved (2026-12-16):* take it down after go-live.
6. **Cleaning changes take effect at the next run.** Changes to cleaning code or survey values reach the Shiny app after the next scheduled or manual run, not on app restart, and the app depends on the build succeeding. *Owner:* FlowWest engineering. Probably acceptable, with the manual run (R23) documented. *Resolved (2026-12-16):* accepted.
7. **Time window presets go beyond the intent.** intent.md puts plot options beyond each plot's default view out of scope. Review of this spec found that a visitor can't look back at a different season without some control, so R13 adds a set of window presets. *Owner:* product owner. *Options:* keep the presets (recommended, small cost), or drop them and keep the default view only, which would also simplify the extracts. *Resolved (2026-12-16):* keep the presets.
8. **Overwritten release assets can publish a bad dataset with no way back.** Each run replaces the data assets, so one successful run with bad output (an API returning partial data, a cleaning bug) would replace the good files in the Shiny app and the page. R29 only covers failed runs. *Owner:* FlowWest engineering. *Options:* (a) validate first, then publish. The build writes to a staging release, runs the R34 checks, and only then promotes the files to `data-latest`, first moving the old ones to `data-previous` (recommended: about 25 MB extra, and restoring is a copy); (b) also keep dated copies for a few weeks, which allows a longer look-back but takes more upkeep; (c) accept the risk and rely on a full re-fetch, as today's design assumes. Whether a re-fetch alone would recover the data is unchecked, since the manually downloaded trolls may not be recoverable from HydroVu. *Resolved (2026-12-16):* three retention layers, written into R35. `data-previous` covers a bad run noticed quickly; 8 weekly snapshots cover one noticed later (piezometer data changes only at field downloads, so problems can go unseen for a week or more); a monthly archive, kept indefinitely, covers slow drift and gives an auditable record. About 25 MB per snapshot, with no total size limit on release assets.
9. **Scope of R standards adoption.** The repo has no `renv.lock`, `tests/`, `.lintr`, `air.toml`, or pull request CI. The standard allows adopting these in order rather than all at once. *Owner:* FlowWest engineering (Skyler). *Options:* adopt only what this change touches (tests and PR checks for new code, R40; recommended), or also add `renv`, lintr, and Air for the whole repo now, which is a bigger and separate change. *Resolved (2026-12-16):* adopt only what this change touches.

## Assumptions
- The data files are acceptable as public downloads (confirmed by the product owner). Making the repository private later wouldn't be a simple switch: the Shiny app would need an access token to read release assets, and GitHub Pages from a private repository needs a paid plan and is still public by default.
- Page libraries are vendored in the repository rather than loaded from a CDN.
- The two current Shiny embeds are the `mode=stage` (depth) and `mode=piezo` (GW Elevation) views.
- The page shows groundwater elevation, not depth to groundwater, because the takeaway compares groundwater with lake level.
- Temperature, precipitation, depth to groundwater, and water surface elevation aren't shown.
- The USGS lake gage is off the preserve and isn't on the map. The lake band is labeled as Clear Lake at Lakeport.
- GitHub Pages under FlowWest's organization is an acceptable host for the Land Trust, with no custom domain.
- Full 15-minute resolution for groundwater is worth its weight for now (the owner's call, 2026-12-28); if the extracts get too heavy, hourly means for older data are the first thing to try (see plan.md, Risks).
- R17's targets (2 s, 1 MB) stand in for the intent's "without waiting".
- The 14-day staleness threshold in R7 suits the irregular field-download history.
- FlowWest writes the captions and the Land Trust reviews them.
- No formal accessibility standard applies. The baseline is direct labels, readable text sizes, a page title, and a text alternative for the plots.
- The map app's streamgage coordinates (marked approximate) are good enough unless surveyed coordinates exist.
- The Esri basemap's terms allow this use (a public nonprofit page with attribution and no ArcGIS account). To be confirmed.
- rhydrovu changes can all be additive, so no other projects need evaluating.

## Open questions
- **Does the Land Trust need to formally sign off before go-live?** Carried forward. FlowWest (product owner) to ask the Land Trust. The proposed default is a preview link plus the caption text. *Resolved (2026-12-16):* use that default; no formal approval step.
- **Is there a go-live date?** Carried forward. Product owner, with the Land Trust. *Resolved (2026-12-16):* no fixed date.
- **Should captions include current numbers?** Hand-written captions can't go wrong as the data changes, but they never cite current values. The alternative is fixed sentences with a few numbers computed at build time (for example "Over the past year, groundwater at the wells ranged from X to Y ft"). That is more current, but it's more work and gives the Land Trust less control over the wording. Product owner, with the Land Trust. *Resolved (2026-12-16):* fixed hand-written captions.

## Out of scope
- Moving the Shiny app's shinyapps.io deploy into CI. It stays manual, with approval each time.
- Applying the TypeScript standard (the TypeScript map app is being retired).
- Plot options beyond the window presets (R13): custom date pickers, metric switches, toggles.
- Variables the plots don't use: temperature, precipitation, depth to groundwater, water surface elevation.
- For now: the groundwater contour map and the transect cross-section figures.
- Changes to the Shiny app's front end.
- Changes to the NLDAS data itself (sites, variable, grid): only where it is fetched and published changes. CNRFC rainfall via Mesonet as an alternative source is a possible later addition (see plan.md).
- A custom domain and analytics.
- Taking down the existing map app (a decision, concern 5, not part of this work).
- Preventing GitHub from automatically disabling the scheduled workflow after 60 days without repository activity. This is a known issue, not addressed here: GitHub's docs don't say whether commits made with the workflow's own token count as activity, and no keep-alive was adopted. If it happens, a commit that changes the workflow's `cron` line reactivates it. Noted in the plan's Risks.
