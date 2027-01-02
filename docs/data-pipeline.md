# Data pipeline: where the data lives and how to restore it

This covers the published data files. The proposal behind it is in
`proposals/lightweight-public-data-view/`. Parts marked *(T20)* or later are added
by later tickets; this page is kept in step as they land.

## Where the data is

The data files are assets of GitHub releases in this repository. Nothing is committed to
git, so the repository history does not grow (R32).

| Release (tag) | What it holds | Changes |
| --- | --- | --- |
| `data-latest` | The current data set: the raw files and the cleaned dataset. The Shiny app, the build and local work read `https://github.com/FlowWest/kuhlanapo-gage-dashboard/releases/download/data-latest/<file>`. | Every successful run |
| `data-previous` | The set that was in `data-latest` before the last publish (the last validated set). | Every successful run |
| `data-snapshot-<YYYY-MM-DD>` | A dated copy of the whole of `data-latest` (including the precipitation file), written when the newest snapshot is a week old. The newest 8 are kept; older ones are deleted. | Weekly |
| `data-archive` | One copy of each file in `data-latest` per month, named `<file>-<YYYY-MM>.<ext>` (for example `gage_data-2026-03.rds`). **Never pruned or deleted from.** | Monthly |
| `data-staging` | The candidate set of the latest run, uploaded and checked before anything is promoted. Safe to ignore. | Every run |

The files are `gage_data.rds` (HydroVu), `usgs_lake_level_11450000.rds`, `precip_ts.rds`
(NLDAS rainfall) and `gage_cleaned.rds` (the cleaned dataset). The publish script never
changes or deletes assets it was not given. Backups are taken of the whole release, so
`data-previous`, the snapshots and the archive include all four and a restore is consistent.

## How a publish works

`scripts/publish_data.sh publish --dir DIR` (run by the scheduled workflow):

1. runs the caller's check, if given; a failed check stops here and nothing on GitHub changes;
2. uploads the files to `data-staging` and verifies size and SHA-256;
3. copies the current `data-latest` files to `data-previous`;
4. replaces the files in `data-latest` one by one and verifies them; if anything fails, the
   old files are put back and the script exits 2;
5. downloads the whole of `data-latest`, writes the weekly snapshot from it, prunes to 8, and adds this month's archive copies.
   If one of these fails the data is already live, and the script exits 3.

Pruning only ever deletes releases whose tag is exactly `data-snapshot-<YYYY-MM-DD>`; the
script refuses to delete any other release. Replacing an asset takes a moment in which a
reader could get a 404 for that file. The scripts and the app that read `data-latest` retry
a failed download a few times, a few seconds apart, so a reader that hits that moment
simply gets the file on the next try (the fetch scripts and the Shiny app both do).

### How the Shiny app reads it

The app (`pipeline/load_cleaned.R`) downloads `gage_cleaned.rds` and `precip_ts.rds` from
`data-latest` into `.cache/data/`. A copy older than 2 hours (`APP_CACHE_TTL_S`) is
downloaded again when a session starts, so a new run's data reaches the app within about 2
hours of publishing (the runs are 8 hours apart). A failed download is retried four times
(waiting 5, 10 and 15 seconds); if the refresh still fails the older copy is served, and
only a first start with no copy at all fails. The precipitation file is optional: without
it the rainfall layer is skipped. The app shows nothing before the display start,
2025-12-05 08:00 Pacific, the same start the static page uses.

The script prints `PUBLISH_RESULT promoted=... snapshot=... archive=...`, which the workflow
writes to the run log. Its tests run against scratch releases named
`zz-t10-<id>-*` and delete them afterwards:

```sh
PUBLISH_TEST_SCRATCH=1 Rscript -e 'testthat::test_file("tests/testthat/test-publish.R")'
```

They need `gh` with write access, so CI skips them.

## Run a publish by hand

The normal way is the scheduled workflow's manual run (**Actions → Run workflow**, see below); no
data is published from a local machine. For an emergency, the script can be run with a
maintainer's `gh` login, from a clean directory holding exactly the files to publish:

```sh
scripts/publish_data.sh publish --dir path/to/files
```

## The scheduled workflow

`.github/workflows/update-data.yml` ("Update data") runs three times a day, at 00:10, 08:10
and 16:10 Pacific time, ten minutes after the vulinks upload to HydroVu. It is the only
writer of the data files. In order:

1. `gate`: GitHub cron is in UTC, so each time has a PST and a PDT entry (six crons). The run
   goes ahead only if it is 00, 08 or 16 o'clock in Pacific time; the other entry of the pair
   skips. A manual run always goes ahead.
2. Job `precip` (its own job because the Earthdata secrets are in the `earthdata`
   environment): `scripts/fetch_data_earthdata.R` extends `precip_ts.rds` and hands it to the
   next job as an artifact.
3. Job `update`: `scripts/fetch_data_hydrovu.R` and `scripts/fetch_data_usgs.R` extend the
   stored files from the `data-latest` release (retrying a 404) and leave them in `publish/`;
   the precipitation file is added from the artifact.
4. `scripts/build_data.R` checks the fetched data (raw, precipitation), cleans it into
   `gage_cleaned.rds`, and checks that, each against what is currently published (nothing may
   go missing).
5. `scripts/publish_data.sh` publishes (staging, promotion, backups) as above.
6. `scripts/check_freshness.R` fails the run if a source is too far behind (below).
7. Whatever happened, `scripts/append_log.sh` adds a line to `log.txt` on the `logs` branch.

### Unavailable data does not fail a run

New data being unavailable is not an error. If HydroVu cannot fetch some locations, or is
down, if USGS does not answer, or if NLDAS has not posted the newest hours (it posts about
five days late), that source keeps its stored data, the problem is logged and added to the run's
notes, and the other sources still publish whatever new data they have. Locations that failed
are tried again from their own newest stored reading on the next run, so nothing is lost.

What does fail a run: a missing credential, no stored file to extend, a failed check on the
data (columns, duplicates, readings that went missing, bad values), a failed publish, and a
source that has fallen too far behind. The limits are in `pipeline/freshness.R`:

| Source | Fails the run when its newest reading is older than |
| --- | --- |
| HydroVu (gages; the piezometers are pulled by hand) | 24 hours |
| USGS lake level | 24 hours |
| NLDAS rainfall | 10 days |

The age is the time of the newest reading, never its value. A dry stream (depth and pressure
at zero, loggers still reporting) and a week without rain (NLDAS hours with zero rainfall) are
current data, not stale data. Only readings that stop arriving make a source stale.

The data is published first, then the run is failed, so a stalled source shows up as a red
run (and GitHub's standard failed-workflow email, to whoever last edited the workflow's `cron`
lines, if they have Actions notifications on) without holding back the good data.
Any other failed step skips the steps after it, so nothing is published and the files in
`data-latest` stay as they were.

### Run it by hand

**Actions → Update data → Run workflow** (or `gh workflow run update-data.yml --ref <branch>`).
Inputs:

- `release_prefix`: `data` for the real data. Any other value (letters, digits, `-`, `_`)
  makes the run read and write `<prefix>-latest`, `<prefix>-previous`, ... instead, which
  is how to try a run without touching the real releases. Such a run is not logged.
- `first_run`: skip the comparison with the previous cleaned file. Only for the one run
  that creates `gage_cleaned.rds`, because `data-latest` does not have it until then.

To force a failed run (to see the failure notification, or to check that a failure leaves the
data alone), give `release_prefix` a name with no releases, such as `nonexistent`. The fetch
cannot download its stored file, retries for about 30 seconds, and exits 1 (the `precip` and
`update` jobs both fail) before anything is built or published.

### The run log

`log.txt` on the orphan `logs` branch has one line per run, newest last:

```
2026-12-29 08:14 PST | run 123456 | OK | hydrovu 2026-12-29 08:00 | usgs 2026-12-29 07:45 | nldas 2026-12-24 04:00 | rows raw 1870000, usgs 40123, precip 18696, cleaned 316930 | snapshot 2026-12-29 | notes hydrovu: 2 of 17 locations failed (2025PZB03, 2025PZC03)
```

Time in Pacific time, run ID (the run's URL is `/actions/runs/<id>`), `OK` or `FAIL`, the
newest reading per source (HydroVu: the newest gage reading), row counts, and the weekly
snapshot date if this run wrote one (`snapshot none` otherwise). `notes` appears only when
something was unavailable but did not fail the run. A failed run has dashes for whatever it did
not get to. The branch is created by the first run. It is history only; nothing reads it back.

### If the schedule stops

GitHub switches off scheduled workflows in a public repository after 60 days with no
repository activity, and a stopped schedule sends no failure email. The page's "Data
through" date shows a stall. To reactivate, commit a change to one of the workflow's `cron`
lines (for example, edit the comment beside it) and merge it.

### Before the schedule goes live

A scheduled run fails (and emails) if `data-latest` does not exist or lacks the raw files,
so seed it first (below) and run once by hand with `first_run` ticked. The workflow's
schedule only takes effect once the file is on `main`.

## Restore

Always keep a copy of what is live first, in case it is wanted for diagnosis:

```sh
gh release download data-latest -R FlowWest/kuhlanapo-gage-dashboard -D bad-set/
```

Restoring publishes the old files as the new `data-latest`, so the bad set moves to
`data-previous`. Use `--no-backups`, so that restored files are not written to a snapshot or
the archive as if they were new.

**From `data-previous`** (the last validated set; the usual choice after a bad run):

```sh
gh release download data-previous -R FlowWest/kuhlanapo-gage-dashboard -D restore/
scripts/publish_data.sh publish --dir restore/ --no-backups
```

**From a weekly snapshot** (up to 8 weeks back):

```sh
gh release list -R FlowWest/kuhlanapo-gage-dashboard | grep data-snapshot
gh release download data-snapshot-2026-03-02 -R FlowWest/kuhlanapo-gage-dashboard -D restore/
scripts/publish_data.sh publish --dir restore/ --no-backups
```

**From the monthly archive** (any month since publishing began). The files carry the month in
their names, so download the ones wanted and give them back their plain names:

```sh
gh release download data-archive -R FlowWest/kuhlanapo-gage-dashboard -D restore/ \
  --pattern '*-2026-03.rds'
cd restore && for f in *-2026-03.rds; do mv "$f" "${f%-2026-03.rds}.rds"; done && cd ..
scripts/publish_data.sh publish --dir restore/ --no-backups
```

After a restore, the next scheduled run fetches whatever HydroVu and USGS have since the
restored files end (the overlap window), so the raw files catch up by themselves.
A cleaned dataset restored from an older run is rebuilt from the raw files on the next run.

## Re-fetch from the sources

HydroVu and USGS stay the sources of truth, but a re-fetch alone does not bring the history
back: the manually downloaded piezometer pulls are not refetched by the scheduled run, and
the fetch scripts' `FETCH_FRESH=true` (local use only) starts from just the last 14 days.
Restore from a backup first (see Restore); the next run catches up from the sources.

## Seeding `data-latest` (one time)

Before the first workflow run, `data-latest` is created once from the three raw files on the
`data` branch: `gage_data.rds`, `usgs_lake_level_11450000.rds` and `precip_ts.rds`. The cleaned
file does not exist yet; the first run creates it (`first_run`). This is done by the
repository owner, or with the owner's approval, and is not part of the publish script's tests.

## The public page (GitHub Pages)

After every run of `update-data.yml`, two more jobs publish the static page (`site/`):

1. **`site`** builds the folder: `scripts/build_site.R` downloads `gage_cleaned.rds` from the `data-latest` release (or the run's prefix), `pipeline/site_build.R` copies the page files and writes the extracts into `_site/data/`, and the folder is uploaded as the Pages artifact. It has no secrets and no write access. The extracts are generated on every run and never committed (`site/data/` and `_site/` are git-ignored). It runs even when the update job ends red for a stale source (the good data is already published, and each plot says how old its data is), and not when the gate skipped the run.
2. **`pages`** deploys the artifact in the `github-pages` environment. It is the only job with `pages: write` and `id-token: write`, it runs no repository code, and a run with a scratch `release_prefix` never goes public.

If the build fails, nothing is deployed and the page already live stays as it is; read the `site` job's log. The page is at `https://flowwest.github.io/kuhlanapo-gage-dashboard/` (`index.html`, `stage.html`, `piezo.html`). Deploys only happen from the default branch, so the workflow has to be on `main` for the page to update.

To try the build locally: `SITE_OUT_DIR=_site Rscript scripts/build_site.R` (downloads the real `data-latest`; set `CLEANED_PATH` to use a local file). `Rscript scripts/preview_site.R` builds and serves `site/` with the extracts instead.
