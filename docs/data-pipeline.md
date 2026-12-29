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

The NLDAS precipitation file lives in `data-latest` too but belongs to its own workflow.
The publish script never changes or deletes assets it was not given. Backups are taken of
the whole release, so `data-previous`, the snapshots and the archive all include it and a
restore is consistent.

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
simply gets the file on the next try (the fetch scripts do; the Shiny app will in T20).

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
writer of the data files except the NLDAS workflow. In order:

1. `gate`: GitHub cron is in UTC, so each time has a PST and a PDT entry (six crons). The run
   goes ahead only if it is 00, 08 or 16 o'clock in Pacific time; the other entry of the pair
   skips. A manual run always goes ahead.
2. `scripts/fetch_data_hydrovu.R` and `scripts/fetch_data_usgs.R` extend the stored files
   from the `data-latest` release (retrying a 404) and leave them in `publish/`.
3. `scripts/build_data.R` checks the fetched data, cleans it into `gage_cleaned.rds`, and
   checks that, each against what is currently published (nothing may go missing).
4. `scripts/publish_data.sh` publishes (staging, promotion, backups) as above.
5. Whatever happened, `scripts/append_log.sh` adds a line to `log.txt` on the `logs` branch.

Each step fails the run on any error and a failed step skips the ones after it, so a bad
fetch or a failed check publishes nothing and the files in `data-latest` stay as they were.
GitHub then sends its standard failed-workflow email to whoever last edited the workflow's
`cron` lines (if they have Actions notifications on).

### Run it by hand

**Actions → Update data → Run workflow** (or `gh workflow run update-data.yml --ref <branch>`).
Inputs:

- `release_prefix`: `data` for the real data. Any other value (letters, digits, `-`, `_`)
  makes the run read and write `<prefix>-latest`, `<prefix>-previous`, ... instead, which
  is how to try a run without touching the real releases. Such a run is not logged.
- `fresh`: ignore the stored files and start from the sources (HydroVu: the last 14 days).
  The piezometers have no readings in that window (they are pulled by hand), HydroVu answers
  404 for them, and the run fails at the fetch step. That makes it a safe way to force a failed
  run; it cannot be used to rebuild the data.
- `first_run`: skip the comparison with the previous cleaned file. Only for the one run
  that creates `gage_cleaned.rds`, because `data-latest` does not have it until then.

### The run log

`log.txt` on the orphan `logs` branch has one line per run, newest last:

```
2026-12-29 08:14 PST | run 123456 | OK | hydrovu 2026-12-29 08:00 | usgs 2026-12-29 07:45 | rows raw 1870000, usgs 40123, cleaned 316930 | snapshot 2026-12-29
```

Time in Pacific time, run ID (the run's URL is `/actions/runs/<id>`), `OK` or `FAIL`, the
newest reading per source, row counts, and the weekly snapshot date if this run wrote one
(`snapshot none` otherwise). A failed run has dashes for whatever it did not get to. The
branch is created by the first run. It is history only; nothing reads it back.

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

HydroVu and USGS stay the sources of truth, so the raw files can be rebuilt with a full
fetch if every backup is bad. The fetch scripts start from the sources with `FETCH_FRESH=true`,
but that fetches only the last 14 days of HydroVu readings. It does not bring back older
history (including the manually downloaded piezometer pulls), so restore from a backup first.

## Seeding `data-latest` (one time)

Before the first workflow run, `data-latest` is created once from the files on the `data`
branch. This is done by the repository owner, or with the owner's approval, and is not part
of the publish script's tests.
