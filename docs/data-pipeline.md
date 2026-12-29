# Data pipeline: where the data lives and how to restore it

This covers the published data files. The proposal behind it is in
`proposals/lightweight-public-data-view/`. Parts marked *(T11)* or *(T12)* are added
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

`scripts/publish_data.sh publish --dir DIR` (run by the scheduled workflow, *(T12)*):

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
simply gets the file on the next try *(T11, T20)*.

The script prints `PUBLISH_RESULT promoted=... snapshot=... archive=...`, which the workflow
writes to the run log *(T12)*. Its tests run against scratch releases named
`zz-t10-<id>-*` and delete them afterwards:

```sh
PUBLISH_TEST_SCRATCH=1 Rscript -e 'testthat::test_file("tests/testthat/test-publish.R")'
```

They need `gh` with write access, so CI skips them.

## Run a publish by hand

The normal way is the scheduled workflow's manual run (**Actions → Run workflow**) *(T12)*; no
data is published from a local machine. For an emergency, the script can be run with a
maintainer's `gh` login, from a clean directory holding exactly the files to publish:

```sh
scripts/publish_data.sh publish --dir path/to/files
```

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
fetch if every backup is bad. *(T11 adds the full-refresh option to the fetch scripts and
documents it here.)*

## Seeding `data-latest` (one time)

Before the first workflow run, `data-latest` is created once from the files on the `data`
branch. This is done by the repository owner, or with the owner's approval, and is not part
of the publish script's tests.
