# scripts/publish_data.sh against a scratch GitHub release (R29, R32, R35).
#
# These tests talk to GitHub: they create releases named zz-t10-<id>-* in this
# repository and delete every one of them afterwards. They never touch the real
# data-* tags (the script takes the tag prefix from TAG_PREFIX). They need the gh
# CLI with write access, so they only run when asked:
#
#   PUBLISH_TEST_SCRATCH=1 Rscript -e 'testthat::test_file("tests/testthat/test-publish.R")'
#
# CI skips them (its token is read-only on purpose, R36).

skip_if_not(identical(Sys.getenv("PUBLISH_TEST_SCRATCH"), "1"),
            "set PUBLISH_TEST_SCRATCH=1 to run against a scratch GitHub release")
if (!nzchar(Sys.which("gh")) && dir.exists("C:/Program Files/GitHub CLI")) {
  Sys.setenv(PATH = paste("C:/Program Files/GitHub CLI", Sys.getenv("PATH"), sep = .Platform$path.sep))
}
skip_if_not(nzchar(Sys.which("gh")) && nzchar(Sys.which("bash")), "needs gh and bash")

REPO   <- "FlowWest/kuhlanapo-gage-dashboard"
PREFIX <- paste0("zz-t10-", paste(sample(c(letters, 0:9), 8, TRUE), collapse = ""))
SCRIPT <- normalizePath(test_path("../../scripts/publish_data.sh"), winslash = "/", mustWork = FALSE)

gh <- function(...) {
  out <- suppressWarnings(system2("gh", c(...), stdout = TRUE, stderr = TRUE))
  list(status = if (is.null(attr(out, "status"))) 0L else attr(out, "status"), out = as.character(out))
}

# delete every release this file made, and nothing else
cleanup <- function() {
  stopifnot(startsWith(PREFIX, "zz-t10-"))
  tg <- gh("release", "list", "-R", REPO, "--limit", "300", "--json", "tagName", "-q", ".[].tagName")$out
  for (t in tg[startsWith(tg, PREFIX)]) {
    gh("release", "delete", t, "-R", REPO, "--cleanup-tag", "-y")
  }
}
withr::defer(cleanup(), teardown_env())

publish <- function(args, today = "2026-01-05", env = character()) {
  extra <- if (length(env)) setNames(sub("^[^=]*=", "", env), sub("=.*$", "", env)) else character()
  e <- c(REPO = REPO, TAG_PREFIX = PREFIX, TODAY = today, extra)
  out <- withr::with_envvar(e, suppressWarnings(system2("bash", c(SCRIPT, args), stdout = TRUE, stderr = TRUE)))
  list(status = if (is.null(attr(out, "status"))) 0L else attr(out, "status"), out = as.character(out))
}
result_line <- function(res) {
  grep("^PUBLISH_RESULT ", res$out, value = TRUE)
}

tag <- function(kind) paste0(PREFIX, "-", kind)
release_exists <- function(t) gh("release", "view", t, "-R", REPO)$status == 0L
all_tags <- function() {
  tg <- gh("release", "list", "-R", REPO, "--limit", "300", "--json", "tagName", "-q", ".[].tagName")$out
  sort(tg[startsWith(tg, PREFIX)])
}
asset_names <- function(t) sort(gh("release", "view", t, "-R", REPO, "--json", "assets", "-q", ".assets[].name")$out)

# md5 of every asset of a release, by asset name
release_content <- function(t) {
  d <- tempfile("dl"); dir.create(d); on.exit(unlink(d, recursive = TRUE))
  stopifnot(gh("release", "download", t, "-R", REPO, "-D", d, "--clobber")$status == 0L)
  f <- list.files(d, full.names = TRUE)
  setNames(unname(tools::md5sum(f)), basename(f))
}

# a data set of two small files with random content; returns its directory
new_set <- function(files = c("a.rds", "b.rds")) {
  d <- tempfile("set"); dir.create(d)
  for (f in files) writeBin(as.raw(sample(0:255, 2000, TRUE)), file.path(d, f))
  normalizePath(d, winslash = "/")
}
md5_of <- function(d) {
  f <- list.files(d, full.names = TRUE)
  setNames(unname(tools::md5sum(f)), basename(f))
}

# ---- promotion -------------------------------------------------------------------

test_that("the first publish creates data-latest with the files, and nothing to back up yet", {
  s1 <- new_set()
  res <- publish(c("publish", "--dir", s1, "--no-backups"))
  expect_equal(res$status, 0L, info = paste(res$out, collapse = "\n"))
  expect_equal(release_content(tag("latest")), md5_of(s1))
  expect_false(release_exists(tag("previous")))
  expect_true(release_exists(tag("staging")))
  expect_match(result_line(res), "promoted=true")
})

test_that("a promotion moves the old files to data-previous and replaces them in data-latest", {
  old <- release_content(tag("latest"))
  # an asset another workflow owns (precipitation) lives in the same release
  extra <- new_set("precip.rds")
  expect_equal(gh("release", "upload", tag("latest"), file.path(extra, "precip.rds"), "-R", REPO, "--clobber")$status, 0L)
  old <- release_content(tag("latest"))

  s2 <- new_set()
  res <- publish(c("publish", "--dir", s2, "--no-backups"))
  expect_equal(res$status, 0L, info = paste(res$out, collapse = "\n"))
  now <- release_content(tag("latest"))
  expect_equal(now[c("a.rds", "b.rds")], md5_of(s2))
  expect_equal(now[["precip.rds"]], old[["precip.rds"]])                  # not ours: untouched
  prev <- release_content(tag("previous"))
  expect_equal(prev[c("a.rds", "b.rds")], old[c("a.rds", "b.rds")])      # the last set is the backup
})

test_that("a failed check leaves data-latest and data-previous exactly as they were", {
  before <- list(latest = release_content(tag("latest")), previous = release_content(tag("previous")))
  res <- publish(c("publish", "--dir", new_set(), "--check", shQuote("exit 1", type = "cmd")))
  expect_equal(res$status, 1L)
  expect_match(paste(res$out, collapse = "\n"), "check failed")
  expect_equal(release_content(tag("latest")), before$latest)
  expect_equal(release_content(tag("previous")), before$previous)
})

test_that("a file that cannot be uploaded leaves data-latest untouched (it fails in staging)", {
  before <- release_content(tag("latest"))
  bad <- new_set()
  file.create(file.path(bad, "empty.rds"))                              # GitHub rejects empty assets
  res <- publish(c("publish", "--dir", bad, "--no-backups"))
  expect_gt(res$status, 0L)
  expect_equal(release_content(tag("latest")), before)
})

test_that("a promotion that fails part-way is rolled back to the previous files", {
  before <- release_content(tag("latest"))
  res <- publish(c("publish", "--dir", new_set(), "--no-backups"), env = "PUBLISH_TEST_FAIL_ON=b.rds")
  expect_equal(res$status, 2L, info = paste(res$out, collapse = "\n"))
  expect_equal(release_content(tag("latest")), before)                  # a.rds was replaced, then restored
})

test_that("the script refuses an empty or missing directory", {
  expect_gt(publish(c("publish", "--dir", file.path(tempdir(), "nope"), "--no-backups"))$status, 0L)
  empty <- tempfile("empty"); dir.create(empty)
  expect_gt(publish(c("publish", "--dir", normalizePath(empty, winslash = "/"), "--no-backups"))$status, 0L)
})

# ---- weekly snapshots --------------------------------------------------------------

test_that("a snapshot is written when none exists, and not again within a week", {
  s <- new_set()
  res <- publish(c("publish", "--dir", s), today = "2026-01-05")
  expect_equal(res$status, 0L, info = paste(res$out, collapse = "\n"))
  expect_match(result_line(res), paste0("snapshot=", tag("snapshot-2026-01-05")), fixed = TRUE)
  # the whole release, so a restore is consistent: this run's files and the one that
  # another workflow owns (precip.rds, added to data-latest in an earlier test)
  snap <- release_content(tag("snapshot-2026-01-05"))
  expect_equal(snap, release_content(tag("latest")))
  expect_true("precip.rds" %in% names(snap))
  expect_equal(snap[c("a.rds", "b.rds")], md5_of(s))

  res2 <- publish(c("publish", "--dir", new_set()), today = "2026-01-08")
  expect_match(result_line(res2), "snapshot=none")
  expect_false(release_exists(tag("snapshot-2026-01-08")))

  res3 <- publish(c("publish", "--dir", new_set()), today = "2026-01-12")
  expect_match(result_line(res3), paste0("snapshot=", tag("snapshot-2026-01-12")), fixed = TRUE)
})

test_that("only the newest 8 data-snapshot-* releases are kept, and nothing else is touched", {
  # 12 more snapshots, and decoys that must survive: other names, similar names
  dates <- format(as.Date("2025-06-01") + 7 * (0:11), "%Y-%m-%d")
  s <- new_set()
  for (d in dates) {
    stopifnot(gh("release", "create", tag(paste0("snapshot-", d)), "-R", REPO, "--title", d,
                 "--notes", "scratch", "--latest=false")$status == 0L)
  }
  decoys <- c(tag("snapshot-notadate"), paste0(PREFIX, "-snapshotx-2025-01-01"), paste0(PREFIX, "x-snapshot-2025-01-01"))
  for (dc in decoys) gh("release", "create", dc, "-R", REPO, "--title", dc, "--notes", "decoy", "--latest=false")
  before_other <- setdiff(all_tags(), grep(paste0("^", PREFIX, "-snapshot-[0-9]{4}-[0-9]{2}-[0-9]{2}$"), all_tags(), value = TRUE))

  res <- publish("prune-snapshots")
  expect_equal(res$status, 0L, info = paste(res$out, collapse = "\n"))
  snaps <- grep(paste0("^", PREFIX, "-snapshot-[0-9]{4}-[0-9]{2}-[0-9]{2}$"), all_tags(), value = TRUE)
  expect_length(snaps, 8L)
  newest <- tail(sort(c(tag(paste0("snapshot-", dates)), tag("snapshot-2026-01-05"), tag("snapshot-2026-01-12"))), 8)
  expect_equal(snaps, newest)
  expect_setequal(intersect(all_tags(), before_other), before_other)       # every non-snapshot release survives
})

# ---- the monthly archive ----------------------------------------------------------

test_that("the archive gets one dated copy of each file per month, and is never pruned", {
  # the January publishes above already archived January (once, from the first of them)
  jan <- release_content(tag("archive"))
  expect_equal(names(jan), c("a-2026-01.rds", "b-2026-01.rds", "precip-2026-01.rds"))
  first_jan <- release_content(tag("snapshot-2026-01-05"))
  expect_equal(unname(jan), unname(first_jan[c("a.rds", "b.rds", "precip.rds")]))

  s <- new_set()
  res <- publish(c("publish", "--dir", s), today = "2026-02-03")
  expect_equal(res$status, 0L, info = paste(res$out, collapse = "\n"))
  expect_match(result_line(res), "archive=2026-02")
  feb <- c("a-2026-02.rds", "b-2026-02.rds", "precip-2026-02.rds")
  expect_equal(asset_names(tag("archive")), sort(c(names(jan), feb)))
  arc <- release_content(tag("archive"))
  live <- release_content(tag("latest"))
  expect_equal(unname(arc[feb]), unname(live[c("a.rds", "b.rds", "precip.rds")]))
  expect_equal(unname(arc[feb[1:2]]), unname(md5_of(s)[c("a.rds", "b.rds")]))
  expect_equal(arc[names(jan)], jan)                                        # January untouched

  # same month again: nothing added, nothing replaced
  res2 <- publish(c("publish", "--dir", new_set()), today = "2026-02-20")
  expect_match(result_line(res2), "archive=none")
  expect_equal(release_content(tag("archive")), arc)

  # next month: added next to the old ones
  res3 <- publish(c("publish", "--dir", new_set()), today = "2026-03-02")
  expect_match(result_line(res3), "archive=2026-03")
  expect_equal(asset_names(tag("archive")),
               sort(c(names(jan), feb, "a-2026-03.rds", "b-2026-03.rds", "precip-2026-03.rds")))

  # even pruning every snapshot leaves the archive, latest and previous alone
  expect_equal(publish("prune-snapshots", env = "KEEP_SNAPSHOTS=0")$status, 0L)
  expect_true(all(release_exists(tag("archive")), release_exists(tag("latest")), release_exists(tag("previous"))))
  expect_length(grep(paste0("^", PREFIX, "-snapshot-[0-9]{4}-[0-9]{2}-[0-9]{2}$"), all_tags()), 0L)
})

test_that("--no-backups skips the snapshot and the archive", {
  before <- all_tags()
  res <- publish(c("publish", "--dir", new_set(), "--no-backups"), today = "2026-09-01")
  expect_equal(res$status, 0L)
  expect_match(result_line(res), "snapshot=none")
  expect_match(result_line(res), "archive=none")
  expect_equal(all_tags(), before)
})
