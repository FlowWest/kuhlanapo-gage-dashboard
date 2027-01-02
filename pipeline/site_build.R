# Builds the folder GitHub Pages serves (T19): the page files from site/ plus the public
# extracts, written fresh from the cleaned dataset. The extracts are generated, never
# committed (site/data/ is git-ignored), so a stale local copy of them is never served.
#
# Needs global.R, pipeline/clean.R and pipeline/extracts.R sourced first.

# Copies everything in `site_dir` except its data/ folder into `out_dir`, then writes the
# extracts into out_dir/data. The folder is rebuilt from scratch: built next to
# `out_dir` and moved into place only when complete, so a failed build leaves nothing
# half-written and an earlier build never mixes with this one. Returns the
# write_extracts() result.
build_site <- function(cleaned, site_dir, out_dir, generated_at = Sys.time()) {
  site_dir <- normalizePath(site_dir, mustWork = TRUE)
  if (!file.exists(file.path(site_dir, "index.html"))) {
    stop("No index.html in ", site_dir, "; is this the site folder?", call. = FALSE)
  }
  dir.create(dirname(out_dir), recursive = TRUE, showWarnings = FALSE)
  work <- tempfile("site-build-", tmpdir = dirname(out_dir))
  on.exit(unlink(work, recursive = TRUE), add = TRUE)
  dir.create(work)

  entries <- setdiff(list.files(site_dir, all.files = FALSE, no.. = TRUE), "data")
  ok <- file.copy(file.path(site_dir, entries), work, recursive = TRUE)
  if (!all(ok)) stop("Could not copy: ", paste(entries[!ok], collapse = ", "), call. = FALSE)

  res <- write_extracts(cleaned, file.path(work, "data"), generated_at = generated_at)

  unlink(out_dir, recursive = TRUE)
  if (!file.rename(work, out_dir)) stop("Could not move the built site to ", out_dir, call. = FALSE)
  res$files <- file.path(out_dir, "data", basename(res$files))
  invisible(res)
}
