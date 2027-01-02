#!/usr/bin/env bash
# Publish the pipeline's data files as GitHub release assets, with backups (R29, R32, R35).
#
#   publish_data.sh publish --dir DIR [--check CMD] [--no-backups]
#   publish_data.sh prune-snapshots
#
# `publish` takes every file in DIR and:
#   1. runs CMD (if given) with PUBLISH_DIR=DIR; a non-zero exit stops here (exit 1)
#      and nothing on GitHub has been touched;
#   2. uploads the files to the staging release and checks size and SHA-256 there;
#   3. copies what is in data-latest to data-previous (the last validated set);
#   4. replaces the files in data-latest, and checks them; if any step fails, the old
#      files are put back (exit 2);
#   5. unless --no-backups: takes the whole of data-latest as it is now (including files
#      other workflows own, such as the NLDAS precipitation file, so a restore is
#      consistent) and writes it as a weekly snapshot release data-snapshot-<date>
#      (if the newest is a week old or there is none), prunes to the newest 8, and adds
#      this month's copy of each file to the data-archive release (if missing).
#      A failure here is reported with exit 3 after the data is already live.
# Assets in data-latest that are not in DIR are never changed or deleted by the promotion.
# `data-archive` is never deleted from.
#
# Environment: REPO (default $GITHUB_REPOSITORY), TAG_PREFIX (default "data"; tests use
# a scratch prefix so they never touch the real tags), KEEP_SNAPSHOTS (8),
# SNAPSHOT_EVERY_DAYS (7), TODAY (YYYY-MM-DD, default today in UTC),
# PUBLISH_TEST_FAIL_ON=<file> (tests only: make the promotion of that file fail).
#
# Needs gh (GH_TOKEN with contents: write), bash, sha256sum, GNU date and find.
# Prints a final line "PUBLISH_RESULT promoted=... snapshot=... archive=..." and, under
# GitHub Actions, writes the same values to $GITHUB_OUTPUT.

set -euo pipefail

log()  { echo "[publish_data] $*" >&2; }
fail() { log "ERROR: $1"; exit "${2:-1}"; }

TAG_PREFIX=${TAG_PREFIX:-data}
KEEP_SNAPSHOTS=${KEEP_SNAPSHOTS:-8}
SNAPSHOT_EVERY_DAYS=${SNAPSHOT_EVERY_DAYS:-7}
TODAY=${TODAY:-$(date -u +%F)}
REPO=${REPO:-${GITHUB_REPOSITORY:-}}

[[ $TAG_PREFIX =~ ^[A-Za-z0-9_-]+$ ]] || fail "TAG_PREFIX may only contain letters, digits, - and _"
[[ $KEEP_SNAPSHOTS =~ ^[0-9]+$ ]] || fail "KEEP_SNAPSHOTS must be a number"
[[ $TODAY =~ ^[0-9]{4}-[0-9]{2}-[0-9]{2}$ ]] || fail "TODAY must be YYYY-MM-DD"
[[ -n $REPO ]] || REPO=$(gh repo view --json nameWithOwner -q .nameWithOwner)

LATEST="$TAG_PREFIX-latest"
PREVIOUS="$TAG_PREFIX-previous"
STAGING="$TAG_PREFIX-staging"
ARCHIVE="$TAG_PREFIX-archive"
SNAP_PREFIX="$TAG_PREFIX-snapshot-"
SNAP_RE="^${TAG_PREFIX}-snapshot-[0-9]{4}-[0-9]{2}-[0-9]{2}\$"

TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT

# ---- helpers -----------------------------------------------------------------------

release_exists() { gh release view "$1" -R "$REPO" >/dev/null 2>&1; }

ensure_release() {   # tag, notes
  release_exists "$1" || gh release create "$1" -R "$REPO" --title "$1" --notes "$2" --latest=false >/dev/null
}

asset_names() {      # tag
  gh release view "$1" -R "$REPO" --json assets -q '.assets[].name'
}

upload() {           # tag, files...   (replaces assets of the same name)
  local tag=$1; shift
  gh release upload "$tag" "$@" -R "$REPO" --clobber >/dev/null
}

delete_asset() { gh release delete-asset "$1" "$2" -R "$REPO" -y >/dev/null; }

# Releases are only ever deleted through here, and only data-snapshot-<date> ones.
delete_snapshot_release() {
  [[ $1 =~ $SNAP_RE ]] || fail "refusing to delete $1: not a $SNAP_PREFIX<date> release" 2
  gh release delete "$1" -R "$REPO" --cleanup-tag -y >/dev/null
}

# size and SHA-256 of each file in dir must match the asset of the same name in tag
verify_assets() {    # tag, dir, files...
  local tag=$1 dir=$2; shift 2
  local listing name size digest f want_size want_sha found
  listing=$(gh release view "$tag" -R "$REPO" --json assets \
              -q '.assets[] | [.name, .size, (.digest // "")] | @tsv') || return 1
  for f in "$@"; do
    found=0
    while IFS=$'\t' read -r name size digest; do
      [[ $name == "$f" ]] || continue
      found=1
      want_size=$(wc -c <"$dir/$f" | tr -d ' ')
      [[ $size == "$want_size" ]] || { log "$tag/$f: size $size, expected $want_size"; return 1; }
      if [[ $digest == sha256:* ]]; then
        want_sha=$(sha256sum "$dir/$f" | cut -d' ' -f1)
        [[ ${digest#sha256:} == "$want_sha" ]] || { log "$tag/$f: checksum differs"; return 1; }
      fi
    done <<<"$listing"
    [[ $found == 1 ]] || { log "$tag/$f: not found after upload"; return 1; }
  done
}

list_snapshots() {   # sorted oldest first
  gh release list -R "$REPO" --limit 1000 --json tagName -q '.[].tagName' | grep -E "$SNAP_RE" | sort || true
}

# ---- snapshots and the archive -----------------------------------------------------

prune_snapshots() {
  local snaps=() t n i
  mapfile -t snaps < <(list_snapshots)
  n=${#snaps[@]}
  local pruned=0 failed=0
  if (( n > KEEP_SNAPSHOTS )); then
    for (( i = 0; i < n - KEEP_SNAPSHOTS; i++ )); do
      t=${snaps[i]}
      log "pruning $t"
      if delete_snapshot_release "$t"; then pruned=$((pruned + 1)); else log "could not delete $t"; failed=1; fi
    done
  fi
  log "snapshots: $((n - pruned)) kept, $pruned pruned"
  PRUNED=$pruned
  return $failed
}

# prints the tag written, or "none"
write_snapshot_if_due() {   # dir, files...
  local dir=$1; shift
  local newest due=1 d tag
  newest=$(list_snapshots | tail -n 1)
  if [[ -n $newest ]]; then
    d=${newest#"$SNAP_PREFIX"}
    [[ $(date -d "$d +$SNAPSHOT_EVERY_DAYS days" +%F) > $TODAY ]] && due=0
  fi
  if (( due == 0 )); then log "snapshot not due (newest is $newest)"; echo none; return 0; fi
  tag="$SNAP_PREFIX$TODAY"
  log "writing snapshot $tag"
  if ensure_release "$tag" "Weekly snapshot of the published data set" \
     && upload "$tag" "${@/#/$dir/}" && verify_assets "$tag" "$dir" "$@"; then
    echo "$tag"
  else
    log "snapshot $tag failed; removing the partial release"
    delete_snapshot_release "$tag" || true
    return 1
  fi
}

# adds <name>-<YYYY-MM>.<ext> for each file that has no copy for this month; never replaces
# or deletes. Prints the month, or "none".
write_archive_if_due() {    # dir, files...
  local dir=$1; shift
  local month=${TODAY:0:7} existing f stem ext name added=0
  local stage="$TMP/archive"; mkdir -p "$stage"
  ensure_release "$ARCHIVE" "Monthly archive of the published data files. Never pruned." || return 1
  existing=$(asset_names "$ARCHIVE") || return 1
  local names=()
  for f in "$@"; do
    if [[ $f == *.* ]]; then stem=${f%.*}; ext=.${f##*.}; else stem=$f; ext=; fi
    name="$stem-$month$ext"
    grep -qxF "$name" <<<"$existing" && continue
    cp "$dir/$f" "$stage/$name"
    names+=("$name")
  done
  if (( ${#names[@]} == 0 )); then log "archive already has $month"; echo none; return 0; fi
  log "archiving ${names[*]}"
  upload "$ARCHIVE" "${names[@]/#/$stage/}" && verify_assets "$ARCHIVE" "$stage" "${names[@]}" || return 1
  echo "$month"
}

# ---- publish -----------------------------------------------------------------------

emit_result() {   # promoted snapshot archive
  local line="promoted=$1 snapshot=$2 archive=$3"
  echo "PUBLISH_RESULT $line"
  if [[ -n ${GITHUB_OUTPUT:-} ]]; then
    { echo "promoted=$1"; echo "snapshot=$2"; echo "archive=$3"; } >>"$GITHUB_OUTPUT"
  fi
}

rollback() {      # old_dir has_old files...
  local old=$1 has_old=$2; shift 2
  local f
  log "ROLLING BACK data-latest"
  for f in "$@"; do
    if [[ -f $old/$f ]]; then
      upload "$LATEST" "$old/$f" || { log "ROLLBACK FAILED for $f: restore by hand from $PREVIOUS"; return 1; }
    else
      delete_asset "$LATEST" "$f" 2>/dev/null || true     # it is new in this run: remove it
    fi
  done
  log "rollback complete"
}

publish() {
  local dir="" check="" backups=1
  while (( $# )); do
    case $1 in
      --dir) dir=${2:-}; shift 2 ;;
      --check) check=${2:-}; shift 2 ;;
      --no-backups) backups=0; shift ;;
      *) fail "unknown option: $1" ;;
    esac
  done
  [[ -n $dir && -d $dir ]] || fail "--dir must be an existing directory"
  local files=()
  mapfile -t files < <(find "$dir" -maxdepth 1 -type f -printf '%f\n' | sort)
  (( ${#files[@]} > 0 )) || fail "no files in $dir"
  log "publishing ${#files[@]} file(s) from $dir to $REPO ($LATEST)"

  # 1. the caller's check, before anything on GitHub changes
  if [[ -n $check ]]; then
    PUBLISH_DIR=$dir bash -c "$check" || { emit_result false none none; fail "check failed: $check" 1; }
  fi

  # 2. staging: upload the candidate and verify it
  ensure_release "$STAGING" "Candidate data set of the latest run; replaced on every run" \
    || { emit_result false none none; fail "cannot create $STAGING" 2; }
  local a
  for a in $(asset_names "$STAGING"); do
    printf '%s\n' "${files[@]}" | grep -qxF "$a" || delete_asset "$STAGING" "$a"
  done
  if ! { upload "$STAGING" "${files[@]/#/$dir/}" && verify_assets "$STAGING" "$dir" "${files[@]}"; }; then
    emit_result false none none
    fail "staging upload failed; $LATEST is unchanged" 2
  fi

  # 3. back up what is live now
  local old="$TMP/old" has_old=0
  mkdir -p "$old"
  if release_exists "$LATEST" && [[ -n $(asset_names "$LATEST") ]]; then
    gh release download "$LATEST" -R "$REPO" -D "$old" --clobber >/dev/null \
      || { emit_result false none none; fail "cannot download $LATEST to back it up; $LATEST is unchanged" 2; }
    has_old=1
    local oldfiles=()
    mapfile -t oldfiles < <(find "$old" -maxdepth 1 -type f -printf '%f\n' | sort)
    ensure_release "$PREVIOUS" "The last validated data set, as it was before the latest publish" || true
    if ! { upload "$PREVIOUS" "${oldfiles[@]/#/$old/}" && verify_assets "$PREVIOUS" "$old" "${oldfiles[@]}"; }; then
      emit_result false none none
      fail "cannot update $PREVIOUS; $LATEST is unchanged" 2
    fi
    for a in $(asset_names "$PREVIOUS"); do
      printf '%s\n' "${oldfiles[@]}" | grep -qxF "$a" || delete_asset "$PREVIOUS" "$a"
    done
  else
    log "no $LATEST yet: nothing to back up"
    ensure_release "$LATEST" "The current data set read by the Shiny app, the build and local work" \
      || { emit_result false none none; fail "cannot create $LATEST" 2; }
  fi

  # 4. promote, file by file, rolling back if anything goes wrong
  local f
  for f in "${files[@]}"; do
    if [[ ${PUBLISH_TEST_FAIL_ON:-} == "$f" ]]; then
      log "test hook: failing on $f"
      rollback "$old" "$has_old" "${files[@]}" || true
      emit_result false none none
      fail "promotion of $f failed; rolled back to the previous files" 2
    fi
    if ! upload "$LATEST" "$dir/$f"; then
      rollback "$old" "$has_old" "${files[@]}" || true
      emit_result false none none
      fail "promotion of $f failed; rolled back to the previous files" 2
    fi
  done
  if ! verify_assets "$LATEST" "$dir" "${files[@]}"; then
    rollback "$old" "$has_old" "${files[@]}" || true
    emit_result false none none
    fail "the promoted files did not verify; rolled back to the previous files" 2
  fi
  log "promoted to $LATEST"

  # 5. backups (the data is live already; a failure here is reported, not rolled back)
  local snap=none arc=none status=0
  if (( backups )); then
    # back up the whole release as it is now, not just the files of this run
    local live="$TMP/live" livefiles=()
    mkdir -p "$live"
    if gh release download "$LATEST" -R "$REPO" -D "$live" --clobber >/dev/null; then
      mapfile -t livefiles < <(find "$live" -maxdepth 1 -type f -printf '%f\n' | sort)
      snap=$(write_snapshot_if_due "$live" "${livefiles[@]}") || { snap=failed; status=3; }
      arc=$(write_archive_if_due "$live" "${livefiles[@]}") || { arc=failed; status=3; }
    else
      log "cannot download $LATEST for the backups"
      snap=failed; arc=failed; status=3
    fi
    prune_snapshots || status=3
  fi
  emit_result true "$snap" "$arc"
  (( status == 0 )) || fail "the data is published, but a backup step failed (snapshot=$snap archive=$arc)" 3
}

cmd=${1:-}
shift || true
case $cmd in
  publish) publish "$@" ;;
  prune-snapshots) PRUNED=0; rc=0; prune_snapshots || rc=$?; echo "PUBLISH_RESULT pruned=$PRUNED"; exit $rc ;;
  *) fail "usage: publish_data.sh publish --dir DIR [--check CMD] [--no-backups] | prune-snapshots" 1 ;;
esac
