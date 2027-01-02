#!/usr/bin/env bash
# Append one line to log.txt on the orphan `logs` branch (R42): run history only.
#
#   append_log.sh "<one line>"
#
# Creates the branch (with no parent, so it shares no history with main) if it does
# not exist. A push that loses a race with another run is redone on top of the winner,
# so no line is lost. Never touches any other branch.
#
# Environment:
#   GITHUB_REPOSITORY, GH_TOKEN  the repository to write to and a token with
#                                contents: write (under GitHub Actions)
#   LOG_REMOTE                   a git remote URL or path instead (tests)
#   LOG_BRANCH (logs), LOG_TRIES (5), LOG_GIT_NAME, LOG_GIT_EMAIL
#   APPEND_LOG_BEFORE_PUSH_ONCE  tests only: a command run once, just before the first push

set -euo pipefail

log()  { echo "[append_log] $*" >&2; }
fail() { log "ERROR: $1"; exit 1; }

line=${1-}
[[ -n $line ]] || fail "no line given"
[[ $line != *$'\n'* && $line != *$'\r'* ]] || fail "the line must be a single line"

BRANCH=${LOG_BRANCH:-logs}
TRIES=${LOG_TRIES:-5}
FILE=log.txt
NAME=${LOG_GIT_NAME:-github-actions[bot]}
EMAIL=${LOG_GIT_EMAIL:-41898282+github-actions[bot]@users.noreply.github.com}

auth=()
if [[ -n ${LOG_REMOTE:-} ]]; then
  remote=$LOG_REMOTE
else
  [[ -n ${GITHUB_REPOSITORY:-} ]] || fail "set GITHUB_REPOSITORY (or LOG_REMOTE)"
  remote="https://github.com/${GITHUB_REPOSITORY}.git"
  if [[ -n ${GH_TOKEN:-} ]]; then
    # the token goes in a header for this process only, not in the URL or .git/config
    basic=$(printf 'x-access-token:%s' "$GH_TOKEN" | base64 | tr -d '\n')
    echo "::add-mask::$basic" 2>/dev/null || true
    auth=(-c "http.extraheader=AUTHORIZATION: basic $basic")
  fi
fi

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
cd "$work"
git init -q
git config core.autocrlf false   # keep log.txt's line endings as written, on any machine
git remote add origin "$remote"
G=(git "${auth[@]}" -c "user.name=$NAME" -c "user.email=$EMAIL")

hook_done=0
for ((i = 1; i <= TRIES; i++)); do
  rc=0
  "${G[@]}" ls-remote --exit-code --heads origin "$BRANCH" >/dev/null 2>&1 || rc=$?
  if [[ $rc -eq 0 ]]; then
    "${G[@]}" fetch -q origin "$BRANCH"
    git checkout -q -B "$BRANCH" FETCH_HEAD
    git reset -q --hard FETCH_HEAD
  elif [[ $rc -eq 2 ]]; then
    git checkout -q --orphan "$BRANCH" 2>/dev/null || git checkout -q "$BRANCH"
    git rm -rq --cached . 2>/dev/null || true
    rm -f "$FILE"
  else
    log "could not reach the remote (attempt $i of $TRIES)"; sleep $((i * 2)); continue
  fi

  [[ ! -s $FILE || $(tail -c1 "$FILE" | wc -l) -eq 1 ]] || echo >>"$FILE"
  printf '%s\n' "$line" >>"$FILE"
  git add "$FILE"
  "${G[@]}" commit -q -m "log run"

  if [[ $hook_done -eq 0 && -n ${APPEND_LOG_BEFORE_PUSH_ONCE:-} ]]; then
    hook_done=1
    bash -c "$APPEND_LOG_BEFORE_PUSH_ONCE"
  fi

  if "${G[@]}" push -q origin "$BRANCH"; then
    log "appended to $BRANCH"
    exit 0
  fi
  log "push rejected (attempt $i of $TRIES); trying again on top of the remote"
  sleep $((i))
done
fail "could not append to $BRANCH after $TRIES attempts"
