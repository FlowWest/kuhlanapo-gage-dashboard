#!/usr/bin/env bash
# Creates one GitHub issue per "## Txx:" section of tickets.md, then a tracking issue.
# T03-T05 go to FlowWest/rhydrovu; all others to this repo (the one `gh` resolves
# from the current directory). Requires the GitHub CLI, authenticated (gh auth login).
set -euo pipefail

RHYDROVU_REPO="FlowWest/rhydrovu"
RHYDROVU_TICKETS=" 03 04 05 "

cd "$(dirname "$0")"
tmp="$(mktemp -d)"
awk -v dir="$tmp" '
  /^## T[0-9][0-9]:/ { n++; f = sprintf("%s/%02d.md", dir, n); title = substr($0, 4); print title > (f ".title"); next }
  n { print >> f }
' tickets.md

tracking="Spec: proposals/lightweight-public-data-view/spec.md\nPlan: proposals/lightweight-public-data-view/plan.md\n\n"
for body in "$tmp"/*.md; do
  num="$(basename "$body" .md)"
  title="$(cat "$body.title")"
  repo_args=()
  if [[ "$RHYDROVU_TICKETS" == *" $num "* ]]; then repo_args=(--repo "$RHYDROVU_REPO"); fi
  url="$(gh issue create "${repo_args[@]}" --title "$title" --body-file "$body")"
  echo "$url  $title"
  tracking+="- [ ] ${url} ${title}\n"
done

printf '%b' "$tracking" | gh issue create --title "Tracking: lightweight public data view" --body-file -
rm -rf "$tmp"
