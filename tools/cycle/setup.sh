#!/usr/bin/env bash
# A new review-cycle worktree ($CYCLE_TREE) uses the main checkout's R packages:
# renv would give it an empty library of its own. It gets no personal data, config
# or secrets: what is built there is tested on synthetic data only.
#   setup.sh          link the packages     setup.sh remove    take the link away
set -euo pipefail
# Both asked from the main checkout: R started in the new worktree would fill its library first
paths=$(cd "$CYCLE_MAIN" && Rscript -e 'for (p in commandArgs(TRUE)) cat("\nLIB", renv::paths$library(project = p), "\n")' "$CYCLE_MAIN" "$CYCLE_TREE" | awk '$1 == "LIB" {print $2}')
from=$(sed -n 1p <<<"$paths"); to=$(sed -n 2p <<<"$paths")
[ -n "$from" ] && [ -n "$to" ] && [ "$from" != "$to" ] || { echo "could not find the renv libraries" >&2; exit 1; }
if [ "${1:-}" = remove ]; then
  if [ -L "$to" ]; then rm "$to"; fi
  exit 0
fi
[ -d "$from" ] || { echo "no packages in $from: renv::restore() in the main checkout" >&2; exit 1; }
# Only an empty folder is replaced
if [ -d "$to" ] && [ ! -L "$to" ]; then rmdir "$to"; fi
mkdir -p "$(dirname "$to")"
ln -sfn "$from" "$to"
