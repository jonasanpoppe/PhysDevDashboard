#!/usr/bin/env bash
# What a script can check about a change before anyone reviews it (`cycle gate`, in a
# review-cycle worktree): everything is committed, the commits hold no private data,
# and the tests pass on synthetic data, as in CI. Passing means "ready for review".
# It cannot see personal numbers: those stay a review item (ROADMAP.md, the PR checklist).
set -uo pipefail
base=$(git merge-base "${CYCLE_BASE:-main}" HEAD) || exit 2
head=$(git rev-parse HEAD); bad=0
if [ -n "$(git status --porcelain)" ]; then
  echo "BLOCK  not committed, so the review would not see it:"; git status --short; bad=1
fi
if [ "$base" = "$head" ]; then echo "BLOCK  no commits since ${CYCLE_BASE:-main}"; exit 1; fi
# From the main checkout: the private files the guard compares with are only there
if [ ! -f "$CYCLE_MAIN/config/leak_guard.csv" ]; then
  echo "BLOCK  no config/leak_guard.csv in $CYCLE_MAIN: the leak guard cannot check anything"; bad=1
elif ! (cd "$CYCLE_MAIN" && just leaks "$base..$head"); then
  echo "BLOCK  the leak guard"; bad=1
fi
# The same tests as `just test`, in three processes: the two files that drive a browser
# take most of the time (3-4 minutes each), and the rest runs in its usual order
work=$(mktemp -d); trap 'rm -rf "$work"' EXIT
part() {   # <name> <filter> [invert]
  Rscript -e 'a <- commandArgs(TRUE); r <- as.data.frame(testthat::test_dir("tests/testthat", filter = a[1], invert = length(a) > 1, reporter = "summary", stop_on_failure = FALSE))
    bad <- r$failed > 0 | r$error
    cat("\nFILES", length(unique(r$file)), "TESTS", nrow(r), "FAILED", sum(bad), "SKIPPED", sum(r$skipped), "\n")
    quit(status = as.integer(any(bad)))' "${@:2}" > "$work/$1.log" 2>&1 || { tail -n 40 "$work/$1.log"; return 1; }
}
export OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1
if just build-fixture > "$work/fixture" 2>&1; then
  names=(tests/testthat/test-*.R); failed=0; pids=()
  part app '^app$' & pids+=($!)
  part snapshots '^app-snapshots$' & pids+=($!)
  part rest '^app(-snapshots)?$' invert & pids+=($!)
  for p in "${pids[@]}"; do wait "$p" || failed=1; done
  sums=$(cat "$work"/*.log | awk '$1 == "FILES" {f += $2; t += $4; x += $6; s += $8} END {print f + 0, t + 0, x + 0, s + 0}')
  read -r nf nt nx ns <<<"$sums"
  echo "tests: $nt in $nf of ${#names[@]} files, $nx failed, $ns skipped"
  if [ $failed != 0 ]; then echo "BLOCK  the tests"; bad=1
  elif [ "$nf" != "${#names[@]}" ]; then echo "BLOCK  not every test file ran"; bad=1; fi
else tail -n 40 "$work/fixture"; echo "BLOCK  the fixture database"; bad=1; fi
if [ $bad = 0 ]; then echo "GATE: ready for review"; else echo "GATE: BLOCKED"; fi
exit $bad
