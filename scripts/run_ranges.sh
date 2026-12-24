#!/usr/bin/env bash
# Build every expert-range source in order: fetch the IUCN archives, then render the IUCN, BirdLife and FAO ingests.
# FAO comes last because it fills only what the IUCN release leaves without a map. Species already in the store with an
# unchanged source are kept, so a rerun after a failure continues where it stopped.
#
#   tmux new-window -t msens -n ranges 'scripts/run_ranges.sh 2026-2'
#
# Writes one log per step and _output/logs/run_ranges.done (exit code). A failed step does not stop BirdLife, which
# needs nothing from IUCN; FAO is skipped when IUCN failed. Set R_LIBS to use another msens than the installed one.
set -uo pipefail
VER=${1:?Red List release, e.g. 2026-2}
cd "$(dirname "$0")/.." || exit 1
mkdir -p .tmp _output/logs; export TMPDIR=$PWD/.tmp IUCN_RELEASE=$VER
L=_output/logs; rm -f $L/run_ranges.done
step() {   # step <name> <command ...>
  local n=$1; shift
  echo "$(date '+%F %H:%M') $n: start"
  "$@" > "$L/ranges_$n.log" 2>&1; local rc=$?
  echo "$(date '+%F %H:%M') $n: exit $rc"; return $rc
}
rc=0
if step pull scripts/pull_iucn.sh "$VER" && step iucn quarto render ingest_iucnredlist.org_ranges.qmd; then iucn=1; else iucn=0; rc=1; fi
step bl quarto render ingest_birdlife.org_botw.qmd || rc=1
if [ $iucn = 1 ]; then step fao quarto render ingest_fao.org_ranges.qmd || rc=1; else echo "fao: skipped, it needs the IUCN release"; fi
echo $rc > $L/run_ranges.done
exit $rc
