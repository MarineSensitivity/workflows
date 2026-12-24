#!/usr/bin/env bash
# the side-by-side trial of the gap-fill run: the trial species (data/og/trial_species.csv) fitted with one set of
# inputs written by build_og_points.qmd, one species per process, `jobs` at a time (dynamic: a slow species does not
# hold a batch back). everything else as OBIS ran it (own thinning, own tuning, uniform background, no pinning).
#   scripts/mm_run.sh ogd_trial scripts/og/run_trial.sh default   3      # points as OBIS keeps them, realms as the fitting area
#   scripts/mm_run.sh ogr_trial scripts/og/run_trial.sh rules     3      # record rules, fitting area from m_pieces_trial.csv
#   scripts/mm_run.sh ogy_trial scripts/og/run_trial.sh rules1980 2 254974,157967,126436   # the same with a 1980 floor
#   scripts/mm_run.sh ogb_trial scripts/og/run_trial.sh rulesbg   3      # record rules, realms as the fitting area: tells
#                                                                        # the effect of the points from that of the area
# args: <arm> [jobs, default 3] [ids, comma-separated, default the trial list in its file order]
# env:  OG_OUT (default ~/_big/sdm/og), OG_INPUTS_GAPFILL (default ~/_big/sdm/og_inputs/gapfill),
#       OG_M_TABLE (default m_pieces_trial.csv: the IUCN range held out; m_pieces.csv is the run's table)
# acronyms: default -> ogd, rules -> ogr, rules1980 -> ogy, rulesbg -> ogb. logs: ~/logs/og_trial/<acro>_<id>.log
# exit code = number of species without a model (0 = all fitted). a fit holds about 5 GB, the thinning of a species
# with tens of thousands of points more: mind what else runs on the machine before raising jobs.
set -euo pipefail

main() {
  [ $# -ge 1 ] || { echo "usage: $0 default|rules|rules1980|rulesbg [jobs] [ids]" >&2; exit 2; }
  local here; here=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
  local arm=$1 jobs=${2:-3} ids=${3:-}
  local dir_in=${OG_INPUTS_GAPFILL:-$HOME/_big/sdm/og_inputs/gapfill}
  # pts = the point folder (pts_<pts>), area = realms (OBIS default) or pieces (the fitting-area table)
  local acro pts=$arm area=pieces
  case "$arm" in
    default)   acro=ogd; area=realms ;;
    rules)     acro=ogr ;;
    rules1980) acro=ogy ;;
    rulesbg)   acro=ogb; pts=rules; area=realms ;;
    *) echo "unknown arm: $arm" >&2; exit 2 ;;
  esac
  [ -n "$ids" ] || ids=$(tail -n +2 "$here/../../data/og/trial_species.csv" | cut -d, -f1 | paste -sd, -)

  export OG_OUT=${OG_OUT:-$HOME/_big/sdm/og} OG_CORES=1
  export OG_SPECIES_DATASET=$dir_in/pts_$pts OG_SPECIES_LIST=$dir_in/all_splist_gapfill.csv OG_ECOINFO=$dir_in/species_ecoinfo.csv
  unset OG_HAB_DEPTH OG_BG_FROM OG_HYP_FROM OG_FITOCC_FROM OG_M_FROM OG_M_PIECES OG_SCENARIOS OG_ALGOS
  if [ "$area" = pieces ]; then
    export OG_M_FROM=$dir_in/${OG_M_TABLE:-m_pieces_trial.csv}
    export OG_M_PIECES=$HOME/_big/msens/derived/explore/range_evidence/range_evidence_pieces.gpkg
    [ -f "$OG_M_FROM" ] && [ -f "$OG_M_PIECES" ] || { echo "fitting-area table or piece polygons not found" >&2; exit 1; }
  fi
  for f in "$OG_SPECIES_LIST" "$OG_ECOINFO"; do [ -f "$f" ] || { echo "not found: $f (render build_og_points.qmd)" >&2; exit 1; }; done
  [ -d "$OG_SPECIES_DATASET" ] || { echo "not found: $OG_SPECIES_DATASET" >&2; exit 1; }

  local dir_log=$HOME/logs/og_trial; mkdir -p "$dir_log"
  echo "== $arm ($acro) $(date '+%F %T') jobs $jobs ids $ids"
  echo "   points $OG_SPECIES_DATASET | area ${OG_M_FROM:-realms (OBIS default)}"
  local rc=0
  # one process per species; run_one.sh wraps the fit in the ledger, so its exit code says whether a model exists
  echo "$ids" | tr ',' '\n' | xargs -P "$jobs" -I{} sh -c \
    '"$0" "$1" "$2" fit > "$3/$1_$2.log" 2>&1 && echo "ok   $2 $(date +%T)" || echo "FAIL $2 $(date +%T) (see $3/$1_$2.log)"' \
    "$here/run_one.sh" "$acro" {} "$dir_log" | tee "$dir_log/${acro}_status.txt" || true
  rc=$(grep -c '^FAIL' "$dir_log/${acro}_status.txt" || true)
  echo "== $arm ($acro) done $(date '+%F %T'): $rc species without a model"
  return "$rc"
}
main "$@"; exit
