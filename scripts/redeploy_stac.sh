#!/usr/bin/env bash
# Rebuild and deploy the static STAC tree of every release that has one built from mdl_key or v7 tables, each in the sdm
# extension it was published with, then the STAC API of the newest. Written 2026-12-23 to take the IUCN ranges out of
# the catalogs (msens::stac_unlisted()): rehearsed against the live files, it changes two files per release, the
# collection's link to rng_iucn and that dataset's own page.
#
#   scripts/redeploy_stac.sh                 # v7 v7b v7c v8 v9 v10 v11, then the API for v11
#   scripts/redeploy_stac.sh v11             # one release, API included when it is the newest
#
# PUBLIC: it writes to file.marinesensitivity.org/stac and restarts the stac-api and caddy containers. Every step reads
# its result back through the public host and stops on a difference; the script stops at the first failure.
set -euo pipefail
cd "$(dirname "$0")/.."; mkdir -p .tmp _output/logs; export TMPDIR=$PWD/.tmp
NEWEST=v11
[ $# -gt 0 ] || set -- v7 v7b v7c v8 v9 v10 v11
for v in "$@"; do
  case $v in v11) sdm=1.1.0 ;; v7|v7b|v7c|v8|v9|v10) sdm=1.0.0 ;; *) echo "unknown release $v"; exit 2 ;; esac
  echo "$(date '+%F %H:%M') $v (sdm $sdm)"
  env DEPLOY_STAC=1 MS_VER=$v STAC_SDM_VERSION=$sdm quarto render release_marine-atlas.qmd > "_output/logs/stac_$v.log" 2>&1
  curl -sf "https://file.marinesensitivity.org/stac/$v/collection.json" > .tmp/stac_check.json
  if grep -q 'rng_iucn/collection.json' .tmp/stac_check.json; then echo "$v still lists rng_iucn"; exit 1; fi
  if [ $v = $NEWEST ]; then
    env DEPLOY_STAC_API=1 MS_VER=$v quarto render publish_stac_api.qmd > _output/logs/stac_api.log 2>&1
    curl -sf https://stac-api.marinesensitivity.org/collections > .tmp/stac_check.json
    if grep -q "msens-$v-rng_iucn" .tmp/stac_check.json; then echo "the API still serves rng_iucn"; exit 1; fi
  fi
done
echo "$(date '+%F %H:%M') done"
