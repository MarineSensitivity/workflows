#!/usr/bin/env bash
# Pull the IUCN Red List downloads (44 zips for release 2026-2, 19 GB) from the laptop to the Mac mini and prove them whole.
#
#   scripts/pull_iucn.sh 2026-2          # into ~/_big/msens/raw/iucnredlist.org/2026-2/rng_zip
#
# The first pull (2026-12-23) lost the laptop in mid-copy and left three archives truncated under their full names, so a
# file counts only when unzip's checksum test passes. A truncated one is resumed from its last byte; one that is complete
# in length and still fails is fetched again from the start. The laptop is offline much of the day: this waits for it, up
# to PULL_HOURS (default 24), and exits 1 if anything is still missing.
set -uo pipefail
VER=${1:?release, e.g. 2026-2}
SRC=${IUCN_SRC:-_big/msens/raw/iucnredlist.org/rng_zip}
DST=~/_big/msens/raw/iucnredlist.org/$VER
mkdir -p "$DST/rng_zip"; cd "$DST/rng_zip" || exit 1
S=(ssh -o BatchMode=yes -o ConnectTimeout=8 -o ServerAliveInterval=15 -o ServerAliveCountMax=4 laptop)
end=$(( $(date +%s) + ${PULL_HOURS:-24} * 3600 ))
# proven whole once, a file is not read again (the mark sits beside the archives, not in the repo)
whole() {
  [ -f "$DST/whole/$1" ] && [ -f "$1" ] && return 0
  unzip -tqq "$1" >/dev/null 2>&1 || return 1
  mkdir -p "$DST/whole"; touch "$DST/whole/$1"
}

while :; do
  # the list of what there is to fetch: name and size, kept so that a later run knows it with the laptop asleep
  "${S[@]}" "cd $SRC && stat -f '%N %z' *.zip" > "$DST/list.tmp" 2>/dev/null && [ -s "$DST/list.tmp" ] && mv "$DST/list.tmp" "$DST/list.txt"
  left=0
  while read -r f size; do
    whole "$f" && continue
    left=$((left + 1))
    have=$(stat -f %z "$f" 2>/dev/null || echo 0)
    [ "$have" -ge "$size" ] && { rm -f "$f"; have=0; }
    "${S[@]}" "tail -c +$((have + 1)) $SRC/$f" < /dev/null >> "$f" 2>/dev/null
    now=$(stat -f %z "$f" 2>/dev/null || echo 0)
    [ "$now" -gt "$have" ] && echo "$(date '+%F %H:%M') $f $have -> $now of $size"
    whole "$f" && left=$((left - 1))
  done < <(cat "$DST/list.txt" 2>/dev/null)
  [ -s "$DST/list.txt" ] && [ "$left" = 0 ] && { echo "$(date '+%F %H:%M') all $(wc -l < "$DST/list.txt" | xargs) archives whole"; exit 0; }
  [ "$(date +%s)" -ge "$end" ] && { echo "gave up: $left archives still missing or the laptop never answered"; exit 1; }
  sleep 60
done
