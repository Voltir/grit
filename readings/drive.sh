#!/usr/bin/env bash
# Runs a list of cells: each line "<repo> <tier> <jobs> <rep>". Appends to readings/readings.tsv,
# and to readings/others.txt any java process alive before a run (none of ours is).
here=$(cd "$(dirname "$0")" && pwd)
while read -r repo tier jobs rep; do
  [ -z "$repo" ] && continue
  case $repo in grit) dir=$(dirname "$here") ;; kalandra) dir=$HOME/Projects/kalandra-reading ;; esac
  others=$(pgrep -a java | grep -v -e shell-snapshots | cut -c1-160)
  [ -n "$others" ] && printf '%s %s %s %s %s\n%s\n' "$(date -Is)" "$repo" "$tier" "$jobs" "$rep" "$others" >> "$here/others.txt"
  "$here/../scripts/reading.sh" "$dir" "$repo" "$tier" "$jobs" "$rep" | tee -a "$here/readings.tsv"
done
