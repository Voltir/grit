#!/usr/bin/env bash
# Three 8-job gates at once, one in each reading worktree, each in its own scope (reading.sh);
# the machine's MemAvailable low over them, sampled each second, as a "# MemAvailable low" line.
here=$(cd "$(dirname "$0")" && pwd)
low=$(awk '/MemAvailable/{print $2}' /proc/meminfo)
pids=()
for i in 1 2 3; do
  "$here/../scripts/reading.sh" "$(dirname "$(dirname "$here")")/reading-$i" grit gate 8 "c$i" > "$here/.concurrent-$i" &
  pids+=($!); sleep 1   # distinct unit names (they carry the second)
done
while kill -0 "${pids[@]}" 2>/dev/null; do
  a=$(awk '/MemAvailable/{print $2}' /proc/meminfo); [ "$a" -lt "$low" ] && low=$a
  sleep 1
done
wait
cat "$here"/.concurrent-[123]; rm -f "$here"/.concurrent-[123]
echo "# MemAvailable low over the three concurrent gates: $((low / 1024)) MiB"
