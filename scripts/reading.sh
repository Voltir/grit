#!/usr/bin/env bash
# Reads what one build costs: its peak memory, CPU and wall time, in a transient cgroup scope.
#
#   scripts/reading.sh <repo-dir> <grit|kalandra> <tier> <jobs> <rep>
#
# tier: warm | clean | tests | gate | it. Prints one TSV line per run on stdout:
#   repo tier jobs rep peak_mib anon_peak_mib cpu_s wall_s rc pg_peak_mib pg_anon_mib idle_mib idle_anon_mib
# peak_mib is the scope's memory.peak over the whole scope (warm-up included), which counts the
# page cache the build's writes charge to it; anon_peak_mib is memory.stat's anon sampled each
# second over the measured command alone. cpu_s and wall_s cover the measured command alone.
# pg_* (it only) is the throwaway test Postgres container's cgroup: memory.peak (page cache of its
# data files included), and anon plus shmem (shared_buffers) sampled.
# idle_* (gate only): the scope's memory.current and anon 60 s after the gate, no client running.
#
# The scope holds the Mill daemon, its compile worker and every forked JVM: the daemon is shut
# down before the scope starts, so the scope's first call starts it. A warm tier first warms the
# daemon inside the scope (an edit, and a compile of the edited module), then measures after a
# second edit. Edits prepend comment lines to one source, so line numbers move and the bytecode
# changes, and every downstream module's tests rerun; the source is restored after the run. The
# measured edit prepends 1 + a run counter's lines, never a count an earlier run used, else
# Mill's cache would find the same inputs and skip the work. A
# clean compile uses a fresh MILL_OUTPUT_DIR in place of `./mill clean`, so the shared out/ stays.
set -uo pipefail
dir=$1 repo=$2 tier=$3 jobs=$4 rep=$5
cd "$dir" || exit 2
cg=/sys/fs/cgroup/user.slice/user-$UID.slice/user@$UID.service/app.slice
unit=reading-$repo-$tier-j$jobs-r$rep-$(date +%s)
here=$(cd "$(dirname "$0")" && pwd)
logdir=${READING_LOGS:-$here/../readings/logs}
mkdir -p "$logdir"
log=$logdir/$unit.log

case "$repo:$tier" in
  grit:warm)     file=core/core/src/provider/TokenEstimator.scala warm="./mill grit.core.compile" cmd="./mill grit.core.compile" ;;
  grit:tests)    file=extensions/host/src/machine/LocalAdmissions.scala warm="./mill grit.host.compile" cmd="scripts/check grit.host" ;;
  grit:gate)     file=core/core/src/provider/TokenEstimator.scala warm="./mill grit.core.compile" cmd="scripts/check" ;;
  grit:it)       file="" warm="./mill grit.core.compile" cmd="scripts/check --it" ;;
  grit:clean)    file="" warm="" cmd="./mill __.compile" ;;
  kalandra:warm) file=src/kalandra/main/Main.scala warm="./mill compile" cmd="./mill compile" ;;
  kalandra:tests) file=src/kalandra/main/Main.scala warm="./mill compile" cmd="./mill test" ;;
  kalandra:clean) file="" warm="" cmd="./mill __.compile" ;;
  *) echo "reading: no tier $repo:$tier" >&2; exit 2 ;;
esac

./mill shutdown >/dev/null 2>&1
edit() { # n: prepend n comment lines to $file, over its committed text
  git checkout -q -- "$file"
  local i
  for ((i = 0; i < $1; i++)); do sed -i "1i // reading $1" "$file"; done
}
seqf=$logdir/.seq
seq=$(( $(cat "$seqf" 2>/dev/null || echo 0) + 1 )); echo "$seq" > "$seqf"
outdir=""
if [ "$tier" = clean ]; then outdir=$dir/out-reading-clean; rm -rf "$outdir"; fi

# The scope's body: warm up, then mark the measured command's start and end in files the
# sampler and this script read.
marks=$(mktemp -d)
body=$(cat <<EOF
set -u
cd "$dir"
export GRIT_ADMITTED_CPUS=$jobs
$( [ -n "$outdir" ] && echo "export MILL_OUTPUT_DIR=$outdir" )
$( [ -n "$file" ] && echo "$(declare -f edit); file=$file; edit 1" )
$( [ -n "$warm" ] && echo "$warm >/dev/null 2>&1" )
$( [ -n "$file" ] && echo "edit $((seq + 1))" )
grep usage_usec "$cg/$unit.scope/cpu.stat" | cut -d' ' -f2 > "$marks/cpu0"
date +%s.%N > "$marks/t0"
$cmd
echo \$? > "$marks/rc"
date +%s.%N > "$marks/t1"
grep usage_usec "$cg/$unit.scope/cpu.stat" | cut -d' ' -f2 > "$marks/cpu1"
EOF
)

# Sampler: the scope's anon, and any it container's anon and peak, each second while measuring.
(
  amax=0 pmax=0 panon=0
  while [ ! -e "$marks/t1" ]; do
    if [ -e "$marks/t0" ] && [ -r "$cg/$unit.scope/memory.stat" ]; then
      a=$(awk '$1=="anon"{print $2}' "$cg/$unit.scope/memory.stat"); [ "${a:-0}" -gt "$amax" ] && amax=$a
      for c in $(docker ps -q --no-trunc --filter label=grit.it.pid 2>/dev/null); do
        d=/sys/fs/cgroup/system.slice/docker-$c.scope
        p=$(cat "$d/memory.peak" 2>/dev/null || echo 0); [ "$p" -gt "$pmax" ] && pmax=$p
        a=$(awk '$1=="anon"||$1=="shmem"{s+=$2}END{print s+0}' "$d/memory.stat" 2>/dev/null); [ "${a:-0}" -gt "$panon" ] && panon=$a
      done
    fi
    sleep 1
  done
  echo "$amax $pmax $panon" > "$marks/samples"
) &
sampler=$!

systemd-run --user --scope --quiet --unit="$unit" -p MemoryAccounting=yes -p CPUAccounting=yes \
  bash -c "$body" >"$log" 2>&1
wait "$sampler"
peak=$(cat "$cg/$unit.scope/memory.peak" 2>/dev/null || echo 0)
idle="" idle_anon=""
if [ "$tier" = gate ]; then
  sleep 60
  idle=$(( $(cat "$cg/$unit.scope/memory.current" 2>/dev/null || echo 0) / 1048576 ))
  idle_anon=$(( $(awk '$1=="anon"{print $2}' "$cg/$unit.scope/memory.stat" 2>/dev/null || echo 0) / 1048576 ))
fi
( [ -n "$outdir" ] && export MILL_OUTPUT_DIR=$outdir; ./mill shutdown >/dev/null 2>&1 )
systemctl --user stop "$unit.scope" 2>/dev/null
[ -n "$file" ] && git checkout -q -- "$file"
[ -n "$outdir" ] && rm -rf "$outdir"
read -r amax pmax panon < "$marks/samples"
cpu=$(awk -v a="$(cat "$marks/cpu0")" -v b="$(cat "$marks/cpu1")" 'BEGIN{printf "%.1f", (b-a)/1e6}')
wall=$(awk -v a="$(cat "$marks/t0")" -v b="$(cat "$marks/t1")" 'BEGIN{printf "%.1f", b-a}')
mib() { echo $(( ${1:-0} / 1048576 )); }
pg="" pga=""
[ "$tier" = it ] && pg=$(mib "$pmax") pga=$(mib "$panon")
printf '%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\n' "$repo" "$tier" "$jobs" "$rep" \
  "$(mib "$peak")" "$(mib "$amax")" "$cpu" "$wall" "$(cat "$marks/rc")" "$pg" "$pga" "$idle" "$idle_anon"
rm -rf "$marks"
