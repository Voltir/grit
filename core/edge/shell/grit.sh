#!/usr/bin/env bash
# grit's machine client: this machine's capacity, admitted by the grit processes serving it. It
# lives in the admissions directory, beside `token` and `listening/`, whose entries each hold a
# listener's `host:port`; grit rewrites it each time it starts serving.
#
#   grit machine admit --as <name> -- <command> [<arg>…]
#       runs <command> once it is admitted to its capacity, as `<name> <arg>…` matches a line of
#       .grit/requests in the root of the git checkout holding <command> (else in its directory), holding its share until it ends, and exits with
#       its status; 75 when it is refused. With no listener answering, or an answer it does not
#       know, it says why and runs the command unadmitted. The command sees GRIT_ADMITTED=1, and
#       when admitted GRIT_ADMITTED_CPUS, the cores admitted (its request cut to the machine). A launcher calls this only when
#       GRIT_ADMITTED is unset, so `GRIT_ADMITTED=1 ./mill …` runs a build without asking.
#   grit machine capacity
#       prints the machine's standing.
#
# Needs bash 5, curl and jq; git, when present, finds a checkout's root.

set -uo pipefail

here=${BASH_SOURCE[0]%/*}
# Seconds with no line, before admitted, after which the listener counts as stopped: five of its
# 2 s beats, so a listener slowed by load is not taken for gone. GRIT_ADMIT_SILENCE overrides it,
# for tests.
silence=${GRIT_ADMIT_SILENCE:-10}

say() {
  printf 'grit: %s\n' "${1//[[:cntrl:]]/?}" >&2
}

usage() {
  say "usage: grit machine admit --as <name> -- <command> [<arg>…] | grit machine capacity"
  exit 64
}

# The command, unadmitted, saying why when there is a why.
unadmitted() {
  if [ -n "$1" ]; then
    say "$1; running unadmitted"
  fi
  shift
  GRIT_ADMITTED=1 exec "$@"
}

# curl's config, read through a pipe, so the token is never on a command line.
config() {
  printf 'header = "Authorization: Bearer %s"\n' "$(cat "$here/token")"
}

addresses() {
  local entry
  for entry in "$here"/listening/*; do
    [ -f "$entry" ] && head -n 1 "$entry"
  done
}

capacity() {
  local address
  [ -r "$here/token" ] || { say "no grit admits builds on this machine"; exit 1; }
  while read -r address; do
    if curl -sf --connect-timeout 2 --config <(config) "http://$address/command/machine_capacity"; then
      echo
      exit 0
    fi
  done < <(addresses)
  say "no grit admits builds on this machine"
  exit 1
}

admit() {
  if [ "${1-}" != --as ] || [ -z "${2-}" ] || [ "${3-}" != -- ] || [ -z "${4-}" ]; then
    usage
  fi
  local name=$2
  shift 3
  local dir
  dir=$(cd "$(dirname -- "$1")" && pwd -P) || unadmitted "\`$1\`'s directory does not resolve" "$@"
  # The checkout's root, whose .grit/requests names the command, when git finds one.
  local root
  if root=$(git -C "$dir" rev-parse --show-toplevel 2>/dev/null); then
    dir=$root
  fi
  [ -r "$here/token" ] || unadmitted "no grit admits builds on this machine" "$@"
  local body
  # The words NUL-separated on stdin, so none is read as one of jq's options.
  body=$(printf '%s\0' "$name" "${@:2}" |
    jq -cRs --arg dir "$dir" '{v: 1, dir: $dir, argv: split("\u0000")[:-1]}') ||
    unadmitted "the request could not be written" "$@"
  local address fd line answered waited="" addresses
  # Read whole before any is asked, so the command keeps this script's stdin.
  mapfile -t addresses < <(addresses)
  for address in "${addresses[@]}"; do
    # curl the substitution's only process, so `$!` is curl and stopping it closes the connection.
    exec {fd}< <(exec curl -sN --connect-timeout 2 --config <(config) \
      -H 'Content-Type: application/json' --data-binary "$body" \
      "http://$address/command/machine_admit")
    local curl=$!
    answered=""
    while true; do
      line=""
      local got=0
      IFS= read -r -t "$silence" -u "$fd" line || got=$?
      if [ "$got" -ne 0 ]; then
        if [ "$got" -gt 128 ]; then
          exec {fd}<&-
          kill "$curl" 2>/dev/null
          wait "$curl"
          unadmitted "the listener at $address stopped answering" "$@"
        fi
        # The end; a last line with no newline, as an error's body may be, is read too.
        [ -n "$line" ] || break
      fi
      answered=yes
      case $line in
        "waiting "*)
          # Said at the first, then about once a minute.
          if [ -z "$waited" ] || [ $((SECONDS - waited)) -ge 60 ]; then
            say "${line#waiting } (GRIT_ADMITTED=1 before the command runs it now, unadmitted)"
            waited=$SECONDS
          fi
          ;;
        "admitted "*)
          local cores=${line#admitted }
          # In the background, so a TERM or HUP to this script can be passed on: with this
          # script's stdin (a background command's is otherwise /dev/null), and INT and QUIT not
          # ignored (they otherwise are), so a terminal's ^C reaches it as it reaches this script,
          # which only goes on waiting.
          local in
          exec {in}<&0
          (
            trap - INT QUIT
            GRIT_ADMITTED=1 GRIT_ADMITTED_CPUS=$cores exec "$@"
          ) <&"$in" {fd}<&- {in}<&- &
          local child=$!
          exec {in}<&-
          trap 'kill -TERM "$child" 2>/dev/null' TERM
          trap 'kill -HUP "$child" 2>/dev/null' HUP
          trap ':' INT QUIT
          local status
          # A trapped signal ends `wait` early; wait again until the command has ended.
          while true; do
            wait "$child"
            status=$?
            kill -0 "$child" 2>/dev/null || break
          done
          exec {fd}<&-
          kill "$curl" 2>/dev/null
          wait "$curl"
          exit "$status"
          ;;
        unrequested)
          exec {fd}<&-
          unadmitted "" "$@"
          ;;
        "unavailable "*)
          exec {fd}<&-
          unadmitted "${line#unavailable }" "$@"
          ;;
        "refused "*)
          say "${line#refused } GRIT_ADMITTED=1 before the command runs it unadmitted."
          exit 75
          ;;
        *)
          exec {fd}<&-
          unadmitted "the listener at $address answered \`$line\`" "$@"
          ;;
      esac
    done
    exec {fd}<&-
    wait "$curl"
    local ended=$?
    # 7: nothing listens at the address; try the next.
    if [ -n "$answered" ] || [ "$ended" != 7 ]; then
      unadmitted "the listener at $address answered nothing (curl $ended)" "$@"
    fi
  done
  unadmitted "no grit admits builds on this machine" "$@"
}

case "${1-} ${2-}" in
  "machine admit") shift 2; admit "$@" ;;
  "machine capacity") capacity ;;
  *) usage ;;
esac
