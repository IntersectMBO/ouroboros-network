#!/usr/bin/env bash
# Runs mux-bucket-demo series on loopback: one server, X peers, optional tc
# emulation, both outputs kept per run, results as two tables.  From the
# repository root:
#
#   network-mux/demo/mux-bucket-demo.sh [OUTDIR]                       # the standard matrix
#   network-mux/demo/mux-bucket-demo.sh OUTDIR run NAME "SERVER ARGS" "CLIENT ARGS" ["TC QDISC"]
#   network-mux/demo/mux-bucket-demo.sh OUTDIR report NAME...          # tables from saved outputs
#
# Environment: PEERS (200) EB_MB (12) BUDGET (950, Mb/s) TC (1; set 0 to skip
# the runs that need `sudo tc` on lo).  tc runs change ALL loopback traffic
# while they last; the qdisc is removed after each run and on exit.
set -euo pipefail

OUT=${1:-/tmp/mux-bucket-demo}; mkdir -p "$OUT"
TC=${TC:-1}
PORT=6200
declare -a CLIENT_ROWS SERVER_ROWS
FAILED=()

# only a qdisc this run installed is removed; one already on lo is left alone
TC_SET=0
tc_clear() {
  if [ "$TC_SET" = 1 ]; then sudo tc qdisc del dev lo root 2>/dev/null || true; TC_SET=0; fi
}
tc_set() {
  local -a spec
  if [ -n "$1" ]; then read -r -a spec <<< "$1"; sudo tc qdisc add dev lo root "${spec[@]}"; TC_SET=1; fi
}
trap tc_clear EXIT

# "25% of peers complete at 5.13 s" -> 5.13; "never complete" -> -
quantile() { awk -v q="$1%" '$1 == q { print ($0 ~ /complete at/) ? $(NF-1) : "-"; exit }' "$2"; }

collect() {  # name -> appends one row to each table, from $OUT/name.{client,server}
  local name=$1 c="$OUT/$1.client" s="$OUT/$1.server" st="$OUT/$1.status"
  # a run counts if it was recorded as ended well and both sides wrote
  # their summaries; otherwise it gets no row and is reported as failed
  local why="" status=""
  if [ -f "$st" ]; then status=$(cat "$st"); fi
  if [ ! -f "$st" ]; then why="no status recorded"
  elif [ -z "$status" ]; then why="empty status"
  elif [ "$status" != ok ]; then why=$status
  elif ! grep -q 'inside 7 s:' "$c" 2>/dev/null; then why="no client summary"
  elif ! grep -q '^served:' "$s" 2>/dev/null; then why="no server summary"
  fi
  if [ -n "$why" ]; then
    echo "FAILED $name ($why); see $c and $s" >&2
    FAILED+=("$name ($why)")
    return
  fi
  local inside agg tx txidle grants mb wmean wmax tmean tmax pmean pmax notdone stalled
  inside=$(sed -n 's/.*inside 7 s: *\([0-9]*\) *\/ *\([0-9]*\).*/\1\/\2/p' "$c" | head -1)
  agg=$(sed -n 's/.*aggregate.*= *\([0-9.]*\) Mb\/s.*/\1/p' "$c" | head -1)
  tx=$(sed -n 's/.*tx stream: .*= *\([0-9.]*\) Mb\/s.*/\1/p' "$c" | head -1)
  txidle=$(sed -n 's/.*tx stream on the idle link.*= *\([0-9.]*\) Mb\/s.*/\1/p' "$c" | head -1)
  CLIENT_ROWS+=("$(printf '%-26s %9s %8s %8s %8s %8s %10s %8s %8s' "$name" "${inside:--}" \
      "$(quantile 25 "$c")" "$(quantile 50 "$c")" "$(quantile 75 "$c")" "$(quantile 95 "$c")" \
      "${agg:--}" "${tx:--}" "${txidle:--}")")
  # grants: 17800 (2401.6 MB); waited writable mean 0.10 ms max 8.81 ms; waited tokens mean 114.54 ms max 20109.52 ms
  read -r grants mb wmean wmax tmean tmax < <(awk '/^grants:/ { gsub(/[();]/, " "); print $2, $3, $8, $11, $16, $19; found = 1; exit }
                                                  END { if (!found) print "- - - - - -" }' "$s") || true
  # probes: 16296; round trip mean 1.46 ms max 115.47 ms
  read -r pmean pmax < <(awk '/^probes:/ { gsub(/;/, " "); print $6, $9; found = 1; exit }
                              END { if (!found) print "- -" }' "$s") || true
  notdone=$(awk '/^served:/ { print $4; exit }' "$s")
  # connections that did not complete: count, mean grants and MB absorbed before the gate closed
  stalled=$(awk '/^  conn +[0-9]+ \(/ { n++; g += $(NF-12); m += $(NF-10) }
                 END { if (n) printf "%d × %.0f grants, %.2f MB", n, g/n, m/n; else print "-" }' "$s")
  SERVER_ROWS+=("$(printf '%-26s %7s %8s %9s/%-9s %9s/%-9s %7s/%-8s %5s  %s' "$name" "$grants" "$mb" \
      "$wmean" "$wmax" "$tmean" "$tmax" "$pmean" "$pmax" "${notdone:--}" "$stalled")")
}

tables() {
  echo
  echo "peers (client side): completion quantiles in seconds; tx = the server's tx stream as received,"
  echo "during the EBs and then on the idle link (--linger)"
  printf '%-26s %9s %8s %8s %8s %8s %10s %8s %8s\n' run "inside 7s" "25%" "50%" "75%" "95%" "Mb/s" "tx Mb/s" "tx idle"
  printf '%s\n' "${CLIENT_ROWS[@]}"
  echo
  echo "server (egress bucket): waits and probe round trips in ms; n/c = connections not completed"
  printf '%-26s %7s %8s %19s %19s %16s %5s  %s\n' run grants MB "writable mean/max" "tokens mean/max" "probe mean/max" "n/c" "n/c conns (each)"
  printf '%s\n' "${SERVER_ROWS[@]}"
}

run() {  # name  "server args"  "client args"  ["tc qdisc spec"]  — the strings are split on spaces
  local name=$1 tc=${4:-}
  local -a sargs cargs
  read -r -a sargs <<< "$2"; read -r -a cargs <<< "$3"
  if [ -n "$tc" ] && [ "$TC" != 1 ]; then echo "skipping $name (TC=0)"; return; fi
  # the outputs are about to be overwritten: an earlier run's status no
  # longer describes them, and this one stands if the run is cut short
  echo "run did not finish" > "$OUT/$name.status"
  tc_clear; tc_set "$tc"
  PORT=$((PORT + 1))
  "$BIN" server --port "$PORT" "${sargs[@]}" > "$OUT/$name.server" 2>&1 &
  local spid=$!
  sleep 1.5
  local crc=0 src=0 stopped=0
  timeout 600 "$BIN" client --host 127.0.0.1 --port "$PORT" "${cargs[@]}" > "$OUT/$name.client" 2>&1 || crc=$?
  # the server ends with its clients; one still up a minute later is stopped
  for _ in $(seq 60); do kill -0 "$spid" 2>/dev/null || break; sleep 1; done
  if kill "$spid" 2>/dev/null; then stopped=1; fi
  wait "$spid" || src=$?
  tc_clear
  # a run whose client or server failed, or whose server had to be stopped,
  # measured nothing: it gets no row and the script fails at the end.
  # kept beside the logs, so a later report sees it too
  if [ "$crc" != 0 ] || [ "$src" != 0 ] || [ "$stopped" = 1 ]; then
    local why="client rc $crc, server rc $src"
    [ "$stopped" = 1 ] && why="$why, server stopped"
    echo "$why" > "$OUT/$name.status"
  else
    echo ok > "$OUT/$name.status"
  fi
  echo "done $name ($(date +%T))"
  collect "$name"
}

# the runs that failed, after the tables; the script's status
verdict() {
  if [ "${#FAILED[@]}" -gt 0 ]; then
    echo
    echo "runs that failed, with no row above:"
    printf '  %s\n' "${FAILED[@]}"
    return 1
  fi
}

case "${2:-}" in
  report) shift 2; for n in "$@"; do collect "$n"; done; tables; verdict; exit $? ;;
  run)    BIN=$(cabal list-bin network-mux:exe:mux-bucket-demo 2>/dev/null)
          run "$3" "$4" "$5" "${6:-}"; tables; verdict; exit $? ;;
esac
BIN=$(cabal list-bin network-mux:exe:mux-bucket-demo 2>/dev/null)
if [ "$TC" = 1 ] && ! sudo -n true 2>/dev/null; then
  echo "tc runs need passwordless sudo; set TC=0 to skip them" >&2; exit 1
fi

X=${PEERS:-200}; EB=${EB_MB:-12}; B=${BUDGET:-950}
S="--peers $X --eb-mb $EB"; C="--peers $X"
TBF="tbf rate ${B}mbit burst 2mb latency 100ms"; RTT="netem delay 33ms limit 100000"

run baseline_tbf        "$S --budget-mbps 0 --horizon 150"                                 "$C --horizon 150" "$TBF"
run equal_bucket        "$S --budget-mbps $B --lowat 131072 --horizon 150"                 "$C --horizon 150"
run strict_bucket       "$S --budget-mbps $B --lowat 131072 --order arrival --horizon 150" "$C --horizon 150"
run strict_lanes_off    "$S --budget-mbps $B --lowat 131072 --order arrival --lanes off --horizon 150" "$C --horizon 150"
run strict_tx100        "$S --budget-mbps $B --lowat 131072 --order arrival --tx-mbps 100 --horizon 150" "$C --horizon 150"
run strict_tx300        "$S --budget-mbps $B --lowat 131072 --order arrival --tx-mbps 300 --horizon 150" "$C --horizon 150"
run strict_tx1000_idle  "$S --budget-mbps $B --lowat 131072 --order arrival --tx-mbps 1000 --horizon 150" "$C --horizon 150 --linger 10"
run bucket_below_link   "$S --budget-mbps 300 --lowat 131072 --horizon 200"                "$C --horizon 200" "$TBF"
run stall_nolowat       "$S --budget-mbps $B --lowat 0 --sdu-timeout 30 --horizon 60"       "$C --stall 4 --horizon 60"
run stall_lowat         "$S --budget-mbps $B --lowat 131072 --sdu-timeout 30 --horizon 60"  "$C --stall 4 --horizon 60"
run rtt66_equal         "$S --budget-mbps $B --lowat 131072 --horizon 150"                 "$C --horizon 150" "$RTT"
run rtt66_strict        "$S --budget-mbps $B --lowat 131072 --order arrival --horizon 150" "$C --horizon 150" "$RTT"
run rtt66_single_lowat   "--peers 1 --eb-mb $EB --budget-mbps $B --lowat 131072 --horizon 60" "--peers 1 --horizon 60" "$RTT"
run rtt66_single_nolowat "--peers 1 --eb-mb $EB --budget-mbps $B --lowat 0 --horizon 60"      "--peers 1 --horizon 60" "$RTT"
tables
echo "outputs in $OUT"
verdict
