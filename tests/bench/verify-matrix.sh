#!/bin/bash
# tests/bench/verify-matrix.sh -- Correctness gate across GNU sed, our sed,
# ripgsed, and ripsed on all B1..B15 benchmark workloads and page-aligned -z inputs.
#
# Usage:
#   DATA_DIR=/dev/shm/consutils-sed-bench tests/bench/verify-matrix.sh
#   LOCALES="C en_US.UTF-8" CASES="B1 B2 B11 exact4m" tests/bench/verify-matrix.sh

set -euo pipefail

HERE=$(cd "$(dirname "$0")" && pwd)
DATA_DIR=${DATA_DIR:-/dev/shm/consutils-sed-bench}
OUR_SED=${OUR_SED:-$(cd "$HERE/../../../bin" && pwd)/sed}
GNU_SED=${GNU_SED:-/usr/bin/sed}
RIPGSED=${RIPGSED:-$HOME/repos/sed/ripgsed/target/release/ripgsed}
RIPSED=${RIPSED:-$HOME/repos/sed/ripsed/target/release/ripsed}
LOCALES=${LOCALES:-"C en_US.UTF-8"}
CASES=${CASES:-"B1 B2 B3 B4 B5 B6 B7 B8 B9 B10 B11 B12 B13 B14 B15 B16 B17 B18 exact4m"}

TMP=$(mktemp -d "${TMPDIR:-/dev/shm}/sed-verify.XXXXXX")
trap 'rm -rf "$TMP"' EXIT

PASS=0
FAIL=0

want_case() {
  case " $CASES " in
    *" $1 "*) return 0 ;;
    *) return 1 ;;
  esac
}

hash_file() { sha256sum "$1" | awk '{print $1}'; }

check_stream_sed() {
  local cid=$1 loc=$2 input=$3; shift 3
  local g_out="$TMP/gnu.out" o_out="$TMP/out" h_gnu h_tool
  LC_ALL="$loc" "$GNU_SED" "$@" "$input" > "$g_out"
  h_gnu=$(hash_file "$g_out")

  for impl in our ripgsed; do
    local bin="$OUR_SED"
    [ "$impl" = ripgsed ] && bin="$RIPGSED"
    [ -x "$bin" ] || continue
    LC_ALL="$loc" "$bin" "$@" "$input" > "$o_out"
    h_tool=$(hash_file "$o_out")
    if [ "$h_gnu" = "$h_tool" ]; then
      PASS=$((PASS + 1))
    else
      echo "FAIL [$cid $loc $impl]: sha256 mismatch (gnu=$h_gnu $impl=$h_tool)"
      FAIL=$((FAIL + 1))
    fi
  done
}

check_ripsed_pipe() {
  local cid=$1 loc=$2 input=$3; shift 3
  [ -x "$RIPSED" ] || return 0
  local g_out="$TMP/gnu.out" r_out="$TMP/ripsed.out"
  LC_ALL="$loc" "$RIPSED" -p "$@" < "$input" > "$r_out"
  if cmp -s "$TMP/gnu.out" "$r_out"; then
    PASS=$((PASS + 1))
  else
    echo "FAIL [$cid $loc ripsed-pipe]: differs from GNU sed output"
    FAIL=$((FAIL + 1))
  fi
}

check_inplace_b3() {
  local loc=$1
  [ -f "$LOGS" ] || return 0
  cp "$LOGS" "$TMP/b3-gnu.txt"
  cp "$LOGS" "$TMP/b3-our.txt"
  LC_ALL="$loc" "$GNU_SED" -i 's/WARN/FAIL/g' "$TMP/b3-gnu.txt"
  LC_ALL="$loc" "$OUR_SED" -i 's/WARN/FAIL/g' "$TMP/b3-our.txt"
  if cmp -s "$TMP/b3-gnu.txt" "$TMP/b3-our.txt"; then
    PASS=$((PASS + 1))
  else
    echo "FAIL [B3-i $loc our]: in-place output differs from GNU sed"
    FAIL=$((FAIL + 1))
  fi
  rm -f "$TMP/b3-gnu.txt" "$TMP/b3-our.txt"
}

check_inplace_tree() {
  local loc=$1
  local src="$DATA_DIR/repo-10k"
  [ -d "$src" ] || return 0

  rm -rf "$TMP/r-gnu" "$TMP/r-our" "$TMP/r-ripg" "$TMP/r-rip"
  cp -a "$src" "$TMP/r-gnu"
  LC_ALL="$loc" find "$TMP/r-gnu" -type f -print0 | xargs -0 "$GNU_SED" -i 's/old_fn/new_fn/g'
  local h_gnu
  h_gnu=$(cd "$TMP/r-gnu" && find . -type f | LC_ALL=C sort | xargs sha256sum | sha256sum | awk '{print $1}')

  cp -a "$src" "$TMP/r-our"
  LC_ALL="$loc" sh -c 'LC_ALL="$1" "$2" -i "s/old_fn/new_fn/g" "$3"/file_*.c' _ "$loc" "$OUR_SED" "$TMP/r-our" 2>/dev/null || \
    LC_ALL="$loc" find "$TMP/r-our" -type f -print0 | xargs -0 "$OUR_SED" -i 's/old_fn/new_fn/g'
  local h_our
  h_our=$(cd "$TMP/r-our" && find . -type f | LC_ALL=C sort | xargs sha256sum | sha256sum | awk '{print $1}')
  [ "$h_gnu" = "$h_our" ] && PASS=$((PASS + 1)) || { echo "FAIL [B15 $loc our]"; FAIL=$((FAIL + 1)); }

  if [ -x "$RIPGSED" ]; then
    cp -a "$src" "$TMP/r-ripg"
    LC_ALL="$loc" find "$TMP/r-ripg" -type f -print0 | xargs -0 "$RIPGSED" -i 's/old_fn/new_fn/g'
    local h_ripg
    h_ripg=$(cd "$TMP/r-ripg" && find . -type f | LC_ALL=C sort | xargs sha256sum | sha256sum | awk '{print $1}')
    [ "$h_gnu" = "$h_ripg" ] && PASS=$((PASS + 1)) || { echo "FAIL [B15 $loc ripgsed]"; FAIL=$((FAIL + 1)); }
  fi

  if [ -x "$RIPSED" ]; then
    cp -a "$src" "$TMP/r-rip"
    (cd "$TMP/r-rip" && LC_ALL="$loc" "$RIPSED" --no-undo --no-gitignore -q 'old_fn' 'new_fn')
    local h_rip
    h_rip=$(cd "$TMP/r-rip" && find . -type f ! -name '*.ripsed.lock' | LC_ALL=C sort | xargs sha256sum | sha256sum | awk '{print $1}')
    [ "$h_gnu" = "$h_rip" ] && PASS=$((PASS + 1)) || { echo "FAIL [B15 $loc ripsed]"; FAIL=$((FAIL + 1)); }
  fi
}

LOGS="$DATA_DIR/logs-500m.txt"
UTF8="$DATA_DIR/utf8-200m.txt"
LONG="$DATA_DIR/longlines-100m.txt"
EX4M="$DATA_DIR/exact-4m.txt"
EX4Z="$DATA_DIR/exact-4m-nul.bin"

for loc in $LOCALES; do
  echo "=== Verifying locale LC_ALL=$loc ==="
  if [ -f "$LOGS" ]; then
    want_case B1 && { check_stream_sed B1 "$loc" "$LOGS" 's/CRITICAL_ERR/FATAL_ERR/g'; check_ripsed_pipe B1 "$loc" "$LOGS" 'CRITICAL_ERR' 'FATAL_ERR'; }
    want_case B2 && { check_stream_sed B2 "$loc" "$LOGS" 's/INFO/INFORMATION/g'; check_ripsed_pipe B2 "$loc" "$LOGS" 'INFO' 'INFORMATION'; }
    want_case B3 && { check_stream_sed B3 "$loc" "$LOGS" 's/WARN/FAIL/g'; check_inplace_b3 "$loc"; }
    want_case B4 && check_stream_sed B4 "$loc" "$LOGS" 's/NO_SUCH_TOKEN_99/X/g'
    want_case B5 && { check_stream_sed B5 "$loc" "$LOGS" 's/:/ | /'; check_ripsed_pipe B5 "$loc" "$LOGS" --first ':' ' | '; }
    want_case B6 && { check_stream_sed B6 "$loc" "$LOGS" 's/critical_err/FATAL/gI'; check_ripsed_pipe B6 "$loc" "$LOGS" --case-insensitive 'critical_err' 'FATAL'; }
    want_case B7 && { check_stream_sed B7 "$loc" "$LOGS" -E 's/user_([0-9]+)/uid=\1/g'; check_ripsed_pipe B7 "$loc" "$LOGS" -e 'user_([0-9]+)' 'uid=$1'; }
    want_case B8 && { check_stream_sed B8 "$loc" "$LOGS" -E 's/[0-9]+/N/g'; check_ripsed_pipe B8 "$loc" "$LOGS" -e '[0-9]+' 'N'; }
    want_case B9 && { check_stream_sed B9 "$loc" "$LOGS" -E 's/ERROR|WARN|FATAL/ALERT/g'; check_ripsed_pipe B9 "$loc" "$LOGS" -e 'ERROR|WARN|FATAL' 'ALERT'; }
    want_case B10 && {
      check_stream_sed B10d "$loc" "$LOGS" '/^2026-12-06T12:00:0[0-2]/d'
      check_stream_sed B10p "$loc" "$LOGS" -n '/CRITICAL/p'
    }
    want_case B11 && check_stream_sed B11 "$loc" "$LOGS" 'y/abcdefghijklmnopqrstuvwxyz/ABCDEFGHIJKLMNOPQRSTUVWXYZ/'
    want_case B12 && {
      check_stream_sed B12r "$loc" "$LOGS" '100000,500000s/INFO/LOG/g'
      check_stream_sed B12h "$loc" "$LOGS" -n '1,10p'
      check_stream_sed B12t "$loc" "$LOGS" -n '$p'
    }
    want_case B14 && check_stream_sed B14 "$loc" "$LOGS" '$!N;P;D'
    want_case B16 && {
      check_stream_sed B16 "$loc" "$LOGS" -E 's/^([0-9-]+T[0-9:]+Z) ([A-Z]+) ([0-9.]+) user_([0-9]+)/\2 \4 \3 \1/'
      check_ripsed_pipe B16 "$loc" "$LOGS" --first -e '^([0-9-]+T[0-9:]+Z) ([A-Z]+) ([0-9.]+) user_([0-9]+)' '$2 $4 $3 $1'
    }
    want_case B17 && {
      check_stream_sed B17 "$loc" "$LOGS" -E 's/[a-z]+=[0-9]+/KV/g'
      check_ripsed_pipe B17 "$loc" "$LOGS" -e '[a-z]+=[0-9]+' 'KV'
    }
    want_case B18 && {
      check_stream_sed B18 "$loc" "$LOGS" -E 's/(INFO|WARN|ERROR|FATAL) [0-9]+\.[0-9]+\.[0-9]+\.[0-9]+/LOG_IP/g'
      check_ripsed_pipe B18 "$loc" "$LOGS" -e '(INFO|WARN|ERROR|FATAL) [0-9]+\.[0-9]+\.[0-9]+\.[0-9]+' 'LOG_IP'
    }
  fi

  if [ -f "$UTF8" ] && want_case B13; then
    check_stream_sed B13 "$loc" "$UTF8" -E 's/\w+/W/g'
    check_stream_sed B13-fold "$loc" "$UTF8" 's/café/CAFÉ/gI'
  fi

  if [ -f "$LONG" ] && want_case B1; then
    check_stream_sed long-lit "$loc" "$LONG" 's/CRITICAL_ERR/FATAL_ERR/g'
    check_stream_sed long-re  "$loc" "$LONG" -E 's/user_([0-9]+)/uid=\1/g'
  fi

  if [ -f "$EX4M" ] && want_case exact4m; then
    check_stream_sed exact4m-1to1 "$loc" "$EX4M" 's/a/X/g'
    check_stream_sed exact4m-nul  "$loc" "$EX4Z" -z 's/alpha/OMEGA/g'
  fi

  want_case B15 && check_inplace_tree "$loc"
done

echo "Verification summary: PASS=$PASS FAIL=$FAIL"
[ "$FAIL" -eq 0 ]
