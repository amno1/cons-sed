#!/bin/bash
# tests/bench/bench-matrix.sh -- B1..B15 hyperfine + RSS benchmark harness comparing
# GNU sed, ripgsed, ripsed, and consutils sed (single-thread & multi-thread).
#
# Usage:
#   DATA_DIR=/dev/shm/consutils-sed-bench tests/bench/bench-matrix.sh
#   LOCALE=C SINK=devnull CASES="B1 B2 B3 B7 B8 B9 B11 B13" tests/bench/bench-matrix.sh
#
# Environment variables:
#   DATA_DIR   directory holding corpora from make-bench-data.sh
#   OUR_SED    path to consutils bin/sed
#   GNU_SED    path to GNU sed
#   RIPGSED    path to target/release/ripgsed
#   RIPSED     path to target/release/ripsed
#   LOCALE     C or en_US.UTF-8 (default: C)
#   SINK       devnull (/dev/null) or shm (/dev/shm/.../out.txt) (default: devnull)
#   WARMUP     hyperfine warmup runs (default: 1)
#   RUNS       hyperfine timed runs (default: 3)
#   CASES      space-separated subset of B1..B18 (default: all)
#   CONTENDERS space-separated subset of: gnu ours ours-1t ripgsed ripgsed-1t ripsed
#   RSS_CHECK  if 1, run /usr/bin/time -v summary per case (default: 1)

set -euo pipefail

HERE=$(cd "$(dirname "$0")" && pwd)
DATA_DIR=${DATA_DIR:-/dev/shm/consutils-sed-bench}
OUR_SED=${OUR_SED:-$(cd "$HERE/../../../bin" && pwd)/sed}
GNU_SED=${GNU_SED:-/usr/bin/sed}
RIPGSED=${RIPGSED:-$HOME/repos/sed/ripgsed/target/release/ripgsed}
RIPSED=${RIPSED:-$HOME/repos/sed/ripsed/target/release/ripsed}
LOCALE=${LOCALE:-C}
SINK=${SINK:-devnull}
WARMUP=${WARMUP:-1}
RUNS=${RUNS:-3}
CASES=${CASES:-"B1 B2 B3 B4 B5 B6 B7 B8 B9 B10 B11 B12 B13 B14 B15 B16 B17 B18"}
CONTENDERS=${CONTENDERS:-"ours ours-1t ripgsed ripsed"}
RSS_CHECK=${RSS_CHECK:-1}

WORK=$(mktemp -d "${TMPDIR:-/dev/shm}/sed-bench-work.XXXXXX")
trap 'rm -rf "$WORK"' EXIT

OUT_SINK=/dev/null
[ "$SINK" = shm ] && OUT_SINK="$WORK/out.txt"

want_case() {
  case " $CASES " in
    *" $1 "*) return 0 ;;
    *) return 1 ;;
  esac
}

want_contender() {
  case " $CONTENDERS " in
    *" $1 "*) return 0 ;;
    *) return 1 ;;
  esac
}

qwrap() {
  printf '%q ' "$@"
}

bench_pair_stream() {
  local cid=$1 label=$2 input=$3 rip_cmd=$4; shift 4
  want_case "$cid" || return 0
  [ -f "$input" ] || { echo "SKIP $cid: missing $input"; return 0; }
  local sed_args
  sed_args=$(qwrap "$@")
  local -a hy_args=()
  want_contender gnu     && hy_args+=(-n "gnu"     "LC_ALL=$LOCALE $GNU_SED $sed_args $(printf %q "$input") > $OUT_SINK")
  want_contender ours    && hy_args+=(-n "ours"    "LC_ALL=$LOCALE $OUR_SED $sed_args $(printf %q "$input") > $OUT_SINK")
  want_contender ours-1t && hy_args+=(-n "ours-1t" "LC_ALL=$LOCALE SED_THREADS=1 $OUR_SED $sed_args $(printf %q "$input") > $OUT_SINK")
  if [ -x "$RIPGSED" ]; then
    want_contender ripgsed    && hy_args+=(-n "ripgsed"    "LC_ALL=$LOCALE $RIPGSED $sed_args $(printf %q "$input") > $OUT_SINK")
    want_contender ripgsed-1t && hy_args+=(-n "ripgsed-1t" "LC_ALL=$LOCALE RIPGSED_JOBS=1 $RIPGSED $sed_args $(printf %q "$input") > $OUT_SINK")
  fi
  if [ -n "$rip_cmd" ] && [ -x "$RIPSED" ] && want_contender ripsed; then
    hy_args+=(-n "ripsed" "LC_ALL=$LOCALE $RIPSED $rip_cmd < $(printf %q "$input") > $OUT_SINK || [ \$? -eq 1 ]")
  fi
  [ "${#hy_args[@]}" -gt 0 ] || return 0

  echo ""
  echo "=================================================================="
  echo "$cid: $label  [LC_ALL=$LOCALE, sink=$OUT_SINK]"
  echo "=================================================================="
  hyperfine --shell=bash --warmup "$WARMUP" --runs "$RUNS" "${hy_args[@]}"

  if [ "$RSS_CHECK" = 1 ] && [ -x /usr/bin/time ]; then
    echo "--- Peak RSS (KB) ---"
    local i=0
    while [ "$i" -lt "${#hy_args[@]}" ]; do
      if [ "${hy_args[$i]}" = "-n" ]; then
        local lbl=${hy_args[$((i + 1))]}
        local cmd=${hy_args[$((i + 2))]}
        local rss
        rss=$(/usr/bin/time -v bash -c "$cmd" 2>&1 | awk -F: '/Maximum resident set size/{gsub(/ /,"",$2); print $2}' || echo "?")
        printf "  %-12s %s KB\n" "$lbl" "$rss"
        i=$((i + 3))
      else
        i=$((i + 1))
      fi
    done
  fi
}

LOGS="$DATA_DIR/logs-500m.txt"
UTF8="$DATA_DIR/utf8-200m.txt"
LONG="$DATA_DIR/longlines-100m.txt"

bench_pair_stream B1 "Sparse literal /g (~0.5% hits)" "$LOGS" "-p 'CRITICAL_ERR' 'FATAL_ERR'" \
  's/CRITICAL_ERR/FATAL_ERR/g'

bench_pair_stream B2 "Dense literal growing output" "$LOGS" "-p 'INFO' 'INFORMATION'" \
  's/INFO/INFORMATION/g'

if want_case B3 && [ -f "$LOGS" ]; then
  echo ""
  echo "=================================================================="
  echo "B3: Equal-length in-place (-i)  [LC_ALL=$LOCALE]"
  echo "=================================================================="
  prep="cp $(printf %q "$LOGS") $WORK/b3.txt"
  hy_b3=(--warmup "$WARMUP" --runs "$RUNS" --prepare "$prep")
  want_contender gnu     && hy_b3+=(-n "gnu"     "LC_ALL=$LOCALE $GNU_SED -i 's/WARN/FAIL/g' $WORK/b3.txt")
  want_contender ours    && hy_b3+=(-n "ours"    "LC_ALL=$LOCALE $OUR_SED -i 's/WARN/FAIL/g' $WORK/b3.txt")
  [ -x "$RIPGSED" ] && want_contender ripgsed && hy_b3+=(-n "ripgsed" "LC_ALL=$LOCALE $RIPGSED -i 's/WARN/FAIL/g' $WORK/b3.txt")
  [ -x "$RIPSED" ]  && want_contender ripsed  && hy_b3+=(-n "ripsed"  "cd $WORK && LC_ALL=$LOCALE $RIPSED --no-undo --no-gitignore -q --glob 'b3.txt' 'WARN' 'FAIL'")
  [ "${#hy_b3[@]}" -gt 6 ] && hyperfine --shell=bash "${hy_b3[@]}"
fi

if want_case B4 && [ -f "$LOGS" ]; then
  echo ""
  echo "=================================================================="
  echo "B4: Zero-match (-i skip + stdout)  [LC_ALL=$LOCALE]"
  echo "=================================================================="
  prep4="cp $(printf %q "$LOGS") $WORK/b4.txt"
  hy_b4=(--warmup "$WARMUP" --runs "$RUNS" --prepare "$prep4")
  want_contender gnu     && hy_b4+=(-n "gnu-i"     "LC_ALL=$LOCALE $GNU_SED -i 's/NO_SUCH_TOKEN_99/X/g' $WORK/b4.txt")
  want_contender ours    && hy_b4+=(-n "ours-i"    "LC_ALL=$LOCALE $OUR_SED -i 's/NO_SUCH_TOKEN_99/X/g' $WORK/b4.txt")
  [ -x "$RIPGSED" ] && want_contender ripgsed && hy_b4+=(-n "ripgsed-i" "LC_ALL=$LOCALE $RIPGSED -i 's/NO_SUCH_TOKEN_99/X/g' $WORK/b4.txt")
  [ -x "$RIPSED" ]  && want_contender ripsed  && hy_b4+=(-n "ripsed-i"  "cd $WORK && { LC_ALL=$LOCALE $RIPSED --no-undo --no-gitignore -q --glob 'b4.txt' 'NO_SUCH_TOKEN_99' 'X' || [ \$? -eq 1 ]; }")
  [ "${#hy_b4[@]}" -gt 6 ] && hyperfine --shell=bash "${hy_b4[@]}"
  bench_pair_stream B4 "Zero-match stdout" "$LOGS" "-p 'NO_SUCH_TOKEN_99' 'X'" 's/NO_SUCH_TOKEN_99/X/g'
fi

bench_pair_stream B5  "First-per-line literal (no /g)" "$LOGS" "-p --first ':' ' | '" 's/:/ | /'
bench_pair_stream B6  "Case-insensitive literal (/I)"  "$LOGS" "-p --case-insensitive 'critical_err' 'FATAL'" 's/critical_err/FATAL/gI'
bench_pair_stream B7  "Regex + capture group"          "$LOGS" "-p -e 'user_([0-9]+)' 'uid=\$1'" -E 's/user_([0-9]+)/uid=\1/g'
bench_pair_stream B8  "Greedy char-class replace"      "$LOGS" "-p -e '[0-9]+' 'N'" -E 's/[0-9]+/N/g'
bench_pair_stream B9  "Multi-literal alternation"      "$LOGS" "-p -e 'ERROR|WARN|FATAL' 'ALERT'" -E 's/ERROR|WARN|FATAL/ALERT/g'
bench_pair_stream B10 "Anchored delete (~5% hits)"       "$LOGS" "-p -d -e '^2026-12-06T12:00:0[0-2]'" '/^2026-12-06T12:00:0[0-2]/d'
bench_pair_stream B11 "Transliteration y///"           "$LOGS" "" 'y/abcdefghijklmnopqrstuvwxyz/ABCDEFGHIJKLMNOPQRSTUVWXYZ/'

if want_case B12 && [ -f "$LOGS" ]; then
  bench_pair_stream B12 "Line range 100k..500k s///" "$LOGS" "" '100000,500000s/INFO/LOG/g'
  bench_pair_stream B12 "Head 1,10p"                 "$LOGS" "" -n '1,10p'
  bench_pair_stream B12 "Tail \$p"                   "$LOGS" "" -n '$p'
fi

bench_pair_stream B13 "UTF-8 word regex \\w+" "$UTF8" "-p -e '\\w+' 'W'" -E 's/\w+/W/g'
bench_pair_stream B14 "Stateful serial N;P;D" "$LOGS" "" '$!N;P;D'

if want_case B15 && [ -d "$DATA_DIR/repo-10k" ]; then
  echo ""
  echo "=================================================================="
  echo "B15: Cold startup / small-file tree (-i)  [LC_ALL=$LOCALE]"
  echo "=================================================================="
  prep15="rm -rf $WORK/repo && cp -a $(printf %q "$DATA_DIR/repo-10k") $WORK/repo"
  hy_15=(--warmup "$WARMUP" --runs "$RUNS" --prepare "$prep15")
  want_contender gnu     && hy_15+=(-n "gnu"     "find $WORK/repo -type f -print0 | xargs -0 $GNU_SED -i 's/old_fn/new_fn/g'")
  want_contender ours    && hy_15+=(-n "ours"    "find $WORK/repo -type f -print0 | xargs -0 $OUR_SED -i 's/old_fn/new_fn/g'")
  [ -x "$RIPGSED" ] && want_contender ripgsed && hy_15+=(-n "ripgsed" "find $WORK/repo -type f -print0 | xargs -0 $RIPGSED -i 's/old_fn/new_fn/g'")
  [ -x "$RIPSED" ]  && want_contender ripsed  && hy_15+=(-n "ripsed"  "cd $WORK/repo && $RIPSED --no-undo --no-gitignore -q 'old_fn' 'new_fn'")
  [ "${#hy_15[@]}" -gt 6 ] && hyperfine --shell=bash "${hy_15[@]}"
fi

if [ -f "$LONG" ] && want_case B1; then
  bench_pair_stream B1 "Long-line chunking (100MB)" "$LONG" "-p 'CRITICAL_ERR' 'FATAL_ERR'" 's/CRITICAL_ERR/FATAL_ERR/g'
fi

bench_pair_stream B16 "4-group log reorder" "$LOGS" \
  "-p --first -e '^([0-9-]+T[0-9:]+Z) ([A-Z]+) ([0-9.]+) user_([0-9]+)' '\$2 \$4 \$3 \$1'" \
  -E 's/^([0-9-]+T[0-9:]+Z) ([A-Z]+) ([0-9.]+) user_([0-9]+)/\2 \4 \3 \1/'

bench_pair_stream B17 "Unprefilterable key=val" "$LOGS" \
  "-p -e '[a-z]+=[0-9]+' 'KV'" \
  -E 's/[a-z]+=[0-9]+/KV/g'

bench_pair_stream B18 "Alternation + IPv4 regex" "$LOGS" \
  "-p -e '(INFO|WARN|ERROR|FATAL) [0-9]+\.[0-9]+\.[0-9]+\.[0-9]+' 'LOG_IP'" \
  -E 's/(INFO|WARN|ERROR|FATAL) [0-9]+\.[0-9]+\.[0-9]+\.[0-9]+/LOG_IP/g'
