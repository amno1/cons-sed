#!/usr/bin/env bash
# Adapted from ~/repos/sed/ripgsed/tools/bench.sh to compare consutils sed
# (1-thread & auto multi-thread) against ripgsed (1-thread & auto multi-thread)
# on the exact same workloads and corpus using hyperfine (sub-ms resolution +
# memory_peak_resident) and GNU sed MD5 parity verification.
#
# Usage:
#   tests/bench/ripgsed-bench.sh
#   SIZE=5000000 BENCH_LOCALE=en_US.UTF-8 tests/bench/ripgsed-bench.sh
#   ONLY='y/' tests/bench/ripgsed-bench.sh
#   WITH_GNU=1 tests/bench/ripgsed-bench.sh

set -euo pipefail

HERE=$(cd "$(dirname "$0")" && pwd)
OURS=${OURS:-$(cd "$HERE/../../bin" && pwd)/sed}
RIPGSED=${RIPGSED:-$HOME/repos/sed/ripgsed/target/release/ripgsed}
GNU_SED=${GNU_SED:-/usr/bin/sed}

export LC_ALL=${BENCH_LOCALE:-C.UTF-8}
warmup=${WARMUP:-1}
runs=${RUNS:-5}
size=${SIZE:-1000000}
with_gnu=${WITH_GNU:-0}
contenders=${CONTENDERS:-"ours-1t ripgsed-1t ours ripgsed"}
if [ "$with_gnu" = 1 ] && [[ " $contenders " != *" gnu "* ]]; then
  contenders="gnu $contenders"
fi

if [ ! -x "$OURS" ]; then
  echo "ripgsed-bench.sh: OURS binary not executable: $OURS" >&2
  exit 2
fi
if [ ! -x "$RIPGSED" ]; then
  echo "ripgsed-bench.sh: RIPGSED binary not executable: $RIPGSED" >&2
  exit 2
fi
if ! "$GNU_SED" --version 2>/dev/null | head -n 1 | grep -q "GNU sed"; then
  echo "ripgsed-bench.sh: $GNU_SED is not GNU sed" >&2
  exit 2
fi
if ! command -v hyperfine >/dev/null 2>&1; then
  echo "ripgsed-bench.sh: hyperfine not found in PATH" >&2
  exit 2
fi

scratch=$(mktemp -d "${TMPDIR:-/dev/shm}/ripgsed-hf.XXXXXX")
trap 'rm -rf "$scratch"' EXIT

# Deterministic corpora matching ripgsed/tools/bench.sh verbatim.
awk -v n="$size" 'BEGIN {
  srand(42)
  split("INFO WARN ERROR DEBUG", lv, " ")
  split("alpha beta gamma delta epsilon zeta eta theta", w, " ")
  for (i = 1; i <= n; i++)
    printf "%d %s user=%s id=%d msg=%s %s %s\n", 1700000000 + i, lv[1 + int(rand() * 4)], w[1 + int(rand() * 8)], int(rand() * 100000), w[1 + int(rand() * 8)], w[1 + int(rand() * 8)], w[1 + int(rand() * 8)]
}' > "$scratch/log.txt"
head -c 20000000 "$scratch/log.txt" | tr '\n' ' ' > "$scratch/long.txt"; echo >> "$scratch/long.txt"
awk 'BEGIN { for (i = 1; i <= 2000000; i++) print i }' > "$scratch/nums.txt"

awk -v n=$((size / 2)) 'BEGIN {
  srand(7)
  split("エラー 警告 情報 デバッグ", lv, " ")
  split("こんにちは 世界 ユーザー 処理 完了 失敗 café naïve", w, " ")
  for (i = 1; i <= n; i++)
    printf "%d %s user=%s id=%d メッセージ=%s %s\n", 1700000000 + i, lv[1 + int(rand() * 4)], w[1 + int(rand() * 8)], int(rand() * 100000), w[1 + int(rand() * 8)], w[1 + int(rand() * 8)]
}' > "$scratch/jp.txt"

echo "# Config: LC_ALL=$LC_ALL SIZE=$size runner=hyperfine warmup=$warmup runs=$runs contenders=\"$contenders\""
echo "# OURS=$OURS"
echo "# RIPGSED=$RIPGSED"
echo ""

want_contender() {
  case " $contenders " in
    *" $1 "*) return 0 ;;
    *) return 1 ;;
  esac
}

if want_contender gnu; then
  printf '| workload | GNU (ms) | ours-1t (ms) | ripgsed-1t (ms) | 1t speedup | ours (ms) | ripgsed (ms) | MT speedup | ours RSS | ripgsed RSS | parity |\n|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---|\n'
else
  printf '| workload | ours-1t (ms) | ripgsed-1t (ms) | 1t speedup | ours (ms) | ripgsed (ms) | MT speedup | ours RSS | ripgsed RSS | parity |\n|---|---:|---:|---:|---:|---:|---:|---:|---:|---|\n'
fi

qwrap() {
  printf '%q ' "$@"
}

impl_cmd_prefix() {
  case "$1" in
    gnu)        printf 'env -u SED_THREADS -u RIPGSED_JOBS %q' "$GNU_SED" ;;
    ours-1t)    printf 'env -u RIPGSED_JOBS SED_THREADS=1 %q' "$OURS" ;;
    ours)       printf 'env -u SED_THREADS -u RIPGSED_JOBS %q' "$OURS" ;;
    ripgsed-1t) printf 'env -u SED_THREADS RIPGSED_JOBS=1 %q' "$RIPGSED" ;;
    ripgsed)    printf 'env -u RIPGSED_JOBS -u SED_THREADS %q' "$RIPGSED" ;;
  esac
}

verify_one() {
  local impl=$1 mode=$2; shift 2
  local prog rc=0 h=""
  unset SED_THREADS RIPGSED_JOBS
  case "$impl" in
    gnu)        prog="$GNU_SED" ;;
    ours-1t)    prog="$OURS"; export SED_THREADS=1 ;;
    ours)       prog="$OURS" ;;
    ripgsed-1t) prog="$RIPGSED"; export RIPGSED_JOBS=1 ;;
    ripgsed)    prog="$RIPGSED" ;;
  esac
  if [ "$mode" = stream ]; then
    local args=("$@")
    "$prog" "${args[@]}" > "$scratch/out" 2>/dev/null || rc=$?
    h=$(md5sum < "$scratch/out" | cut -c1-12)
  else
    mkdir -p "$scratch/inplace"
    rm -f "$scratch/inplace"/f*
    local files=() k
    for k in 1 2 3 4; do
      cp "$scratch/log.txt" "$scratch/inplace/f$k.txt"
      files+=("$scratch/inplace/f$k.txt")
    done
    "$prog" "$@" "${files[@]}" > /dev/null 2>/dev/null || rc=$?
    h=$(cat "$scratch/inplace"/f1.txt "$scratch/inplace"/f2.txt "$scratch/inplace"/f3.txt "$scratch/inplace"/f4.txt | md5sum | cut -c1-12)
  fi
  printf '%s %s\n' "$h" "$rc"
}

bench_hf() {
  local name=$1 mode=$2; shift 2
  if [ -n "${ONLY:-}" ] && [[ "$name" != *"$ONLY"* ]]; then
    return
  fi

  local -a impls=()
  local c
  for c in gnu ours-1t ripgsed-1t ours ripgsed; do
    want_contender "$c" && impls+=("$c")
  done
  [ "${#impls[@]}" -gt 0 ] || return 0

  # Verify MD5 parity vs GNU sed across all selected contenders.
  local gh grc parity="OK" mismatches=() impl h rc
  read -r gh grc <<< "$(verify_one gnu "$mode" "$@")"
  for impl in "${impls[@]}"; do
    [ "$impl" = gnu ] && continue
    read -r h rc <<< "$(verify_one "$impl" "$mode" "$@")"
    if [ "$rc" -ne "$grc" ] || [ "$h" != "$gh" ]; then
      mismatches+=("${impl}(rc=${rc})")
    fi
  done
  [ "${#mismatches[@]}" -gt 0 ] && parity="FAIL:${mismatches[*]}"

  # Build hyperfine invocation.
  local quoted_args hf_args=()
  quoted_args=$(qwrap "$@")
  hf_args=(--shell=bash --warmup "$warmup" --runs "$runs" --export-json "$scratch/hf.json")

  if [ "$mode" = inplace ]; then
    local f_list="" k
    for k in 1 2 3 4; do
      f_list+=" $(printf %q "$scratch/inplace/f$k.txt")"
    done
    local prep="mkdir -p $(printf %q "$scratch/inplace") && rm -f $(printf %q "$scratch/inplace")/f*"
    for k in 1 2 3 4; do
      prep+=" && cp $(printf %q "$scratch/log.txt") $(printf %q "$scratch/inplace/f$k.txt")"
    done
    hf_args+=(--prepare "$prep")
    for impl in "${impls[@]}"; do
      hf_args+=(-n "$impl" "$(impl_cmd_prefix "$impl") $quoted_args $f_list > /dev/null")
    done
  else
    local out_q
    out_q=$(printf %q "$scratch/out")
    for impl in "${impls[@]}"; do
      hf_args+=(-n "$impl" "$(impl_cmd_prefix "$impl") $quoted_args > $out_q")
    done
  fi

  hyperfine "${hf_args[@]}" >/dev/null 2>"$scratch/hf.err" || {
    cat "$scratch/hf.err" >&2
    exit 1
  }

  python3 - "$scratch/hf.json" "$name" "$parity" "$(want_contender gnu && echo 1 || echo 0)" <<'PY'
import json, sys

path, name, parity, show_gnu = sys.argv[1:5]
with open(path) as f:
    data = json.load(f)

res = {}
for item in data["results"]:
    s = item["summary"]
    med_s = s["time_wall_clock"]["median"]
    rss_b = s["memory_peak_resident"]["max"]
    res[item["name"]] = (med_s * 1000.0, rss_b / (1024.0 * 1024.0))

def fmt_ms(k):
    return f"{res[k][0]:.1f}" if k in res else "-"

def fmt_rss(k):
    return f"{res[k][1]:.0f} MiB" if k in res else "-"

def ratio(num_k, den_k):
    if num_k in res and den_k in res and res[den_k][0] > 0:
        return f"**{res[num_k][0] / res[den_k][0]:.2f}x**"
    return "-"

sp1 = ratio("ripgsed-1t", "ours-1t")
spm = ratio("ripgsed", "ours")

if show_gnu == "1":
    print(f"| {name} | {fmt_ms('gnu')} | {fmt_ms('ours-1t')} | {fmt_ms('ripgsed-1t')} | {sp1} | {fmt_ms('ours')} | {fmt_ms('ripgsed')} | {spm} | {fmt_rss('ours')} | {fmt_rss('ripgsed')} | {parity} |")
else:
    print(f"| {name} | {fmt_ms('ours-1t')} | {fmt_ms('ripgsed-1t')} | {sp1} | {fmt_ms('ours')} | {fmt_ms('ripgsed')} | {spm} | {fmt_rss('ours')} | {fmt_rss('ripgsed')} | {parity} |")
PY
}

row() {
  local name=$1 file=$2; shift 2
  bench_hf "$name" stream "$@" "$scratch/$file"
}

row_inplace() {
  local name=$1; shift
  bench_hf "$name" inplace "$@"
}

row 's/literal/X/g'            log.txt 's/alpha/X/g'
row 's/[0-9]+/N/g (ERE)'      log.txt -E 's/[0-9]+/N/g'
row 's/regex$/ anchored'       log.txt 's/[a-z]*a$/END/'
row '/ERROR/d'                 log.txt '/ERROR/d'
row '-n /user=beta.*id=1/p'    log.txt -n '/user=beta.*id=1/p'
row 'y/abc/xyz/'               log.txt 'y/abc/xyz/'
row 's/\(a\)\(b\)/\2\1/g'      log.txt 's/\(a\)\(l\)/\2\1/g'
row '$!N;P;D'                  nums.txt '$!N;P;D'
row 'sed -n 2000000p'          nums.txt -n '1000000p'
row 'one 20 MB line, s///g'    long.txt 's/alpha/X/g'
row 'UTF-8: s/ユーザー/U/g'     jp.txt 's/ユーザー/U/g'
row 'UTF-8: -E s/[0-9]+/N/g'  jp.txt -E 's/[0-9]+/N/g'
row 'UTF-8: s/\w+/<&>/g'       jp.txt 's/\w\+/<&>/g'
row 'UTF-8: s/[[:alpha:]]+/<&>/g' jp.txt 's/[[:alpha:]]\+/<&>/g'
row 'UTF-8: -E s/[[:alnum:]]+/X/g' jp.txt -E 's/[[:alnum:]]+/X/g'
row 'ASCII log: s/[[:alpha:]]+/<&>/g' log.txt 's/[[:alpha:]]\+/<&>/g'

row 'q: 500000q (quits half way)'      log.txt '500000q'
row 'q: /NEVERMATCH/q (never quits)'   log.txt '/NEVERMATCH/q'
row '$!s/alpha/X/'                      log.txt '$!s/alpha/X/'
row 'short ranges /ERROR/,/WARN/'      log.txt '/ERROR/,/WARN/s/alpha/X/'
row 'long ranges id=1234x..id=5678x'   log.txt '/id=1234[0-9] /,/id=5678[0-9] /s/alpha/X/'
row 'F every 1000th line'              log.txt '0~1000F'
row 'w: /ERROR/w file'                 log.txt "/ERROR/w $scratch/w1.out"
row 's/alpha/X/w file'                 log.txt "s/alpha/X/w $scratch/w2.out"

# Extra file arg precedes the final input file ($scratch/$file) when row() expands "$@".
bench_hf '-s $!s/alpha/X/ (2 files)'         stream -s '$!s/alpha/X/' "$scratch/log.txt" "$scratch/log.txt"
bench_hf '-s -n $p (2 files)'                stream -s -n '$p' "$scratch/log.txt" "$scratch/log.txt"
bench_hf '-s ranges /ERROR/,/WARN/ (2 files)' stream -s '/ERROR/,/WARN/s/alpha/X/' "$scratch/log.txt" "$scratch/log.txt"
row_inplace '-i s/alpha/X/g (4 files)'          -i 's/alpha/X/g'
row_inplace '-i $!s/alpha/X/ (4 files)'         -i '$!s/alpha/X/'
row_inplace '-i ranges /ERROR/,/WARN/ (4 files)' -i '/ERROR/,/WARN/s/alpha/X/'
row_inplace '-i.bak 1d;$d (4 files)'            -i.bak '1d;$d'

row "-n '\$p' (last line)"            log.txt -n '$p'
row "\$!d (last line)"                log.txt '$!d'
row "-n 1,10p (first lines)"         log.txt -n '1,10p'
row "-n 500000p (half way)"          log.txt -n '500000p'
row "-n '1p;\$p' (both ends)"         log.txt -n '1p;$p'
row "10q (quits at once)"            log.txt '10q'
row "-n 0~1000p (every 1000th)"      log.txt -n '0~1000p'
row "-n 2~7p (every 7th)"            log.txt -n '2~7p'
row 'y/a-z/A-Z/ (26 letters)'         log.txt 'y/abcdefghijklmnopqrstuvwxyz/ABCDEFGHIJKLMNOPQRSTUVWXYZ/'
