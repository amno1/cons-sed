#!/bin/sh
# tests/bench/make-bench-data.sh -- Generate deterministic sed corpora in /dev/shm.
#
#   SCALE=1   -> full sizes (~500MB, ~200MB, ~100MB, 10k files, exact 4MB)
#   SCALE=0.01 -> fast small smoke corpus (~5MB, ~2MB, ~1MB, 100 files, 4MB)
set -e
here=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
LISP="${LISP:-$HOME/repos/sbcl-512/run-sbcl.sh}"
[ -x "$LISP" ] || LISP=$(command -v sbcl || echo sbcl)
DATA_DIR="${DATA_DIR:-/dev/shm/consutils-sed-bench}"
SCALE="${SCALE:-1}"
mkdir -p "$DATA_DIR"
"$LISP" --noinform --no-userinit --non-interactive \
  --load "$here/make-bench-data.cl" -- "$DATA_DIR" "$SCALE"
du -sh "$DATA_DIR"
ls -la "$DATA_DIR"
