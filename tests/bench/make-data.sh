#!/bin/sh
# tests/bench/make-data.sh -- generate deterministic corpora in tests/bench/data/.
set -e
here=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
LISP="${LISP:-$HOME/repos/sbcl-512/run-sbcl.sh}"
[ -x "$LISP" ] || LISP=$(command -v sbcl || echo sbcl)
data="$here/data"
mkdir -p "$data"
"$LISP" --noinform --no-userinit --non-interactive --load "$here/make-data.cl" -- "$data"
ls -lh "$data"
