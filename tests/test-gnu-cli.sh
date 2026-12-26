#!/bin/bash
# tests/test-gnu-cli.sh -- CLI parity harness for sed against GNU sed.
#
#   BIN=/dir/with/our/binaries tests/test-gnu-cli.sh

BIN=${BIN:-$(cd "$(dirname "$0")/../bin" && pwd)}
GNU_BIN=${GNU_BIN:-}

dir=$(mktemp -d)
trap 'rm -rf "$dir"' EXIT
cd "$dir"

printf 'alpha beta\ngamma delta\n123 foo45bar baz\n\nlast line\n' > sample.txt
printf 'row1\npartA\0row2\npartB\0' > nul.bin
printf 'café Café CAFÉ naïve\n' > utf8.txt
printf 'INC_LINE_1\nINC_LINE_2\n' > inc.txt
: > empty

pass=0
fail=0

nofooter() { LC_ALL=C sed '/^GNU sed home page:/,$d' | LC_ALL=C sed '/^Report bugs /,$d' | LC_ALL=C sed '${/^$/d}'; }
gnu() { "${GNU_BIN:+$GNU_BIN/}sed" "$@" | nofooter; return "${PIPESTATUS[0]}"; }

check() {   # check LOCALE STDIN-FILE ARGS...
  local loc=$1 in=$2; shift 2
  LC_ALL=$loc gnu "$@" < "$in" > g.out 2> g.err; local gr=$?
  (LC_ALL=$loc exec -a "sed" "$BIN/lsed" "$@") < "$in" 2> l.err | nofooter > l.out
  local lr=${PIPESTATUS[0]}
  if cmp -s g.out l.out && cmp -s g.err l.err && [ "$gr" = "$lr" ]; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1))
    echo "DIFF [$loc]: $* < $in  (rc gnu=$gr ours=$lr)"
    diff <(cat g.err; head -c 200 g.out | od -c | head -3) \
         <(cat l.err; head -c 200 l.out | od -c | head -3) | head -6 | sed 's/^/    /'
  fi
}

check_args() {  # check_args LOCALE ARGS...
  local loc=$1; shift
  LC_ALL=$loc gnu "$@" > g.out 2> g.err; local gr=$?
  (LC_ALL=$loc exec -a "sed" "$BIN/lsed" "$@") 2> l.err | nofooter > l.out
  local lr=${PIPESTATUS[0]}
  if cmp -s g.out l.out && cmp -s g.err l.err && [ "$gr" = "$lr" ]; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1))
    echo "DIFF [$loc args]: $*  (rc gnu=$gr ours=$lr)"
  fi
}

check_err() {  # check_err LOCALE STDIN-FILE ARGS...
  local loc=$1 in=$2; shift 2
  LC_ALL=$loc gnu "$@" < "$in" > g.out 2> g.err; local gr=$?
  (LC_ALL=$loc exec -a "sed" "$BIN/lsed" "$@") < "$in" 2> l.err | nofooter > l.out
  local lr=${PIPESTATUS[0]}
  sed -i -E 's/^sed: -e expression #[0-9]+, char [0-9]+: /sed: /' g.err
  if cmp -s g.out l.out && cmp -s g.err l.err && [ "$gr" = "$lr" ]; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1))
    echo "DIFF [$loc err]: $* < $in  (rc gnu=$gr ours=$lr)"
    diff -u g.err l.err | head -6
  fi
}

# --- Basic, help & option forms ---
check C sample.txt 's/alpha/OMEGA/g'
check C empty 'p'
check C sample.txt --help
check C sample.txt -n '1,2p'
check C sample.txt -n '$p'
check C sample.txt -E 's/(foo|bar)+/X/g'
check C sample.txt -r 's/[0-9]+/NUM/g'
check C sample.txt --posix -e 's/[0-9][0-9]*/NUM/'
printf 's/alpha/A/\ns/delta/D/\n' > prog.sed
check C sample.txt -f prog.sed
check C sample.txt -u 's/beta/BETA/'

# --- s/// variants, brackets, s///Ng, charset-run, backrefs ---
check C sample.txt 's/a/XY/gI'
check C sample.txt 's/a/X/2g'
check C sample.txt 's/a/X/2'
check C sample.txt -E 's/[a-z]+/Z/g'
check C sample.txt -E 's/[[:digit:]]+/N/g'
check C sample.txt 's/[^ ]+/W/g'
check C sample.txt -E 's/([a-z]+) ([a-z]+)/\2:\1/'
printf 'a]b/c\n' > br.txt
check C br.txt 's/[]/]/X/g'
check C br.txt 's/[^]/]/X/g'

# --- Addresses, ranges, hold space, branching, r/w/l, y/// ---
check C sample.txt '2,4s/a/A/g'
check C sample.txt '4,2s/a/A/g'
check C sample.txt '1~2p'
check C sample.txt '/gamma/,+1d'
check C sample.txt '1{h;d};2{G}'
check C sample.txt '$!N;P;D'
check C sample.txt -n 'l 20'
check C sample.txt 'y/abcdefghijklmnopqrstuvwxyz/ABCDEFGHIJKLMNOPQRSTUVWXYZ/'
check C sample.txt '/foo/d'
check C sample.txt '/foo/!d'
check C sample.txt -n '/foo/p'
check C sample.txt "1r $dir/inc.txt"

# --- -z NUL delimiter & UTF-8 vs C locale ---
check C nul.bin -z 's/1\npart/ONE:/g'
check C nul.bin -z -n '/partB/p'
check C utf8.txt 's/café/X/gI'
check en_US.UTF-8 utf8.txt 's/café/X/gI'
check C utf8.txt -E 's/\w+/W/g'
check en_US.UTF-8 utf8.txt -E 's/\w+/W/g'
check en_US.UTF-8 utf8.txt 'y/éï/ei/'

# --- P trailing-delimiter edge case ---
printf 'abc' > no_nl.txt
check C no_nl.txt -n 'P'

# --- Multi-file -s vs continuous (including empty first file) ---
printf 'f1a\nf1b\n' > f1.txt
printf 'f2a\nf2b\n' > f2.txt
check_args C -n '$p' f1.txt f2.txt
check_args C -n '$p' empty f2.txt
check_args C -s -n '$p' f1.txt f2.txt

# --- In-place (-i on 0444 read-only file, -i.bak, symlink replacement) ---
printf 'hello alpha\n' > ro1.txt
printf 'hello alpha\n' > ro2.txt
chmod 0444 ro1.txt ro2.txt
"$BIN/lsed" -i 's/alpha/OMEGA/g' ro1.txt
/usr/bin/sed -i 's/alpha/OMEGA/g' ro2.txt
if cmp -s ro1.txt ro2.txt; then
  pass=$((pass + 1))
else
  fail=$((fail + 1))
  echo "DIFF [-i 0444 read-only]"
fi
cp sample.txt ip1.txt
cp sample.txt ip2.txt
"$BIN/lsed" -i.bak 's/alpha/BETA/g' ip1.txt
/usr/bin/sed -i.bak 's/alpha/BETA/g' ip2.txt
if cmp -s ip1.txt ip2.txt && cmp -s ip1.txt.bak ip2.txt.bak; then
  pass=$((pass + 1))
else
  fail=$((fail + 1))
  echo "DIFF [-i.bak]"
fi

# --follow-symlinks vs default symlink replacement (with zero hits too)
printf 'orig\n' > target1.txt
printf 'orig\n' > target2.txt
ln -s target1.txt sym1.txt
ln -s target2.txt sym2.txt
"$BIN/lsed" -i 's/NOHIT/X/' sym1.txt
/usr/bin/sed -i 's/NOHIT/X/' sym2.txt
if [ ! -L sym1.txt ] && [ ! -L sym2.txt ] && cmp -s sym1.txt sym2.txt; then
  pass=$((pass + 1))
else
  fail=$((fail + 1))
  echo "DIFF [-i symlink replace]"
fi

# GNU extensions: case escapes, 0,/re/, /M, F, v, e, s///e
check C sample.txt 's/\(alpha\) \(beta\)/\U\1 \L\2/'
check C sample.txt 's/[a-z]\+/\u&/g'
check C sample.txt 's/ALPHA/\L\u&/I'
check C sample.txt 's/alpha/\Uomega\E!/g'
check C sample.txt '0,/alpha/s/alpha/FIRST/'
check C sample.txt 'N;s/^/> /g'
check C sample.txt 'N;s/^/> /gm'
check C sample.txt '1F'
check C sample.txt '0~2F'
check C sample.txt -n '1p;$p'
check C sample.txt '$!d'
check C sample.txt '$!s/a/b/g'
check C sample.txt '3q'
check C sample.txt '/gamma/q'
check C sample.txt '/gamma/Q'
check C sample.txt -n '2~2p'
printf 'single\n' > oneline.txt
check C oneline.txt -n '1p;$p'
check C oneline.txt '$!d'
check C oneline.txt '$!s/single/NO/'
check C sample.txt 'v 4.0; s/alpha/ALPHA/'
check C sample.txt 'v 99.0'
check C sample.txt '1e echo hi'
check C sample.txt '1s/.*/echo replaced/e'
check C sample.txt --sandbox '1e echo hi'
check C sample.txt --posix '0,/alpha/p'

check_w() {
  local extra=$1 expr=$2
  # shellcheck disable=SC2086
  "$BIN/lsed" $extra "$expr w_ours.out" sample.txt > o1 2> e1; rc1=$?
  # shellcheck disable=SC2086
  /usr/bin/sed $extra "$expr w_gnu.out" sample.txt > o2 2> e2; rc2=$?
  if [ "$rc1" = "$rc2" ] && cmp -s o1 o2 && cmp -s w_ours.out w_gnu.out; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1))
    echo "DIFF [w $extra '$expr']: rc=($rc1 vs $rc2)"
  fi
}
check_w ""   "/gamma/w"
check_w "-n" "/gamma/w"
check_w ""   "/NEVERMATCH/w"
check_w ""   "s/alpha/X/w"
check_w "-n" "s/alpha/X/pw"
check_w "-n" "s/alpha/X/w"

check C sample.txt '/beta/,/delta/s/a/A/g'
check C sample.txt '/beta/,/delta/!s/a/A/'
check C sample.txt '/beta/,/delta/d'
check C sample.txt -n '/beta/,/delta/p'
check C sample.txt -s '/beta/,/delta/s/a/A/' sample.txt
check C sample.txt -s '$!N;P;D' sample.txt sample.txt sample.txt
check C sample.txt -n '1,2p'
check C sample.txt '2q 42'
check C sample.txt '99q 42'
check C sample.txt -n '99q 42'
check C sample.txt '1d;$d'
check C sample.txt '1,2d;$d'
check C sample.txt '1d'
check C sample.txt '$d'
check C oneline.txt '1d;$d'
check C sample.txt 's/[a-z]*a$/END/'
check C sample.txt -E 's/[a-z]*a$/END/'
check en_US.UTF-8 sample.txt 's/[a-z]*a$/END/'
check en_US.UTF-8 utf8.txt 's/[a-z]*a$/END/'
check C sample.txt '0~1F'
check C sample.txt -n '0~2F'

# no match begins inside a character
printf 'é — “q” z_1 ٣\n\302\240x\342\200\203y\n' > classes.txt
for e in 's/[[:punct:]]/X/' 's/[[:punct:]]/X/g' 's/\W/X/' 's/\W+/X/g' \
         's/\w+/<&>/g' 's/\S+/_/g' 's/([[:cntrl:]])/X/' '/[[:punct:]]/!d' \
         's/[[:lower:]]/X/' 's/[^[:alpha:]]/X/g'; do
  check C.UTF-8 classes.txt -E "$e"
done

# Numeric escapes, in the replacement and in the regexp.
for e in 's/a/\x41/' 's/a/\o101/' 's/a/\d066/' 's/a/\cA/' 's/a/\x4/' \
         's/a/[\a\f\r\v]/' 's/\x61/X/' 's/\x5e/X/' 's/\x2e/X/g' \
         's/a/\x26/' 's/a/\xg/'; do
  check C sample.txt "$e"
done

# Control and numeric escapes, in s, y and addresses.
printf 'a\at\tr\rf\fv\vz n\\b/c.d]e^f&g\034\nx\n' > ctl.txt
for e in 's/\a/Q/g' 's/\f/Q/g' 's/\r/Q/g' 's/\t/Q/g' 's/\v/Q/g' 's/\cI/Q/g' \
         's/[\a\f]/Q/g' 's/[\r\t\v]/Q/g' 's/[^\t\n]/Q/g' 's/[\\t]/Q/g' \
         's/[\x61-\x66]/Q/g' 's/[\d]/Q/g' 's/[a\x5d]/Q/g' 's/[\c]]/Q/g' \
         's/[\c\\]/Q/g' 's/g/\c\\/' 's/g/\c/' 's/[\x26]/Q/g' '/[\r]/d' \
         'y/\t\r/TR/' 'y/a/\x41/' 'y/n/\x5c/' 'y/\//\a/' 'y/x/\n/'; do
  check C ctl.txt "$e"
  check C.UTF-8 ctl.txt -E "$e"
done
for e in 's/[\t]/Q/g' 's/[\n]/Q/g' 's/[\x41]/Q/g'; do
  check C ctl.txt --posix "$e"
done
check C ctl.txt 's/d/\c\n/'

# The same escapes in the text of a, i and c.
for e in 'a x\ty\x5cz' $'a\\\n\\ty' 'i x\cIy\qz' 'c x\x41\d066\o103'; do
  check C ctl.txt "$e"
done
check C ctl.txt --posix $'a\\\nx\\ty'

# --debug shows the control characters of a regexp as escapes.
check C ctl.txt --debug 's/\a\f\v\r\t\cA\x7f/x/'

# y may map other bytes to the line ending, or from it.
check C ctl.txt 'y/\n/Z/'
check C ctl.txt -z 'y/\x00/Z/'

# Error messages: what GNU says, and where in the script.
for e in 'k' 's/a' 's/a/b' 's/a/b/q' 's/a/b/gg' 's/a/b/pp' 's/a/b/2 3' \
         's/a/b/0' '}' '{' '{p' 'y/abc/xy/' 'y/a/b' 'a' ':' 'r' 'w' '3,' \
         ',3' '/a' '/a/,' '0p' '0,5p' 'p;;p x' 'dp' '5,2!!p' 's/\(a/b/' \
         's/a\)/b/' 's/a/\1/' 's/\(a\)/\2/' 's/a\{2/b/' 'p extra' \
         '= x' 'l abc' '{p}x' 's/a/b/ w' 'y/a/b/x' '1,p' '/x/I,p' 'b foo' \
         'v 9.9' '\ppp'; do
  check C sample.txt "$e"
done
check C sample.txt -e p -e k
printf 'p\nk\n' > bad.sed
check C sample.txt -f bad.sed
check C sample.txt -e p -f bad.sed

# --debug: the program, then each cycle.
for e in 's/a/b/' '1d' '2,4p;$!N' '/a/,/e/{s/x/y/gI;p}' 'y/abc/xyz/' \
         'b end;:end' 'l 5;=;q5' '/a/I!d' '2,+1d;3,~2p' '0,/a/d' \
         's/a/B/;t;T' 'n' 'N;P;D' 'x' 'g' 'G' 'h;H' 'z' '=' 'F' 'p' 'P' 'd' \
         'q' 'Q' '1!G;h;$!d' '$!{N;N}' 'N;N;N' '2{p;p}' 's/a/X/g;s/./Y/2' \
         's/\(.\)\(x\)\?/[\1]/' 's/a/&&/' '1~2p' '$!N;l' '/b/{n;d}' \
         'a x' 'i x' 'c x' 'r inc.txt' 'w /dev/null' 's/a/b/w /dev/null' \
         's/\(a\)/\1x/2p' ':a;s/^.\{1,3\}$/&x/;ta' ':a;N;$!ba;s/\n/,/g' \
         '/b/{:l;s/b/B/;tl}' '2{h;d};${G}' 's/x*/-/g' 's/a/\n/'; do
  check C sample.txt --debug "$e"
  check C sample.txt --debug -n "$e"
done
check C sample.txt --debug -E 's/(a|b)+/X/g'
check C sample.txt --debug -s -n '$p' sample.txt
printf 'a\nb\nc\nd\ne\nf\n' > six.txt
# A range that starts at a line number the cycle read past with n or N.
for e in '2,4p;N' '2,3p;N' '2,/4/p;n' '2,4d;n' '3,5{p;N}' '2,+1p;N' '2,+0p;N' '4,+0p;d' '3,~2p'; do
  check C six.txt -n "$e"
  check C six.txt "$e"
done

# n and N at the end of a file go on into the next one; t forgets earlier s.
printf 'x\ny\n' > two.txt
printf 'nonl' > nonl.txt
for e in '$!N;s/\n/+/' 'N;N;s/\n/+/g' 'n;d' '$!N;P;D' 'N;l' 'N;N;N;N;N;N;N' \
         '$!N;F' 'a X' 's/a/Q/;N;t e;s/$/!/;:e' '$!{n;n}'; do
  check C sample.txt "$e" six.txt two.txt
  check C sample.txt -n "$e" six.txt two.txt
done
check C sample.txt 'N;s/\n/+/' six.txt empty two.txt
check C sample.txt '$!N;s/\n/+/' nonl.txt two.txt
check C sample.txt -s 'N;s/\n/+/' six.txt two.txt
check C sample.txt 's/a/Q/;n;t e;s/$/!/;:e' six.txt
check C sample.txt --debug 'N;P;D' six.txt two.txt

out=$("$BIN/lsed" --version); rc=$?
[ "$rc" = 0 ] && [[ "$out" == lsed* ]] && pass=$((pass + 1)) || {
  fail=$((fail + 1))
  echo "DIFF: lsed --version: rc=$rc '$out'"
}

echo "$pass checks passed, $fail failed"
[ "$fail" = 0 ]
