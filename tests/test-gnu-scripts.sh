#!/bin/bash
# tests/test-gnu-scripts.sh -- run many one-line scripts through GNU sed and
# ours, and compare standard output, standard error and the exit status.
#
#   BIN=/dir/with/our/binaries tests/test-gnu-scripts.sh

BIN=${BIN:-$(cd "$(dirname "$0")/../bin" && pwd)}
GNU=${GNU_SED:-/usr/bin/sed}

dir=$(mktemp -d)
trap 'rm -rf "$dir"' EXIT
cd "$dir"
printf 'hold\n' > hold.txt
pass=0
fail=0

# t INPUT ARGS...: INPUT is given to printf, then to both programs.
t() {
  local in=$1; shift
  local want got wc gc
  want=$(printf "$in" | LC_ALL=C bash -c 'exec -a sed "$0" "$@"' "$GNU" "$@" 2>&1); wc=$?
  got=$(printf "$in" | LC_ALL=C bash -c 'exec -a sed "$0" "$@"' "$BIN/lsed" "$@" 2>&1); gc=$?
  if [ "$want" = "$got" ] && [ "$wc" = "$gc" ]; then
    pass=$((pass + 1))
  else
    fail=$((fail + 1))
    echo "DIFF: $*"
    echo "  gnu($wc): $(echo "$want" | head -3 | tr '\n' '|')"
    echo "  our($gc): $(echo "$got" | head -3 | tr '\n' '|')"
  fi
}

A='a\nb\nc\nd\ne\nf\n'
t "$A" -n '2,4p'; t "$A" '2,+1d'; t "$A" '2,~4d'; t "$A" '0~2d'; t "$A" '1~3d'; t "$A" '0,/a/d'; t "$A" '/b/,/d/{s/$/!/}'
t "$A" '$!N;P;D'; t "$A" 'N;N;s/\n/,/g'; t "$A" -n '$='; t "$A" '2i\inserted'; t "$A" '2a appended'; t "$A" '2c\changed'
t "$A" 'y/abc/xyz/'; t "$A" -n 'l'; t "$A" '3q'; t "$A" '3Q'; t "$A" -n '/c/{p;q}'; t "$A" 's/./X/2'; t "$A" 's/[a-c]/&&/g'
t "hello world\n" 's/\(hello\) \(world\)/\2 \1/'; t "hello world\n" -E 's/(hello) (world)/\U\2\E \u\1/'; t "Hello\n" 's/hello/X/I'
t "a\nb\n" 'H;$!d;x;s/\n/,/g'; t "a\nb\nc\n" -n 'h;n;G;p'; t "a b\n" 's/ /\n/'; t "x\n" 's/x/a\tb/'
t "$A" 'T;s/a/X/'; t "$A" -s -n '$p' ; t "$A" 'z;s/^$/E/'; t "$A" '2{h;d};${G}'; t "$A" -z 's/\n/,/g'
t "a\nb\n" '1!G;h;$!d'; t "a\n" 's/a/b/w /dev/stdout'; t "a\nb\n" 'F'; t "a\n" 'e echo hi'; t "echo hi\n" 's/hi/yo/e'
t "a\n" -n '/a/{=;p}'; t "a\nb\n" '$!{N;s/\n/-/}'; t "a\n" 'v 4.2'; t "ab\n" 's/\(a\)\|b/[\1]/g' ; t "aaa\n" 's/a/b/3g'
t "a.b\n" 's/\./\n/' ; t "foo\n" -E 's/o{2}/0/'; t "foo\n" 's/o\+/0/'; t "foo bar\n" 's/\bb/B/'; t "foo bar\n" 's/\w\+/<&>/g'; t "a\n" 'r hold.txt' ; t "a\nb\n" 'R hold.txt'; t "a\nb\n" '1W /dev/stdout'
t "a\n" --posix 's/a/b/'; t "a\n" --debug 's/a/b/'; t "a\n" --sandbox 'w x'; t "a b\n" -E 's/(a|b)+/X/g'; t "a\n" -n -e p -e p; t "abc\n" 's/b*/X/g'; t "a\n" 's/a/\x41/'; t "a\n" 's/a/\o101/'; t "ab\n" 's/\(a\)\(b\)/\2\1/;s/./\L&/'

t "A\n" 's/\x41/b/'; t "A\n" 's/A/\d066/'; t "a\n" 's/a/\cA/'; t "#n\np\n" '#n
p'; t "a\nb\n" 'N;s/^b/X/M'; t "a\n" 's/a/b/;#comment'; t "a\n" '/a/ s//b/'; t "ab\n" 's/a\|b/X/g'; t "a\n" 'a\'; t "a\n" 'k'; t "a\n" 's/a'; t "a\n" '}' ; t "a\nb\n" '/a/,/b/!d'; t "a\n" -n '/A/Ip'; t "a\n" 'y/a/\n/'; t "a b\n" 's/\s/_/;s/\S/X/'; t "ab\n" 's/\(.\)\(.\)/\2\1/;s/\`a/Z/'; t "aXb\n" 's/x/-/i'; t "a\n" -E 's/a{1,2}?/X/'; t "a,b\n" 's/,/\
/'; t "tab\n" -n '/t/{p;p}'; t "x\n" -l 5 'l'; t "aaaaaaaaaa\n" -n 'l 5'

echo "$pass checks passed, $fail failed"
[ "$fail" = 0 ]
