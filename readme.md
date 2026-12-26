# cons-sed

## About

A GNU `sed` clone written in Common Lisp and SBCL. The program is foremost meant
to be used as a library in Lisp programs and from repl, but you can also build a
1:1 binary and use it as a faster drop-in replacement, or as alternative sed.

For general information about the `sed` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Sed). For usage and command line options
see [the manual page](https://man7.org/linux/man-pages/man1/sed.1.html)
installed on your system or the [GNU
manual](https://www.gnu.org/software/sed/manual/sed.html).

## Differences from GNU

- `--debug` prints the canonical program and traces each cycle like GNU
  `sed` by running the general interpreter instead of the fast paths. With `-i`,
  the initial program listing goes to standard output while the per-cycle
  trace is written into the edited file.
- Error messages are in English only (GNU translates them), quote names with
  `'…'` in every locale, and escape non-ASCII/control bytes in diagnostics
  (such as `'\303\251'`).
- `--help` ends with this project's bug address, and `--version` names this
  port.

Anything else not listed is meant to work as in GNU `sed`; any other
discrepancy is a bug.

## Requirements

Linux on x86-64 and SBCL. All compiled SIMD and SWAR paths are selected at run
time via CPUID (or overridden with `CONS_RE_SIMD` / `CONS_RE_NO_SIMD=1`):
AVX-512 is available when built with the
`[sbcl-512](https://github.com/amno1/sbcl)` fork, stock SBCL on x86-64 uses
AVX2, and hosts or builds without SIMD use portable 64-bit SWAR on little-endian
machines (or scalar code otherwise).

You will need `conslib`, `cons-re`, and
[`character-classes`](https://github.com/amno1/character-classes) cloned next to
this directory, in the same parent, to build `cons-sed`.

## Building

The project is named `cons-sed`, but the command-line binary produced is named
`lsed`.

Run `make` to build `bin/lsed`. The file is a self-contained executable (~60 MB with
stock SBCL, ~74 MB with `sbcl-512`). bundling the SBCL runtime and needing
nothing else installed. It uses `~/repos/sbcl-512/run-sbcl.sh` when present,
and stock `sbcl` otherwise; `make LISP=/path/to/sbcl` picks another SBCL build.
`make generic` builds a portable `CONS_RE_NO_SIMD=1` binary (`bin/lsed-generic`),
and `make clean` removes built artifacts.

The build needs a larger heap than the program does and sets it automatically
(`COMPILE_DYNAMIC_SPACE_SIZE`, 2 GiB). The saved executable uses a heap of
`DYNAMIC_SPACE_SIZE`, 1 GiB, as the stack of the regexp matcher may take a
quarter of it on lines of millions of characters.

## Examples

From the command line, you can use `lsed` just like ordinary GNU `sed`:

```console
# Substitute
$ echo hello | lsed 's/l/L/g'
heLLo

# Print one line
$ printf 'a\nb\nc\n' | lsed -n 2p
b

# Delete lines
$ seq 5 | lsed '2,4d'
1
5

# Every other line
$ seq 6 | lsed '1~2d'
2
4
6

# Extended regexps and groups
$ echo ab | lsed -E 's/(a)(b)/\2\1/'
ba

# Edit a file in place, with a backup
$ echo x > f; lsed -i.bak 's/x/y/' f; cat f f.bak
y
x
```

## Use from the REPL and programmatically (as a Lisp function)

To use `cons-sed` as a library in Lisp programs or from the REPL, load the
system `cons-sed`. Everything used only by the command-line program (argument
parsing, help text, etc.) is excluded when you load it just as a library. The
package `sed` exports `sed`, `sed-string`, and the conditions `sed-script-error`
and `usage-error`. The command-line executable uses the system `cons-sed/cli`.

`sed:sed` is the command as a function. It takes the script and the files along
with keyword options corresponding to the long CLI options. Output is written to
`:stream` (defaulting to `*standard-output*`), and the function returns the exit
status.  `sed:sed-string` transforms an in-memory string (or octet vector) and
returns the result.

```lisp
(asdf:load-system "cons-sed")
(use-package :sed)

;; Substitute in a file
(sed "s/l/L/g" "tests/c.txt")
;; prints: HeLLo, worLd!
;; => 0

;; Print only the lines that changed
(sed "s/world/Lisp/p" "tests/c.txt" :quiet t)
;; prints: Hello, Lisp!
;; => 0

;; Several scripts, as several -e
(sed nil "tests/c.txt" :expression '("s/o/0/" "s/,//"))
;; prints: Hell0 world!
;; => 0

;; Extended regexps and groups
(sed "s/(l+)/<\\1>/" "tests/c.txt" :regexp-extended t)
;; prints: He<ll>o, world!
;; => 0

;; The result in a string
(with-output-to-string (s)
  (sed "s/Hello/Bye/" "tests/c.txt" :stream s))
;; => "Bye, world!\n"

;; Edit a file in place, with a backup (this changes tests/c.txt)
(sed "s/o/0/" "tests/c.txt" :in-place ".bak")
;; => 0

;; A string in, a string out
(sed-string "s/l/L/g" (format nil "hello~%"))
;; => "heLLo\n"
```

`sed` accepts the long CLI options as keywords without the leading dashes:
`:quiet`, `:regexp-extended`, `:expression`, `:file`, `:in-place`, `:separate`,
`:null-data`, `:posix`, `:sandbox`, and so on. Boolean flags take `t`;
`:in-place` takes `t` or a backup suffix string; `:expression` and `:file`
accept either a single item or a list. The `script` argument may be `nil` when
`:expression` or `:file` provides the script. An invalid option signals
`conslib.common:usage-error` rather than exiting the Lisp process.

Important note: `lsed` can be renamed to `sed` and used as a drop-in
replacement for GNU `sed` (subject to the minor differences listed above).
Because it uses multiple threads on large files (4 MiB and up) and across
multiple `-i`/`-s` files to maximize CPU and memory throughput, that may not be
desirable inside a parallel `make -j` build. You can restrict `lsed` to a
single thread by setting:

```sh
export SED_THREADS=1
```

## Performance

cons-sed combines multithreaded chunk processing, SIMD/SWAR-accelerated matching
and substitution kernels, and zero-copy I/O (mmap, pread, copy_file_range(2),
and writev(2)). On large-file throughput benchmarks it outperforms GNU sed and
every other sed-like tool in raw regular expression performance. I have tested
(ripgsed, ripsed, sd, red, and Suckless sbase sed). On tiny inputs (a few
kilobytes), C/Rust implementations have lower process startup latency (~1 ms
vs. ~3–4 ms for the SBCL image). If you know of another fast sed
implementation or spot errors in the tests or benchmarks, please let me know.

Benchmarks and saved results live in tests/bench/: 3x3-cli.lisp compares
cold CLI runs against GNU sed, 3x3-ripgsed.lisp compares against ripgsed,
3x3-sbase-result.txt and 3x3-utf8-result.txt record sbase and UTF-8
locale runs, and benchmark.cl / benchmark-ripgsed.cl run in-process REPL
benchmarks via trivial-benchmark.

## Testing

`tests/test-kernels.lisp` tests the SIMD/SWAR kernels, `tests/test-repl.lisp`
tests the Lisp API, and `tests/test-gnu-cli.sh` / `tests/test-gnu-scripts.sh`
compare output, diagnostics, and exit status with GNU `sed`.

```sh
make
make test
```
