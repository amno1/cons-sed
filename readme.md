# cons-sed

## About

A GNU `sed` clone written in Common Lisp and SBCL. The project is called
`cons-sed` but the binary produced is `lsed`.

Everything not listed here is meant to work as in GNU `sed`; anything else that
differs is a bug. Visible differences:


## Differences from GNU

- `--debug` prints the canonical program and traces each cycle like GNU
  `sed`, and runs the general interpreter, not the fast paths. With `-i` the
  trace goes into the edited file.
- Error messages are in English only. GNU translates them.
- The commands, addresses, `s` flags and escapes (`\xHH`, `\oNNN`, `\dNNN`,
  `\cX`) match GNU `sed` 4.10, and so do the error messages with where in the
  script they happened. `tests/test-gnu-cli.sh` compares both with
  `/usr/bin/sed`.
- some messages show non-ASCII text as escapes such as `'\303\251'`.
- `--help` ends with this project's bug address
- `--version` names this port
- quote with `'…'` in every locale;

For general information about the `sed` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Sed). For usage and command line options
see [the manual page](https://man7.org/linux/man-pages/man1/sed.1.html)
installed on your system or the [GNU
manual](https://www.gnu.org/software/sed/manual/sed.html).

## Requirements

Linux on x86-64 and SBCL. All compiled SIMD and SWAR tiers are selected at run
time: AVX-512 is used with the `sbcl-512` fork, stock SBCL on x86-64 uses AVX2,
and builds without SIMD fall back to portable 64-bit SWAR on little-endian hosts
(or scalar code otherwise).

You will need `conslib`, `cons-re` and
[`character-classes`](https://github.com/amno1/character-classes) cloned next to
this directory, in the same parent, to build `cons-sed`.

## Building

`make` builds `bin/lsed`. The file is about 70 MB and is a self-contained
executable with the SBCL runtime and needs nothing else installed. It uses
`~/repos/sbcl-512/run-sbcl.sh` when present, and stock `sbcl` otherwise; `make
LISP=/path/to/sbcl` picks another sbcl build. `make clean` removes built
artifacts.

The build needs a larger heap than the program does, and sets it itself
(`COMPILE_DYNAMIC_SPACE_SIZE`, 2 GiB). The program is saved with a heap of
`DYNAMIC_SPACE_SIZE`, 256 MiB.

## Testing

`tests/test-kernels.lisp` tests the SIMD/SWAR kernels, `tests/test-repl.lisp`
tests the Lisp API, and `tests/test-gnu-cli.sh` / `tests/test-gnu-scripts.sh`
compare output, diagnostics, and exit status with GNU sed. Under
`tests/bench/`, `3x3-cli.lisp` benchmarks cold CLI SIMD paths against GNU sed,
`3x3-ripgsed.lisp` compares against ripgsed, and `benchmark.cl` /
`benchmark-ripgsed.cl` run in-process REPL benchmarks via `trivial-benchmark`
(saved results live in `tests/bench/*-result.txt`).

```sh
make
make test
```

## Examples

From the command line, you can just use it line ordinary GNU sed:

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

To use `cons-sed` as a library in Lisp programs, or from repl, load system
`sed`.  Everything used only by the command-line program (argument parsing,
help, etc) is not loaded when you load it just as library. The package `sed`
exports `sed`, `sed-string`, and the conditions `sed-script-error` and
`usage-error`.  The command-line program uses the system `cons-sed/cli`.

`sed:sed` is the command as a function, like the functions of `shellutils` (from
consutils). It takes as arguments the script and the files along options. The
long options of the command are turned into keyword arguments. The result is
written to `:stream`, which is by default `*standard-output*`. It returns the
exit status.  `sed:sed-string` works on a string and returns the string.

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

`sed` takes the long options of the command as keywords, without the dashes:
`:quiet`, `:regexp-extended`, `:expression`, `:file`, `:in-place`, `:separate`,
`:null-data`, `:posix`, `:sandbox` and so on. A flag takes true; `:in-place`
takes true or the suffix of the backups; `:expression` and `:file` take a list
as well. The script may be `nil` when they give it. A bad option signals
`conslib.common:usage-error`, and does not exit.
