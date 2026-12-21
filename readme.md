# cons-sed

## About

A GNU `sed` clone written in Common Lisp and SBCL. The project is called
`cons-sed`, however the generated binary is still called `sed`.

Everything not listed here is meant to work as in GNU `sed`; anything else that
differs is a bug. Visible differences:

- `--help` ends with this project's bug address
- `--version` names this port
- all messages are in English only
- quote with `'…'` in every locale;
- some messages show non-ASCII text as escapes such as `'\303\251'`.

For general information about the `sed` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Sed). For usage and command line options
see [the manual page](https://man7.org/linux/man-pages/man1/sed.1.html)
installed on your system or the [GNU
manual](https://www.gnu.org/software/sed/manual/sed.html).

## Requirements

Linux on x86-64 and SBCL. The AVX-512 code is used only with the sbcl-512 fork
of SBCL; with stock SBCL the program uses AVX2, or plain code without it.

For third party libraries you will need `conslib`, `cons-re` and
`character-classes`, cloned next to this directory, in the same parent. The
build finds them there.

## Build

Type `make` in the top-level directory. The build will place the program in
`bin/sed`, one file of about 70 MB that holds the SBCL runtime and needs
nothing else installed.

`make` uses `~/repos/sbcl-512/run-sbcl.sh` when it is there, and `sbcl`
otherwise. `make LISP=/path/to/sbcl` picks another. `make test` runs the
tests, `make clean` removes what was built.

The build needs a larger heap than the program does, and sets it itself
(`COMPILE_DYNAMIC_SPACE_SIZE`, 2 GiB). The program is saved with a heap of
`DYNAMIC_SPACE_SIZE`, 256 MiB.

## Examples

From the command line, you can just use it line ordinary GNU sed:

```console
# Substitute
$ echo hello | sed 's/l/L/g'
heLLo

# Print one line
$ printf 'a\nb\nc\n' | sed -n 2p
b

# Delete lines
$ seq 5 | sed '2,4d'
1
5

# Every other line
$ seq 6 | sed '1~2d'
2
4
6

# Extended regexps and groups
$ echo ab | sed -E 's/(a)(b)/\2\1/'
ba

# Edit a file in place, with a backup
$ echo x > f; sed -i.bak 's/x/y/' f; cat f f.bak
y
x
```

## Use from the REPL and programmatically (as a Lisp function)

System `sed` is the library: it leaves out everything needed by only the
command-line program (argument parsing, help, etc). The package `sed` exports
`sed`, `sed-string`, and the conditions `sed-script-error` and `usage-error`.
The command-line program is the system `cons-sed/cli`.

`sed:sed` is the command as a function, like the functions of `shellutils` (from
consutils). It takes the script and the files, the long options of the command
are turned into keyword arguments, and the result is written to `:stream`, which
is by default `*standard-output*`. It returns the exit status.  `sed:sed-string`
works on a string and returns the string.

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

## Differences from GNU

- `--debug` prints the canonical program and traces each cycle like GNU
  `sed`, and runs the general interpreter, not the fast paths. With `-i` the
  trace goes into the edited file.
- Error messages are in English only. GNU translates them.
- The commands, addresses, `s` flags and escapes (`\xHH`, `\oNNN`, `\dNNN`,
  `\cX`) match GNU `sed` 4.10, and so do the error messages with where in the
  script they happened. `tests/test-gnu-cli.sh` compares both with
  `/usr/bin/sed`.
