# sed

Everything not listed here is meant to work as in GNU `sed`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

For general information about the `sed` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Sed). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/sed.1.html) installed on your system
or the [GNU manual](https://www.gnu.org/software/sed/manual/sed.html).

## Examples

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

## Use from the REPL

The `sed` system has a function that works on strings and files, so that no
process is started:

```lisp
(asdf:load-system :sed)

;; Substitute
(sed:sed-string "s/l/L/g" (format nil "hello~%"))
;; => "heLLo\n"

;; Print one line
(sed:sed-string "2p" (format nil "a~%b~%c~%") :quiet t)
;; => "b\n"

;; Delete lines
(sed:sed-string "2,4d" (format nil "1~%2~%3~%4~%5~%"))
;; => "1\n5\n"

;; Extended regexps and groups
(sed:sed-string "s/(a)(b)/\\2\\1/" (format nil "ab~%") :regexp-extended t)
;; => "ba\n"
```

## Differences from GNU

Stub only: GNU `sed` CLI option parsing and empty CLI/REPL skeletons are
present; script compilation and stream editing are not yet implemented.

## Building

This repository expects `consutils` (for `consutils/common`), `cons-rg` and
`character-classes` next to it, in the same parent directory. `make` builds
`bin/sed`.

## About

A GNU `sed` clone for SBCL.

```sh
make
```
