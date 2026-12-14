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

## Differences from GNU

Stub only: GNU `sed` CLI option parsing and empty CLI/REPL skeletons are
present; script compilation and stream editing are not yet implemented.

## About

A GNU `sed` clone for SBCL.

```sh
make
```
