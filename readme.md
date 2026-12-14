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

## Differences from GNU

Stub only: GNU `sed` CLI option parsing and empty CLI/REPL skeletons are
present; script compilation and stream editing are not yet implemented.

## About

A GNU `sed` clone for SBCL.

```sh
make
```
