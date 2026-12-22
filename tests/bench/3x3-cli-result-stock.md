# cons-sed 3x3 CLI benchmark (stock SBCL 2.6.11)

```text
sed CLI throughput, 3 sets x 3 runs: median of per-set best (MB/s = 10^6 bytes/s)
gnu:    /usr/bin/sed (/usr/bin/sed (GNU sed) 4.10)
scalar: /home/arthur/repos/cl/cons-sed/bin/lsed (CONS_RE_SIMD=scalar)
swar:   /home/arthur/repos/cl/cons-sed/bin/lsed (CONS_RE_SIMD=swar)
avx512: /home/arthur/repos/cl/cons-sed/bin/lsed
locale: LC_ALL=C

case                           gnu      scalar   swar     avx512   a512/gnu swar/sc  a512/sw  spread%
s/a/X/g          128M sparse      288.9   4419.3  11846.3  16515.1   57.17x    2.68x    1.39x    9.8
s/foobar/QUX/g   128M sparse      720.7   3490.0  11612.5  15505.7   21.52x    3.33x    1.34x   12.7
s/foobar/QUX/g   128M dense       579.9   3544.0  11463.7  12936.6   22.31x    3.23x    1.13x   22.3
-E s/alt/HIT/g   128M sparse      541.7   3002.4   4297.6  12853.6   23.73x    1.43x    2.99x   21.2
-E s/[a-z]+/Z/g  128M dense       280.5   5512.0  13723.8  18378.4   65.52x    2.49x    1.34x   17.1
-E s/\s+/ /g     128M dense      1328.3   6653.0  11349.3  17560.9   13.22x    1.71x    1.55x   15.7
-E s/\w+/W/g     128M dense       281.7   6621.1   9410.1  15585.1   55.33x    1.42x    1.66x   20.6
-E s/foobar$/E   128M sparse      724.0   7310.3  13003.0  17238.3   23.81x    1.78x    1.33x   15.4
-E s/.*/\U&/    128M dense         60.6   5798.5  10704.9  16815.0  277.34x    1.85x    1.57x   16.3
-n /foobar/p     128M sparse      827.3   2534.8  11097.9  18714.5   22.62x    4.38x    1.69x   11.2
y/a-z/A-Z/       128M dense      1392.2   5349.2  10257.3  16859.3   12.11x    1.92x    1.64x   19.7
-n 1,1000p       128M sparse     3536.4  36441.6  37615.3  39885.9   11.28x    1.03x    1.06x   25.7

geomean (all 12)                                                     30.46x    2.09x    1.50x

a512/gnu = avx512 / gnu; swar/sc = swar / scalar; a512/sw = avx512 / swar.
spread%  = largest difference between 3 set bests relative to median.

------------------------------------------------------------------------------------------------
BENCHMARK LIMITS (read before citing any ratio):
  * CPU: AMD Ryzen AI 9 365 w/ Radeon 880M (governor: powersave, pin: none)
  * Measurement: full cold CLI subprocess wall time (includes SBCL image startup
    vs ~0.4 ms for GNU sed, which compresses ratios on fast runs).
  * Cache: warm OS page cache, output redirected to /dev/null; md5sum verified.
------------------------------------------------------------------------------------------------
```
