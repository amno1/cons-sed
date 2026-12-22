# cons-sed vs ripgsed 3x3 CLI benchmark (stock SBCL 2.6.11)

```text
sed vs ripgsed CLI, 3 sets x 3 runs: median of per-set best (MB/s = 10^6 bytes/s)
gnu:     /usr/bin/sed (/usr/bin/sed (GNU sed) 4.10)
rgs-1t:  /home/arthur/repos/sed/ripgsed/target/release/ripgsed (RIPGSED_JOBS=1, ripgsed 0.2.2)
rgs:     /home/arthur/repos/sed/ripgsed/target/release/ripgsed (ripgsed 0.2.2)
cons-1t: /home/arthur/repos/cl/cons-sed/bin/lsed (SED_THREADS=1)
cons:    /home/arthur/repos/cl/cons-sed/bin/lsed
locale:  LC_ALL=C

case                           gnu      rgs-1t   rgs      cons-1t  cons     cons/rgs 1t/rgs1t cons/gnu spread%
s/a/X/g          128M sparse      285.9    465.8   2896.6  15024.8  16594.9    5.73x   32.25x   58.05x   13.3
s/foobar/QUX/g   128M sparse      715.5   1182.5   5166.6   9610.3  15624.9    3.02x    8.13x   21.84x   15.4
s/foobar/QUX/g   128M dense       584.7   1063.0   5189.4   7477.7  15325.5    2.95x    7.03x   26.21x   15.3
-E s/alt/HIT/g   128M sparse      535.3    372.2   2920.8   6424.6  12670.2    4.34x   17.26x   23.67x   14.9
-E s/[a-z]+/Z/g  128M dense       279.4    302.7   2384.4  10118.3  18388.6    7.71x   33.43x   65.82x    9.6
-E s/\s+/ /g     128M dense      1350.5    377.5   3237.5  13014.4  15466.5    4.78x   34.47x   11.45x    5.4
-E s/\w+/W/g     128M dense       282.9    301.8   2399.6   8928.8  17360.5    7.23x   29.58x   61.36x   12.9
-E s/foobar$/E   128M sparse      720.2   1169.8   5079.2   9399.6  16307.9    3.21x    8.03x   22.64x   21.1
-E s/.*/\U&/    128M dense         60.3    160.7   1244.7  12859.8  16071.9   12.91x   80.02x  266.40x   10.9
-n /foobar/p     128M sparse      825.3   1461.5   6322.4  12033.2  18499.8    2.93x    8.23x   22.42x    3.9
y/a-z/A-Z/       128M dense      1385.8   1242.1   5348.0  12729.2  17419.6    3.26x   10.25x   12.57x   15.2
-n 1,1000p       128M sparse     3625.3  95125.0 120701.1  38947.7  36762.9    0.30x    0.41x   10.14x   17.1

geomean (all 12)                                                               3.72x   13.04x   30.42x

cons/rgs = cons / rgs; 1t/rgs1t = cons-1t / rgs-1t; cons/gnu = cons / gnu.
spread%  = largest difference between 3 set bests relative to median.

----------------------------------------------------------------------------------------------------
BENCHMARK LIMITS (read before citing any ratio):
  * CPU: AMD Ryzen AI 9 365 w/ Radeon 880M (governor: powersave, pin: none)
  * Rounds/pass: 3
  * Measurement: full cold CLI subprocess wall time (includes SBCL image startup
    vs ~0.4-1.5 ms for GNU sed / ripgsed, which compresses cons-sed ratios).
  * Cache: warm OS page cache, output redirected to /dev/null; md5sum verified.
----------------------------------------------------------------------------------------------------
```
