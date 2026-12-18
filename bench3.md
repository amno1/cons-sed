$ sh ripgsed-bench.sh 
# Config: LC_ALL=C.UTF-8 SIZE=1000000 runner=hyperfine warmup=1 runs=5 contenders="ours-1t ripgsed-1t ours ripgsed"
# OURS=/home/arthur/repos/cl/sed/bin/sed
# RIPGSED=/home/arthur/repos/sed/ripgsed/target/release/ripgsed

| workload                           | ours-1t (ms) | ripgsed-1t (ms) | 1t speedup | ours (ms) | ripgsed (ms) | MT speedup | ours RSS | ripgsed RSS | parity |
|------------------------------------|-------------:|----------------:|-----------:|----------:|-------------:|-----------:|---------:|------------:|--------|
| s/literal/X/g                      |         36.1 |           116.0 |      3.22x |      21.0 |         28.7 |      1.37x |   43 MiB |      59 MiB | OK     |
| s/[0-9]+/N/g (ERE)                 |         42.4 |           365.4 |      8.62x |      20.8 |         62.2 |      2.99x |   52 MiB |      64 MiB | OK     |
| s/regex$/ anchored                 |         47.7 |           517.5 |     10.84x |      25.5 |         75.4 |      2.95x |   53 MiB |      73 MiB | OK     |
| /ERROR/d                           |         28.1 |            66.7 |      2.37x |      18.5 |         23.0 |      1.24x |   43 MiB |      42 MiB | OK     |
| -n /user=beta.*id=1/p              |         29.4 |            67.5 |      2.30x |       9.7 |         19.7 |      2.02x |   54 MiB |      21 MiB | OK     |
| y/abc/xyz/                         |         23.8 |            83.6 |      3.51x |      21.0 |         25.6 |      1.22x |   39 MiB |      55 MiB | OK     |
| s/\(a\)\(b\)/\2\1/g                |         48.8 |           127.6 |      2.61x |      25.1 |         31.8 |      1.27x |   81 MiB |      60 MiB | OK     |
| $!N;P;D                            |         69.4 |            88.0 |      1.27x |      69.0 |         88.6 |      1.28x |   34 MiB |       6 MiB | OK     |
| sed -n 2000000p                    |          5.9 |             3.0 |      0.52x |       5.9 |          3.0 |      0.51x |   32 MiB |       6 MiB | OK     |
| one 20 MB line, s///g              |         21.5 |            28.0 |      1.30x |      22.5 |         27.3 |      1.21x |   85 MiB |      64 MiB | OK     |
| UTF-8: s/ユーザー/U/g              |         34.5 |            65.2 |      1.89x |      16.8 |         22.1 |      1.31x |   41 MiB |      46 MiB | OK     |
| UTF-8: -E s/[0-9]+/N/g             |         30.4 |           223.6 |      7.34x |      14.0 |         45.2 |      3.24x |   52 MiB |      48 MiB | OK     |
| UTF-8: s/\w+/<&>/g                 |        242.2 |           382.6 |      1.58x |      57.4 |         66.9 |      1.16x |   80 MiB |     136 MiB | OK     |
| q: 500000q (quits half way)        |         13.2 |            29.7 |      2.25x |      10.6 |         12.6 |      1.20x |   32 MiB |      35 MiB | OK     |
| q: /NEVERMATCH/q (never quits)     |         26.0 |            72.0 |      2.77x |      22.2 |         26.0 |      1.17x |   83 MiB |      49 MiB | OK     |
| $!s/alpha/X/                       |         37.6 |           107.2 |      2.85x |      21.8 |         31.4 |      1.44x |   42 MiB |      60 MiB | OK     |
| short ranges /ERROR/,/WARN/        |         43.0 |           118.3 |      2.75x |      24.3 |         68.6 |      2.82x |   83 MiB |      98 MiB | OK     |
| long ranges id=1234x..id=5678x     |         35.2 |           114.0 |      3.24x |      23.8 |         67.0 |      2.82x |  108 MiB |     107 MiB | OK     |
| F every 1000th line                |         23.5 |            59.0 |      2.51x |      20.7 |         23.4 |      1.14x |   32 MiB |      53 MiB | OK     |
| w: /ERROR/w file                   |         36.9 |            85.1 |      2.31x |      25.2 |         32.8 |      1.30x |   39 MiB |      70 MiB | OK     |
| s/alpha/X/w file                   |         53.4 |           133.2 |      2.49x |      22.6 |         36.6 |      1.62x |   47 MiB |      72 MiB | OK     |
| -s $!s/alpha/X/ (2 files)          |         65.9 |           208.7 |      3.17x |      42.9 |         48.8 |      1.14x |   51 MiB |      87 MiB | OK     |
| -s -n $p (2 files)                 |          5.0 |            66.0 |     13.08x |       4.9 |         27.1 |      5.48x |   28 MiB |      16 MiB | OK     |
| -s ranges /ERROR/,/WARN/ (2 files) |         79.1 |           221.3 |      2.80x |      42.8 |        149.1 |      3.48x |  113 MiB |     153 MiB | OK     |
| -i s/alpha/X/g (4 files)           |        119.4 |           435.4 |      3.65x |      47.3 |         93.3 |      1.97x |   56 MiB |     124 MiB | OK     |
| -i $!s/alpha/X/ (4 files)          |        108.6 |           402.4 |      3.70x |      47.7 |         88.8 |      1.86x |   56 MiB |     119 MiB | OK     |
| -i ranges /ERROR/,/WARN/ (4 files) |        131.9 |           420.5 |      3.19x |      51.6 |        284.6 |      5.52x |   56 MiB |     176 MiB | OK     |
| -i.bak 1d;$d (4 files)             |         50.9 |           167.3 |      3.29x |      26.6 |         61.1 |      2.29x |   32 MiB |     117 MiB | OK     |
| -n '$p' (last line)                |          4.6 |             1.4 |      0.31x |       4.7 |          1.4 |      0.30x |   28 MiB |       6 MiB | OK     |
| $!d (last line)                    |          4.9 |             1.4 |      0.29x |       4.4 |          1.4 |      0.32x |   28 MiB |       6 MiB | OK     |
| -n 1,10p (first lines)             |          4.8 |             1.6 |      0.33x |       4.5 |          1.5 |      0.33x |   27 MiB |       6 MiB | OK     |
| -n 500000p (half way)              |          7.6 |             6.6 |      0.87x |       6.4 |          6.9 |      1.07x |   32 MiB |       6 MiB | OK     |
| -n '1p;$p' (both ends)             |          4.7 |             1.5 |      0.32x |       4.6 |          1.5 |      0.31x |   28 MiB |       6 MiB | OK     |
| 10q (quits at once)                |          4.7 |             1.5 |      0.32x |       4.7 |          1.5 |      0.33x |   27 MiB |       6 MiB | OK     |
| -n 0~1000p (every 1000th)          |         12.2 |            19.5 |      1.60x |       8.9 |         17.1 |      1.91x |   82 MiB |      14 MiB | OK     |
| -n 2~7p (every 7th)                |         15.8 |            26.9 |      1.70x |      11.1 |         17.5 |      1.57x |   83 MiB |      20 MiB | OK     |
| y/a-z/A-Z/ (26 letters)            |         23.2 |            85.4 |      3.67x |      19.9 |         27.8 |      1.40x |   39 MiB |      45 MiB | OK     |

**Overall:** our sed is faster than ripgsed on 28 of the 35 workloads in single-thread mode, and every parity check says OK, so the outputs match. The remaining rows are all startup-time cases, covered below.

**Where we win big (single thread, 1t):**
- **Regex-heavy substitutions:** 7–11x (`s/[0-9]+/N/g` 8.6x, anchored regex 10.8x, UTF-8 ERE 7.3x). DFA/JIT matcher against ripgsed's regex engine is the main source of the gap.
- **Plain scans, filters and `y`:** 2.3–3.7x (`s/literal/X/g`, `/ERROR/d`, `y///`, ranges, `w` files). SIMD literal search and byte tables do most of the work here.
- **`-i` and `-s` with several files:** about 3–3.7x, and 13x for `-s -n $p`. In that last case we only touch the end of each file while ripgsed reads it all (66 ms against 5 ms).

**Multi-threaded (MT):**
- **Speedup shrinks:** it falls to 1.1–1.4x on the simple workloads. With the input only about 25 MB, ripgsed also parallelises, and both are close to memory and I/O limits. Our threading gives roughly 1.5–2x over your 1t numbers.
- **Where we still pull ahead:** ranges (2.8x, 5.5x for `-i` ranges), ERE (3x) and `-n /user=beta.*id=1/p` (2x). Ripgsed seems to handle those poorly in parallel.
- **UTF-8 `\w+`:** our MT run is 4x faster than our 1t run, but 1t is slow (242 ms), which suggests the Unicode word class isn't on the fast path in single-thread mode.

**Where we lose:**
- **Early-exit and positional cases** (`$p`, `$!d`, `1,10p`, `10q`, `1p;$p`, `2000000p`): about 4.5–6 ms against ripgsed's 1.4–3 ms, which is 0.3–0.5x.
  - **Likely cause:** a fixed startup cost of about 4.5 ms, which is the SBCL runtime and core mapping (about 27 MiB RSS against 6 MiB).
  - **What it means:** this is not a throughput problem. The work itself is negligible, so the numbers measure process startup. It matters only for scripts that run sed thousands of times.
- **`-n 500000p`:** 7.6 ms against 6.6 ms (0.87x) in 1t, but ahead in MT (1.07x). Reaching the line takes a short scan, so the fixed cost still shows.

**Smaller things:**
- **Memory:** about the same overall. We use more on the in-place and range workloads, and several `-n` workloads use 40–80 MiB against ripgsed's 6–20 MiB (`0~1000p`, `2~7p`, `$!N;P;D`). That suggests the whole input gets mapped or buffered even when the output is tiny.
- **`$!N;P;D`:** 1.27x. This is the interpreter path, not a fast path, so it is the least advantaged workload and the one my recent changes touch. It is still a win.
- **`one 20 MB line, s///g`:** 1.2–1.3x. A single line gives threading nothing to split, so both engines are limited by one long scan.

The one real finding is the startup floor, where the only fix is a smaller core or faster startup. Everything else is a clear lead, with the largest margins wherever regex matching dominates.

$ sh tests/bench/ripgsed-bench.sh 
# Config: LC_ALL=C.UTF-8 SIZE=1000000 runner=hyperfine warmup=1 runs=5 contenders="ours-1t ripgsed-1t ours ripgsed"
# OURS=/home/arthur/repos/cl/sed/bin/sed
# RIPGSED=/home/arthur/repos/sed/ripgsed/target/release/ripgsed

| workload                           | ours-1t (ms) | ripgsed-1t (ms) | 1t speedup | ours (ms) | ripgsed (ms) | MT speedup | ours RSS | ripgsed RSS | parity |
|------------------------------------|-------------:|----------------:|-----------:|----------:|-------------:|-----------:|---------:|------------:|--------|
| s/literal/X/g                      |         37.7 |           119.6 |      3.17x |      19.4 |         33.0 |      1.70x |   43 MiB |      60 MiB | OK     |
| s/[0-9]+/N/g (ERE)                 |         42.7 |           371.1 |      8.68x |      17.5 |         65.2 |      3.73x |   53 MiB |      68 MiB | OK     |
| s/regex$/ anchored                 |         48.0 |           523.2 |     10.89x |      20.8 |         80.1 |      3.85x |   54 MiB |      75 MiB | OK     |
| /ERROR/d                           |         27.8 |            66.1 |      2.38x |      18.0 |         23.9 |      1.33x |   43 MiB |      45 MiB | OK     |
| -n /user=beta.*id=1/p              |         19.9 |            68.3 |      3.43x |       9.2 |         20.6 |      2.24x |   52 MiB |      21 MiB | OK     |
| y/abc/xyz/                         |         23.3 |            80.7 |      3.47x |      20.8 |         27.1 |      1.30x |   39 MiB |      61 MiB | OK     |
| s/\(a\)\(b\)/\2\1/g                |         45.8 |           130.3 |      2.84x |      27.7 |         32.9 |      1.19x |   81 MiB |      63 MiB | OK     |
| $!N;P;D                            |         69.2 |            87.6 |      1.27x |      66.7 |         93.2 |      1.40x |   34 MiB |       6 MiB | OK     |
| sed -n 2000000p                    |          5.8 |             3.0 |      0.52x |       5.7 |          2.9 |      0.51x |   32 MiB |       6 MiB | OK     |
| one 20 MB line, s///g              |         18.3 |            24.3 |      1.33x |      18.9 |         29.1 |      1.54x |   85 MiB |      64 MiB | OK     |
| UTF-8: s/ユーザー/U/g              |         29.5 |            66.8 |      2.27x |      15.9 |         20.5 |      1.29x |   41 MiB |      53 MiB | OK     |
| UTF-8: -E s/[0-9]+/N/g             |         25.3 |           225.1 |      8.91x |      17.0 |         45.4 |      2.67x |   52 MiB |      52 MiB | OK     |
| UTF-8: s/\w+/<&>/g                 |        245.0 |           384.0 |      1.57x |      58.7 |         68.8 |      1.17x |   80 MiB |     134 MiB | OK     |
| q: 500000q (quits half way)        |         12.7 |            29.8 |      2.34x |      10.2 |         12.6 |      1.23x |   32 MiB |      35 MiB | OK     |
| q: /NEVERMATCH/q (never quits)     |         25.4 |            72.4 |      2.86x |      21.9 |         27.2 |      1.24x |   84 MiB |      57 MiB | OK     |
| $!s/alpha/X/                       |         37.4 |           110.0 |      2.94x |      19.5 |         30.6 |      1.57x |   43 MiB |      56 MiB | OK     |
| short ranges /ERROR/,/WARN/        |         45.0 |           120.7 |      2.68x |      22.7 |         76.8 |      3.38x |   84 MiB |     101 MiB | OK     |
| long ranges id=1234x..id=5678x     |         37.8 |           113.3 |      2.99x |      25.7 |         73.5 |      2.86x |  108 MiB |     106 MiB | OK     |
| F every 1000th line                |         24.6 |            54.1 |      2.20x |      19.3 |         25.7 |      1.33x |   32 MiB |      58 MiB | OK     |
| w: /ERROR/w file                   |         32.0 |            85.4 |      2.67x |      22.4 |         33.4 |      1.49x |   39 MiB |      69 MiB | OK     |
| s/alpha/X/w file                   |         55.7 |           133.9 |      2.40x |      23.8 |         39.4 |      1.65x |   48 MiB |      72 MiB | OK     |
| -s $!s/alpha/X/ (2 files)          |         64.9 |           211.8 |      3.26x |      34.9 |         52.6 |      1.50x |   52 MiB |      91 MiB | OK     |
| -s -n $p (2 files)                 |          4.9 |            60.7 |     12.48x |       4.9 |         25.6 |      5.24x |   28 MiB |      16 MiB | OK     |
| -s ranges /ERROR/,/WARN/ (2 files) |         77.6 |           222.4 |      2.87x |      47.1 |        141.1 |      2.99x |  113 MiB |     152 MiB | OK     |
| -i s/alpha/X/g (4 files)           |        114.7 |           442.4 |      3.86x |      52.1 |         89.2 |      1.71x |   56 MiB |     125 MiB | OK     |
| -i $!s/alpha/X/ (4 files)          |        110.7 |           409.2 |      3.70x |      50.7 |         85.5 |      1.69x |   56 MiB |     120 MiB | OK     |
| -i ranges /ERROR/,/WARN/ (4 files) |        134.4 |           416.7 |      3.10x |      54.9 |        287.1 |      5.23x |   56 MiB |     173 MiB | OK     |
| -i.bak 1d;$d (4 files)             |         54.6 |           174.4 |      3.20x |      26.5 |         68.6 |      2.59x |   32 MiB |     114 MiB | OK     |
| -n '$p' (last line)                |          4.8 |             1.5 |      0.31x |       4.8 |          1.4 |      0.29x |   28 MiB |       6 MiB | OK     |
| $!d (last line)                    |          4.9 |             1.4 |      0.29x |       4.9 |          1.4 |      0.28x |   28 MiB |       6 MiB | OK     |
| -n 1,10p (first lines)             |          4.7 |             1.5 |      0.33x |       4.6 |          1.5 |      0.33x |   28 MiB |       6 MiB | OK     |
| -n 500000p (half way)              |          6.7 |             5.7 |      0.86x |       6.4 |          6.8 |      1.06x |   32 MiB |       6 MiB | OK     |
| -n '1p;$p' (both ends)             |          3.7 |             1.4 |      0.37x |       4.5 |          1.4 |      0.31x |   28 MiB |       6 MiB | OK     |
| 10q (quits at once)                |          3.6 |             1.4 |      0.39x |       4.6 |          1.6 |      0.34x |   28 MiB |       6 MiB | OK     |
| -n 0~1000p (every 1000th)          |          8.7 |            14.6 |      1.68x |       8.7 |         15.6 |      1.78x |   83 MiB |      15 MiB | OK     |
| -n 2~7p (every 7th)                |         12.6 |            18.7 |      1.49x |       9.9 |         16.6 |      1.68x |   84 MiB |      19 MiB | OK     |
| y/a-z/A-Z/ (26 letters)            |         24.4 |            83.6 |      3.43x |      18.2 |         27.8 |      1.53x |   39 MiB |      55 MiB | OK     |
