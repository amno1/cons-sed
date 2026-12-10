# Config: LC_ALL=C.UTF-8 SIZE=1000000 runner=hyperfine warmup=1 runs=5 contenders="ours-1t ripgsed-1t ours ripgsed"
# OURS=/home/arthur/repos/cl/consutils/bin/sed
# RIPGSED=/home/arthur/repos/sed/ripgsed/target/release/ripgsed

| workload                           | ours-1t (ms) | ripgsed-1t (ms) | 1t speedup | ours (ms) | ripgsed (ms) | MT speedup | ours RSS | ripgsed RSS | parity |
|------------------------------------|-------------:|----------------:|-----------:|----------:|-------------:|-----------:|---------:|------------:|--------|
| s/literal/X/g                      |         40.9 |           124.4 |  **3.04x** |      23.7 |         30.7 |  **1.30x** |   64 MiB |      61 MiB | OK     |
| s/[0-9]+/N/g (ERE)                 |         42.1 |           358.0 |  **8.51x** |      28.8 |         63.7 |  **2.21x** |  135 MiB |      61 MiB | OK     |
| s/regex$/ anchored                 |        391.3 |           536.6 |  **1.37x** |      82.3 |         69.2 |  **0.84x** |  123 MiB |      68 MiB | OK     |
| /ERROR/d                           |         30.2 |            65.6 |  **2.17x** |      22.3 |         20.4 |  **0.92x** |   64 MiB |      34 MiB | OK     |
| -n /user=beta.*id=1/p              |         33.3 |            62.2 |  **1.87x** |      16.4 |         18.6 |  **1.13x** |  121 MiB |      20 MiB | OK     |
| y/abc/xyz/                         |         26.3 |            85.4 |  **3.24x** |      26.5 |         28.8 |  **1.09x** |   64 MiB |      51 MiB | OK     |
| s/\(a\)\(b\)/\2\1/g                |         52.5 |           130.5 |  **2.49x** |      27.4 |         32.1 |  **1.17x** |  137 MiB |      63 MiB | OK     |
| $!N;P;D                            |         57.7 |            92.6 |  **1.61x** |      55.9 |         82.0 |  **1.47x** |   48 MiB |       4 MiB | OK     |
| sed -n 2000000p                    |          9.8 |             3.0 |  **0.31x** |       9.1 |          2.9 |  **0.32x** |   42 MiB |       4 MiB | OK     |
| one 20 MB line, s///g              |         22.0 |            22.1 |  **1.00x** |      23.3 |         27.0 |  **1.16x** |   97 MiB |      62 MiB | OK     |
| UTF-8: s/ユーザー/U/g               |         31.7 |            65.5 |  **2.07x** |      17.8 |         20.9 |  **1.17x** |   63 MiB |      47 MiB | OK     |
| UTF-8: -E s/[0-9]+/N/g             |         26.1 |           236.8 |  **9.07x** |      22.5 |         43.8 |  **1.95x** |  129 MiB |      51 MiB | OK     |
| UTF-8: s/\w+/<&>/g                 |        184.9 |           391.1 |  **2.12x** |      47.0 |         69.2 |  **1.47x** |  127 MiB |     132 MiB | OK     |
| q: 500000q (quits half way)        |         15.8 |            28.0 |  **1.78x** |      16.0 |         12.6 |  **0.79x** |   42 MiB |      33 MiB | OK     |
| q: /NEVERMATCH/q (never quits)     |         31.3 |            69.9 |  **2.24x** |      25.0 |         29.2 |  **1.17x** |   98 MiB |      56 MiB | OK     |
| $!s/alpha/X/                       |         39.7 |           106.9 |  **2.69x** |      24.9 |         29.0 |  **1.16x** |   64 MiB |      56 MiB | OK     |
| short ranges /ERROR/,/WARN/        |         47.2 |           115.5 |  **2.45x** |      28.7 |         75.5 |  **2.63x** |  138 MiB |      97 MiB | OK     |
| long ranges id=1234x..id=5678x     |         33.5 |           116.7 |  **3.48x** |      30.9 |         70.2 |  **2.27x** |  149 MiB |     107 MiB | OK     |
| F every 1000th line                |         30.7 |            56.7 |  **1.85x** |      23.9 |         23.2 |  **0.97x** |  107 MiB |      41 MiB | OK     |
| w: /ERROR/w file                   |         31.7 |            80.7 |  **2.55x** |      28.0 |         32.7 |  **1.17x** |   58 MiB |      64 MiB | OK     |
| s/alpha/X/w file                   |         55.9 |           134.7 |  **2.41x** |      30.0 |         38.4 |  **1.28x** |   68 MiB |      73 MiB | OK     |
| -s $!s/alpha/X/ (2 files)          |         66.3 |           211.2 |  **3.19x** |      41.8 |         54.3 |  **1.30x** |   74 MiB |      88 MiB | OK     |
| -s -n $p (2 files)                 |          6.6 |            60.1 |  **9.12x** |       8.5 |         28.5 |  **3.34x** |   42 MiB |      14 MiB | OK     |
| -s ranges /ERROR/,/WARN/ (2 files) |         81.8 |           222.1 |  **2.72x** |      50.1 |        130.6 |  **2.61x** |  155 MiB |     152 MiB | OK     |
| -i s/alpha/X/g (4 files)           |        126.7 |           463.9 |  **3.66x** |      57.2 |         85.8 |  **1.50x** |   69 MiB |     128 MiB | OK     |
| -i $!s/alpha/X/ (4 files)          |        120.4 |           417.9 |  **3.47x** |      49.0 |         89.4 |  **1.83x** |   69 MiB |     120 MiB | OK     |
| -i ranges /ERROR/,/WARN/ (4 files) |        153.0 |           423.6 |  **2.77x** |      62.3 |        276.7 |  **4.44x** |   69 MiB |     171 MiB | OK     |
| -i.bak 1d;$d (4 files)             |        189.5 |           170.7 |  **0.90x** |      74.6 |         61.9 |  **0.83x** |   76 MiB |      97 MiB | OK     |
| -n '$p' (last line)                |          8.0 |             1.5 |  **0.19x** |       8.6 |          1.5 |  **0.18x** |   42 MiB |       4 MiB | OK     |
| $!d (last line)                    |          8.5 |             1.3 |  **0.16x** |       7.8 |          1.4 |  **0.18x** |   42 MiB |       4 MiB | OK     |
| -n 1,10p (first lines)             |          7.4 |             1.5 |  **0.20x** |       8.2 |          1.6 |  **0.20x** |   42 MiB |       4 MiB | OK     |
| -n 500000p (half way)              |          9.5 |             5.5 |  **0.58x** |      12.1 |          7.0 |  **0.58x** |   42 MiB |       4 MiB | OK     |
| -n '1p;$p' (both ends)             |          8.8 |             1.4 |  **0.16x** |       8.5 |          1.5 |  **0.17x** |   42 MiB |       4 MiB | OK     |
| 10q (quits at once)                |          8.6 |             1.6 |  **0.18x** |       8.4 |          1.8 |  **0.21x** |   42 MiB |       4 MiB | OK     |
| -n 0~1000p (every 1000th)          |         24.5 |            19.8 |  **0.81x** |      14.4 |         16.9 |  **1.17x** |  101 MiB |      13 MiB | OK     |
| -n 2~7p (every 7th)                |         23.2 |            20.7 |  **0.89x** |      15.2 |         17.2 |  **1.13x** |  103 MiB |      17 MiB | OK     |
| y/a-z/A-Z/ (26 letters)            |         25.6 |            82.0 |  **3.20x** |      23.2 |         29.6 |  **1.28x** |   64 MiB |      53 MiB | OK     |
