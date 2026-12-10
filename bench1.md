# Config: LC_ALL=C.UTF-8 SIZE=1000000 runner=hyperfine warmup=1 runs=5 contenders="ours-1t ripgsed-1t ours ripgsed"
# OURS=/home/arthur/repos/cl/consutils/bin/sed
# RIPGSED=/home/arthur/repos/sed/ripgsed/target/release/ripgsed

| workload                           | ours-1t (ms) | ripgsed-1t (ms) | 1t speedup | ours (ms) | ripgsed (ms) | MT speedup | ours RSS | ripgsed RSS | parity |
|------------------------------------|-------------:|----------------:|-----------:|----------:|-------------:|-----------:|---------:|------------:|--------|
| s/literal/X/g                      |         41.2 |           121.1 |  **2.94x** |      25.5 |         31.1 |  **1.22x** |   63 MiB |      63 MiB | OK     |
| s/[0-9]+/N/g (ERE)                 |         36.7 |           371.1 | **10.11x** |      27.4 |         63.1 |  **2.30x** |  134 MiB |      60 MiB | OK     |
| s/regex$/ anchored                 |        396.9 |           534.8 |  **1.35x** |      82.8 |         69.5 |  **0.84x** |  121 MiB |      62 MiB | OK     |
| /ERROR/d                           |         29.6 |            65.0 |  **2.20x** |      19.4 |         19.8 |  **1.02x** |   63 MiB |      34 MiB | OK     |
| -n /user=beta.*id=1/p              |         40.1 |            65.8 |  **1.64x** |      17.0 |         18.0 |  **1.06x** |  115 MiB |      19 MiB | OK     |
| y/abc/xyz/                         |         24.3 |            84.7 |  **3.48x** |      25.3 |         27.2 |  **1.07x** |   63 MiB |      47 MiB | OK     |
| s/\(a\)\(b\)/\2\1/g                |         54.8 |           126.4 |  **2.30x** |      31.5 |         31.6 |  **1.00x** |  134 MiB |      59 MiB | OK     |
| $!N;P;D                            |         65.2 |            93.6 |  **1.43x** |      73.9 |         82.5 |  **1.12x** |   48 MiB |       4 MiB | OK     |
| sed -n 2000000p                    |         18.3 |             3.0 |  **0.16x** |       8.2 |          3.1 |  **0.38x** |   51 MiB |       4 MiB | OK     |
| one 20 MB line, s///g              |         22.7 |            23.4 |  **1.03x** |      27.8 |         27.5 |  **0.99x** |   97 MiB |      62 MiB | OK     |
| UTF-8: s/ユーザー/U/g               |         30.7 |            67.1 |  **2.19x** |      21.4 |         21.9 |  **1.03x** |   62 MiB |      41 MiB | OK     |
| UTF-8: -E s/[0-9]+/N/g             |         26.0 |           221.7 |  **8.53x** |      21.4 |         43.7 |  **2.04x** |  128 MiB |      46 MiB | OK     |
| UTF-8: s/\w+/<&>/g                 |        175.8 |           394.6 |  **2.25x** |      48.2 |         72.4 |  **1.50x** |  125 MiB |     132 MiB | OK     |
| q: 500000q (quits half way)        |         25.5 |            31.9 |  **1.25x** |      21.0 |         17.1 |  **0.81x** |   79 MiB |      32 MiB | OK     |
| q: /NEVERMATCH/q (never quits)     |         28.1 |            71.7 |  **2.55x** |      26.9 |         27.2 |  **1.01x** |   98 MiB |      52 MiB | OK     |
| $!s/alpha/X/                       |         42.9 |           109.9 |  **2.57x** |      23.4 |         33.6 |  **1.43x** |   63 MiB |      62 MiB | OK     |
| short ranges /ERROR/,/WARN/        |        173.1 |           115.6 |  **0.67x** |     173.3 |         76.8 |  **0.44x** |  101 MiB |      95 MiB | OK     |
| long ranges id=1234x..id=5678x     |        177.8 |           115.6 |  **0.65x** |     177.7 |         71.7 |  **0.40x** |  100 MiB |     104 MiB | OK     |
| F every 1000th line                |         32.1 |            55.4 |  **1.73x** |      25.9 |         25.6 |  **0.99x** |  106 MiB |      52 MiB | OK     |
| w: /ERROR/w file                   |        120.6 |            87.3 |  **0.72x** |     148.5 |         32.6 |  **0.22x** |   64 MiB |      60 MiB | OK     |
| s/alpha/X/w file                   |        172.2 |           136.7 |  **0.79x** |     167.6 |         40.3 |  **0.24x** |  100 MiB |      76 MiB | OK     |
| -s $!s/alpha/X/ (2 files)          |         70.0 |           213.3 |  **3.05x** |      48.4 |         52.9 |  **1.09x** |   73 MiB |      96 MiB | OK     |
| -s -n $p (2 files)                 |          7.6 |            61.1 |  **8.02x** |       7.8 |         28.1 |  **3.62x** |   42 MiB |      14 MiB | OK     |
| -s ranges /ERROR/,/WARN/ (2 files) |        340.9 |           238.1 |  **0.70x** |     338.3 |        149.8 |  **0.44x** |  104 MiB |     150 MiB | OK     |
| -i s/alpha/X/g (4 files)           |        130.4 |           452.3 |  **3.47x** |      54.4 |         88.3 |  **1.62x** |   68 MiB |     124 MiB | OK     |
| -i $!s/alpha/X/ (4 files)          |        117.4 |           417.0 |  **3.55x** |      55.3 |         93.1 |  **1.68x** |   68 MiB |     123 MiB | OK     |
| -i ranges /ERROR/,/WARN/ (4 files) |        645.1 |           430.0 |  **0.67x** |     223.4 |        305.6 |  **1.37x** |  121 MiB |     176 MiB | OK     |
| -i.bak 1d;$d (4 files)             |        192.9 |           177.9 |  **0.92x** |      74.3 |         69.9 |  **0.94x** |   75 MiB |      90 MiB | OK     |
| -n '$p' (last line)                |          8.0 |             1.4 |  **0.18x** |       8.5 |          1.5 |  **0.18x** |   41 MiB |       4 MiB | OK     |
| $!d (last line)                    |          8.1 |             1.1 |  **0.14x** |       6.9 |          1.4 |  **0.20x** |   42 MiB |       4 MiB | OK     |
| -n 1,10p (first lines)             |          8.9 |             1.7 |  **0.19x** |       8.7 |          1.7 |  **0.19x** |   41 MiB |       4 MiB | OK     |
| -n 500000p (half way)              |         18.2 |             7.2 |  **0.39x** |      10.6 |          7.3 |  **0.69x** |   84 MiB |       4 MiB | OK     |
| -n '1p;$p' (both ends)             |          8.6 |             1.4 |  **0.17x** |       6.4 |          1.6 |  **0.24x** |   41 MiB |       4 MiB | OK     |
| 10q (quits at once)                |          7.8 |             1.6 |  **0.20x** |       6.8 |          1.9 |  **0.28x** |   42 MiB |       4 MiB | OK     |
| -n 0~1000p (every 1000th)          |         22.3 |            13.9 |  **0.62x** |      14.8 |         15.3 |  **1.03x** |  100 MiB |      13 MiB | OK     |
| -n 2~7p (every 7th)                |         21.8 |            17.6 |  **0.81x** |      14.5 |         16.2 |  **1.12x** |  104 MiB |      16 MiB | OK     |
| y/a-z/A-Z/ (26 letters)            |         26.5 |            80.5 |  **3.04x** |      24.9 |         27.2 |  **1.09x** |   63 MiB |      53 MiB | OK     |
