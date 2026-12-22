# bench-sed-tiers (stock SBCL 2.6.11)

```text

=== src.txt (65.7 MB) ===
s/[aeiou]+/V/g          SCALAR:    314.7 MB/s  SWAR  :    351.2 MB/s  AVX2  :    472.4 MB/s
s/[^a-z0-9]+/_/g        SCALAR:    302.0 MB/s  SWAR  :    400.7 MB/s  AVX2  :    581.6 MB/s
s/[[:alpha:]]+/A/g      SCALAR:    325.0 MB/s  SWAR  :    527.9 MB/s  AVX2  :    794.1 MB/s
y/aeiou/AEIOU/          SCALAR:   3827.4 MB/s  SWAR  :   3872.4 MB/s  AVX2  :   3942.0 MB/s

=== rand.txt (104.9 MB) ===
s/[aeiou]+/V/g          SCALAR:    428.9 MB/s  SWAR  :    446.4 MB/s  AVX2  :    630.9 MB/s
s/[^a-z0-9]+/_/g        SCALAR:    330.5 MB/s  SWAR  :    387.2 MB/s  AVX2  :    508.8 MB/s
s/[[:alpha:]]+/A/g      SCALAR:    175.8 MB/s  SWAR  :    333.9 MB/s  AVX2  :    442.8 MB/s
y/aeiou/AEIOU/          SCALAR:   3915.6 MB/s  SWAR  :   3829.8 MB/s  AVX2  :   3959.9 MB/s
```
