# Secret-mask benchmark

Entries: 61 synthetic vault values (mirrors the live set).
Elixir 1.19.7 / OTP 27, single run, warm loops.
`vs JSON` = mask time ÷ `Jason.encode!` time for the same payload.

| Case                             | Iters |    µs/op | MB/s* | vs JSON |
|----------------------------------|------:|---------:|------:|--------:|
| 1 KB text                        | 20000 |  28.1 µs |  36.5 |  18.63x |
| 10 KB text                       |  4000 |  59.5 µs | 168.2 |   4.74x |
| 50 KB text                       |   800 | 180.4 µs | 277.1 |   2.91x |
| 1 MB text                        |    40 |  3.08 ms | 333.0 |   2.41x |
| 10 KB, 3 secret hits             |  2000 |  75.4 µs | 133.4 |   6.01x |
| structured 200x180B strings      |   300 |  5.03 ms |   7.2 |  50.41x |
| nested: 8 KB text + 200 KB image |   200 |  5.14 ms |   8.6 |  14.32x |
| 1 KB, no entries (disabled)      | 50000 |   0.0 µs |     — |    0.0x |
| 1 KB end-to-end mask_term/1      | 20000 |  28.3 µs |  36.1 |   18.8x |
| 50 KB end-to-end mask_term/1     |   800 | 182.3 µs | 274.3 |   2.94x |
| 1 KB Jason.encode!               | 20000 |   1.5 µs | 680.5 |       — |
| 10 KB Jason.encode!              |  4000 |  12.5 µs | 797.2 |       — |
| 50 KB Jason.encode!              |   800 |  62.0 µs | 805.9 |       — |
| 1 MB Jason.encode!               |    40 |  1.27 ms | 803.6 |       — |
| structured Jason.encode!         |   300 |  99.7 µs | 402.6 |       — |
| nested Jason.encode!             |   200 | 358.9 µs | 691.6 |       — |

\* MB/s for mask rows uses the bytes the masker visits (image/audio skipped);
JSON rows use the full encoded size.
