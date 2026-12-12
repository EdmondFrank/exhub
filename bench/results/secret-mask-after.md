# Secret-mask benchmark

Entries: 61 synthetic vault values (mirrors the live set).
Elixir 1.19.7 / OTP 27, single run, warm loops.
`vs JSON` = mask time ÷ `Jason.encode!` time for the same payload.

| Case                             | Iters |    µs/op | MB/s* | vs JSON |
|----------------------------------|------:|---------:|------:|--------:|
| 1 KB text                        | 20000 |   1.1 µs | 890.9 |   0.83x |
| 10 KB text                       |  4000 |  10.9 µs | 919.3 |   0.87x |
| 50 KB text                       |   800 |  54.9 µs | 910.7 |   0.89x |
| 1 MB text                        |    40 |  1.12 ms | 910.7 |   0.88x |
| 10 KB, 3 secret hits             |  2000 |  11.7 µs | 857.3 |   0.94x |
| structured 200x180B strings      |   300 |  56.6 µs | 636.2 |   0.55x |
| nested: 8 KB text + 200 KB image |   200 |  66.0 µs | 666.2 |   0.19x |
| 1 KB, no entries (disabled)      | 50000 |   0.0 µs |     — |    0.0x |
| 1 KB end-to-end mask_term/1      | 20000 |   1.2 µs | 819.8 |   0.91x |
| 50 KB end-to-end mask_term/1     |   800 |  56.8 µs | 880.0 |   0.92x |
| 1 KB Jason.encode!               | 20000 |   1.4 µs | 743.9 |       — |
| 10 KB Jason.encode!              |  4000 |  12.5 µs | 801.0 |       — |
| 50 KB Jason.encode!              |   800 |  61.8 µs | 809.2 |       — |
| 1 MB Jason.encode!               |    40 |  1.27 ms | 805.6 |       — |
| structured Jason.encode!         |   300 | 103.4 µs | 388.2 |       — |
| nested Jason.encode!             |   200 | 343.9 µs | 721.8 |       — |

\* MB/s for mask rows uses the bytes the masker visits (image/audio skipped);
JSON rows use the full encoded size.
