# End-to-end joint count benchmarks

[Issue 97](https://github.com/JonasMoss/univariateML/issues/97) ·
[Measurements](count_pairs.jsonl) · [C++ driver](bench_count64.cpp) ·
[Replay](bench_count64.py) · [Proof scope](count64.md#what-lean-proves)

For both free coefficients, use the bounded native search as a reference
implementation. If an ordinary fit is already available, its words are useful
starting points. For large samples with small counts, try the histogram
search directly. The cost of producing a proposal can outweigh the probes it
saves. This experiment leaves the package contract unchanged.

## Paired runs

The driver times five operations on each integer array. Each complete path
returns coefficients only after checking both rounding cells.

* **Ordinary** runs the package fitter including likelihood work at tolerance
  1e-10, with 200 iterations for PIG and 100 for negative binomial.
* **Verify** checks the stored ordinary pair only, including classification
  and histogram preparation. An excluded candidate needs further work.
* **Cold** calls the certified search with no seed. It returns coefficient
  words and status only. It computes no log likelihood.
* **Seeded** calls the package fitter afresh and runs the certified search
  from its proposal. Non-OK statuses trigger cold search.
* **Checked** calls the package fitter afresh and verifies an OK pair first.
  A failed check triggers seeded search with a second histogram. A non-OK
  package status triggers cold search. Like seeded search, this path discards
  the package likelihood because the final coefficients may differ.

The 16 [original fixtures](../count_samples.py) are joined by a 100,000-item
repeat, an exact PIG shape root and four independent draws at each size
below from the discrete mixture in the replay script (CPython seed 97).
The table gives median / p95 in microseconds, taking the median of each
statistic across the four draws. Each statistic uses 21 measurements
after warmup, sorted ranks 11 and 20. Timings exclude input parsing and
control checks. Modes run in the order shown on a shared host.

| Family | n | Ordinary | Verify | Cold | Seeded | Checked |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| PIG | 16 | 9.7 / 10 | 13 / 16 | 529 / 899 | 159 / 339 | 212 / 520 |
| PIG | 1,024 | 19 / 38 | 21 / 77 | 840 / 2,393 | 339 / 1,309 | 305 / 1,005 |
| PIG | 100,000 | 2,744 / 4,564 | 1,025 / 2,202 | 2,055 / 3,679 | 4,614 / 7,591 | 5,927 / 8,443 |
| Negative binomial | 16 | 8.7 / 9.6 | 20 / 62 | 2,192 / 3,908 | 187 / 1,005 | 180 / 411 |
| Negative binomial | 1,024 | 172 / 965 | 22 / 150 | 2,035 / 3,651 | 378 / 1,309 | 360 / 1,634 |
| Negative binomial | 100,000 | 23,967 / 29,492 | 996 / 2,237 | 2,893 / 4,520 | 25,325 / 31,404 | 26,866 / 31,183 |

For the largest draws, the median number of cuts fell from 122 to 28 for
PIG and 122 to 13 for negative binomial with a seed. Both searches make
two certification passes over the observations. Later probes reuse the
histogram. A failed verify-first attempt raises that to four passes. The
counters exclude internal package passes. A second run reproduced all 60 rows apart from timings. Cold search won
over seeded search by median time on all ten 100,000-item fits in both
runs, including the repeated samples. The broad p95 spread and small
number of draws do not establish a universal sample-size threshold.

## Outcomes and controls

| Family | Ordinary pairs certified directly | Excluded | Certified after search, total | Poisson | Multiple | Work limit |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| PIG | 0 | 24 | 24 | 4 | 1 | 1 |
| Negative binomial | 2 | 22 | 24 | 4 | 1 | 1 |

Direct checks apply to the same 24 in-budget finite fits in each row.
The two directly certified pairs were negative binomial max_16 and max_32.
The ordinary fitter targets a tolerance, so exclusion alone indicates no
violation of that contract. The count of 257 exceeds the deliberate cap
for each family. Neither search returned words there. No range failure or
false acceptance occurred. Only the near_above negative binomial fixture
needed log refinement to 192 bits, with 37 retries on the seeded path.
PIG uses exact quadratic arithmetic.

All three complete policies must agree with each other and with Python.
Every finite case also gets an independent [numerical control](../count_control.py)
at 160 and 256 bits. These controls cover the two capped samples too.
Lean proves the unique joint MLE and nearest-even rounding implications
for both executable checkers. The C++ arithmetic and agreement on this
benchmark have empirical support. See [separate Lean replay](count64.md).

## Reproduce

The run used the package sources at 081ff11ff, GCC 14.2.0, Linux x86-64,
Xeon Platinum 8573C, FE_TONEAREST, CPython 3.12.14 and mpmath 1.3.0.
Run from this directory using the [rounding environment](../README.md).
Use system Boost or the BH headers as shown.

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  -I../../../../univariateML-cpp/include \
  -isystem /workspace/.univariateML-env/library/BH/include \
  bench_count64.cpp -o /tmp/bench_count64
nice -n 10 python3 bench_count64.py /tmp/bench_count64 /tmp/count_pairs.jsonl
```

Each JSON row includes the SHA-256 of the space-separated family, length
and decimal counts without a trailing newline. The proposal records raw
binary64 words even when the package status rules out using them.
The ns arrays give median and p95 in nanoseconds. The work arrays record
sample passes, midpoint probes, highest log precision and log retries in
a separate untimed run. A zero precision means no logarithm was evaluated.
