# Cost of correctly rounded normal MLEs

[Benchmark](bench_normal64.cpp) · [Raw timings and bit counts](normal64.csv) ·
[Exact arithmetic](exact64.md) · [Issue 97](https://github.com/JonasMoss/univariateML/issues/97)

The exact fit spends most of its time finding the two rounded words on
small samples and accumulating the exact moments on large samples. A
benchmark-only change to the word search cut the median for 10 standard
normal observations from 44.0 to 2.95 microseconds. At 100,000 observations
the same change saved about 4%. The existing fitters are unchanged.

## Median microseconds per fit

Standard normal data. Each row uses the same 64 samples for all methods.

| n | Two pass | Welford | Package | Exact | Exact with proposal | Accumulation diagnostic |
| ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 10 | 0.012 | 0.043 | 0.092 | 44.04 | 2.95 | 0.284 |
| 100 | 0.191 | 1.32 | 1.10 | 37.55 | 4.23 | 4.20 |
| 1,000 | 2.72 | 7.66 | 9.09 | 73.00 | 46.43 | 31.66 |
| 10,000 | 23.17 | 140 | 139 | 500 | 471 | 432 |
| 100,000 | 350 | 1,301 | 1,395 | 4,685 | 4,482 | 4,503 |

The same observations after adding 2^40 in binary64. This changes both
the stored observations and the distribution of their exponents.

| n | Two pass | Welford | Package | Exact | Exact with proposal | Accumulation diagnostic |
| ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 10 | 0.021 | 0.033 | 0.169 | 45.32 | 2.53 | 0.228 |
| 100 | 0.172 | 0.717 | 2.79 | 34.44 | 3.07 | 2.41 |
| 1,000 | 1.68 | 14.90 | 28.50 | 57.38 | 32.03 | 22.26 |
| 10,000 | 36.58 | 127 | 259 | 317 | 283 | 279 |
| 100,000 | 384 | 1,230 | 2,431 | 2,975 | 2,880 | 2,843 |

Both ordinary algorithms divide the sum of squared deviations by n.
The package call includes input checks and log likelihood. The two exact
fits check inputs and return coefficients only. The two simple baselines
assume admissible data. The last column times validation, accumulation and
a checksum to make both sums observable. It is a separately timed
diagnostic, so subtracting it from the full fit is unreliable.

## Correct rounding

The proposal uses the leading two limbs of each exact numerator to estimate
the mean magnitude and standard deviation. The variance numerator uses
the exact sum before the mean is rounded. The proposal's accuracy is
irrelevant to certification. Compare against both exact midpoints using
integers, with equality going to the even word. After three unsuccessful
probes, use the original binary search. The shortcut is specific to the
benchmark's nonconstant finite samples with representable fits.

Each count below requires both coefficient words to match the original
exact search, including sign. The timing repetitions contribute no extra
samples. A mismatch can be as small as one step and says nothing on its
own about whether the package met its own tolerance.

| Method | Standard normal, out of 320 | Offset, out of 320 |
| --- | ---: | ---: |
| Two pass | 27 | 2 |
| Welford | 21 | 0 |
| Package | 69 | 74 |
| Exact with proposal | 320 | 320 |

A separate run streamed the same 640 samples and proposal-based results
to [Python integer moments](../exact_moments.py) and the [rational rounding oracle](../exact.py).
All 1,280 coefficient words matched.

## Reproduction

From this directory on a Linux host with CPU 2 available,

```sh
g++ -std=c++17 -O3 -march=native -DNDEBUG -fno-fast-math -ffp-contract=off \
  -I../../../../univariateML-cpp/include bench_normal64.cpp -o /tmp/bench-normal64
nice -n 10 taskset -c 2 /tmp/bench-normal64 > /tmp/normal64.csv
```

Measured on a shared Xeon Platinum 8573C with GCC 14.2 and libstdc++.
The generator uses mt19937_64 seed 97 and std::normal_distribution, whose
sequence can vary by standard library. Data generation and accuracy checks
are outside timing. Each method warms up and doubles its batch until it
takes at least 1 ms. Twelve timed batches rotate the six methods through
each position twice. The CSV retains median, minimum and maximum wall
times per fit. Scheduling noise is substantial, especially on short
batches. Small differences need replication on a dedicated host.
