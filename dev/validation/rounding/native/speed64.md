# Binary64 verification with eight simultaneous observations

[Arithmetic and scope](binary64.md) · [Vector implementation](lanes64.hpp) ·
[Paired benchmark](speed64.cpp) · [Oracle checks](check64.py)

The main costs after choosing a scalar Newton solver are the double-double
logarithms for Weibull and Fréchet and the weighted moments for all three
models. On an initial 1,000-point Weibull probe those stages took about 141
and 199 ns per observation respectively, compared with 64 ns for Newton.
These are diagnostic timings from separate loops. Use the paired whole-fit
measurements below to compare the implementations.

## What changes

The C++ entry point and result are unchanged. An AVX-512F build with GCC
or Clang processes eight observations per vector for a certified fit
with at least eight observations. All other cases use the existing scalar
implementation. Defining `PROFILE64_SCALAR` disables this path. Selection
is at compile time. Use a portable build on machines without AVX-512F.
The vector implementation uses one CPU core.

- The high parts of transformed observations are also the Newton input.
  Separate low parts preserve the corrections. The proposal still uses
  the same ordinary scalar Newton routine.
- Each lane computes the same TwoSum, explicit fused product residual,
  corrected quotient, table lookup and polynomial as the scalar
  [kernels](profile64.hpp). The logarithm masks select the small-increment
  numerator and denominator **before** forming the reduced quotient.
  For those lanes it returns the series alone. Even an inactive lane has
  a positive denominator and an in-range table index. Masked input loads
  supply the anchor observation in those lanes, so the unused gap is zero.
- The grid exponents are integers. The exponent of a positive normal
  ratio and scaling by powers of two implement the scalar ilogb and
  ldexp operations. For the exponential the low seven integer bits give
  the index modulo 128, including negative indices. Strict compilation
  and the same binary64 range and environment guards remain required.
- Grouping of the weighted sums changes. Zero the **weights** of padded
  lanes because an observation at distance zero would otherwise add
  one. Each lane reduces at most 16 rows. Three pairwise merges reduce
  eight lanes, then the tree of blocks has at most 17 more levels for
  at most 2²⁴ observations. The maximum addition depth is still 36.
  Thus the prior positive-sum error budget applies without a larger
  radius. The low parts can differ across summation orders.
- The correction, Taylor remainder, reconstruction and rounding cells
  remain scalar. Neither the benchmark nor the tests constitute a
  machine-checked proof of the arithmetic.

## Reproduce

Use a CPU with AVX-512F and GCC with C++17. Run from this directory.
For the full driver, supply Boost headers through BOOST_INCLUDE if needed
and install python-flint 0.9.0. Select an available CPU for taskset.

```sh
sh build.sh /tmp/wide64 -march=native
sh build.sh /tmp/scalar64
python3 check64.py /tmp/wide64 2>/tmp/wide64.jsonl
python3 check64.py /tmp/scalar64 2>/tmp/scalar64.jsonl
cmp /tmp/wide64.jsonl /tmp/scalar64.jsonl
g++ -std=c++17 -O3 -march=native -fno-fast-math -ffp-contract=off \
  -I../../../../univariateML-cpp/include speed64.cpp -o /tmp/speed64
taskset -c 1 nice -n 10 /tmp/speed64
```

The comparison uses the same binary64 inputs as bench.cpp (seed 94),
a uniform sample per size and a fixed Fréchet threshold of 0.0625.
It runs ordinary Newton, scalar certification and vector certification
in one executable with identical compiler flags. The scalar specialization
disables vector kernels. Each method is warmed up and timed in 15 batches
of 80,000/n fits, rotating the order. The reported time is the median
elapsed microseconds per fit. The program also prints CPU times. It
aborts on a failed timed fit. These measurements exclude Python, interval
fallbacks, log likelihood and input generation.

## Results

Intel Xeon Platinum 8573C, GCC 14.2, one pinned core. Speedup compares
the scalar and vector certificates. The last column measures total
certified runtime divided by ordinary Newton runtime.

| Family | n | Newton µs | Scalar µs | Vector µs | Speedup | Vector / Newton |
|---|---:|---:|---:|---:|---:|---:|
| Weibull | 10 | 1.449 | 5.691 | 3.168 | 1.80× | 2.19× |
| Gumbel | 10 | 1.368 | 3.736 | 2.385 | 1.57× | 1.74× |
| Fréchet | 10 | 1.749 | 5.635 | 3.760 | 1.50× | 2.15× |
| Weibull | 1,000 | 99.506 | 453.056 | 134.100 | 3.38× | 1.35× |
| Gumbel | 1,000 | 105.702 | 301.877 | 123.345 | 2.45× | 1.17× |
| Fréchet | 1,000 | 155.370 | 489.994 | 199.012 | 2.46× | 1.28× |
| Weibull | 10,000 | 1091.268 | 4326.798 | 1245.231 | 3.47× | 1.14× |
| Gumbel | 10,000 | 822.667 | 2958.004 | 1240.293 | 2.38× | 1.51× |
| Fréchet | 10,000 | 1466.852 | 5044.984 | 1896.203 | 2.66× | 1.29× |

The six larger cases all ran below twice the time of ordinary Newton.
For ten observations Weibull and Fréchet still exceeded that target.
A ten-element fit has two vectors with only two active lanes in the
second one, and the final scalar reconstruction cost is paid at every
size. Shared hardware and one sample per size limit generalization.

All 1,200 ordinary samples and six large samples certified natively.
Across the original 1,473 cases, all 1,397 native pairs matched both
Arb words and enclosed both reference intervals. The same 76 inputs
were deferred as in the original pilot. Arb resolved 74 and detected
two out-of-range Fréchet coefficients. The check excluded 5,588
incorrect neighbouring proposals. In addition, all 120 tests of mask
widths, mixed logarithm branches and block boundaries passed, including
lengths around 8, 128, 256, 512 and 1,024. The vector build compares
both parts of both elementary functions with their scalar counterparts
on 4,768 paired probes and verifies the scalar results against Arb.
