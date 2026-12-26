# Native joint count fits and Lean replay

[Issue 96](https://github.com/JonasMoss/univariateML/issues/96) ·
[Timing study](https://github.com/JonasMoss/univariateML/issues/97) ·
[Profile arguments and reference samples](../count_fit.md) · [Measurements](count64.jsonl)

[Count64](count64.hpp) is a C++17 validation pilot using Boost.Multiprecision.
It leaves package dependencies, fitters and log likelihoods unchanged.
In `certified64::counts`, `fit(model, xs, seed)` searches for both nearest-even
words. The optional seed is an untrusted pair. `verify(model, xs, candidate)`
checks a proposed pair directly.

## Decisions and limits

For nonempty nonnegative int samples of length at most $2^{31}-1$, classify
all zeros as multiple maxima and positive mean with population variance
at most the mean as an unattained Poisson limit. The remaining search
requires maximum count at most 256 and sum of distinct counts at most 1024.
Both words must be in $[2^{-64},2^{64}]$. Exhausting a bound returns
`Unresolved` without coefficients.

Each fit builds one histogram. A valid seed starts an exponential search
in word distance, followed by bisection. Without a seed, bisection starts
on the full allowed interval. Both midpoint comparisons are repeated
for each final word, including at the search limits.

* [PIG](pig_cut.hpp) compares the exact mean, then evaluates a scaled Bessel
  recurrence in a quadratic extension at each public shape cut. Exact
  equality assigns the midpoint to the even word.
* [Negative binomial](nbinom_cut.hpp) evaluates the rational reciprocal sum
  from histogram tails. Range reduction brings the log argument into
  $[1,2]$. Integer bounds for the atanh series double in precision from
  96 to 3072 bits until the score sign is strict. A probability cut $p<1$
  maps to size $\bar x p/(1-p)$ using the exact mean. A cut at or above
  one is already above the true probability. Using a rounded size to
  compute probability could introduce a second rounding error.

## What Lean proves

[NegBinomial.Cut.certified](../../../lean/UnivariateML/Family/NegBinomialCut.lean)
derives a unique global maximizer over positive size and probability in
$(0,1)$ and proves both roundings from executable acceptance. Lean checks
dispersion and strict score comparisons, validating the proposed log
intervals with Taylor bounds for exp. No transcendence assumption is needed.

[PigCut.certified](../../../lean/UnivariateML/Family/PigJoint.lean) takes
only executable joint acceptance. The [variance bound](../../../lean/UnivariateML/Family/PigProfile.lean)
gives strict decrease of the compact score. The two checked shape cuts
bracket a zero, including an endpoint owned by the candidate. At fixed
Bessel argument every positive competitor with a different mean admits
a strict improvement at the sample mean. Hence the two accepted words
round the unique maximizer of the [polynomial log likelihood](../../../../univariateML-cpp/include/cppunivariate/distributions/pig/README.md#shape-profile-certificate)
over positive mean and shape. This argument needs no transcendence hypothesis.
Neither theorem verifies the C++ implementation or guarantees termination
within its budgets.

## Evidence

The [paired benchmark](count_pairs.md) includes proposal generation and
measures the full cost of replacing an excluded pair.

The optimized and undefined-behavior sanitizer builds each agreed with
Python on 508 requests, comparing the candidate verdict and both fitted
words or their absence. These include stored samples, random samples
(seed 96), invalid data, work limits and perturbed seeds. Separate Lean
replay accepted seven pairs per family and rejected each of the four
single-coordinate neighbours per pair. Python proposes fresh log boxes
for each negative binomial candidate.

For each of the ten certified samples per family, the driver warmed up
once and timed 21 fits per mode. The table reports the median of the ten
per-sample medians in microseconds. Cold means no seed. Seeded timings
exclude generating the ordinary C++ proposal. These are local measurements.

| Family | Cold | Seeded | Seeded at maximum count 256 |
| --- | ---: | ---: | ---: |
| PIG | 345 | 137 | 15,740 |
| Negative binomial | 2,464 | 217 | 1,490 |

## Reproduce

From the repository root with Boost headers and the [Python environment](../README.md)
available, run the following. The cloud build uses BH for Boost and the
local Lake package override. Omit those options with system Boost and a
standard Lake checkout.

```sh
d=dev/validation/rounding/native
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  -IunivariateML-cpp/include -isystem /workspace/.univariateML-env/library/BH/include \
  "$d/check_count64.cpp" -o /tmp/count64
python3 "$d/check_count64.py" /tmp/count64 --timings /tmp/count64.jsonl
cd dev/lean
export LEAN_NUM_THREADS=1
lake --packages=/workspace/lean-cloud/packages.json build \
  UnivariateML.Family.PigJoint UnivariateML.Family.NegBinomialCut
lake --packages=/workspace/lean-cloud/packages.json env python3 \
  ../validation/rounding/native/replay_count64.py /tmp/count64
```

For the sanitizer check replace `-O2` with
`-O1 -fsanitize=undefined -fno-sanitize-recover=all` and omit the timings.

The [driver](check_count64.cpp) reads one whitespace-separated request
per line. Supply `pig` or `nbinom`, two hexadecimal binary64 seed words
(use `0 0` for cold search), then decimal integer counts. Each response
gives the seed verdict followed by the fitted words or `- -`. For example,
`nbinom 0 0 0 4` excludes the zero seed and returns the fitted size and
probability for the sample $(0,4)$. With `--time`, successful fits append
the median and p95 in nanoseconds.
