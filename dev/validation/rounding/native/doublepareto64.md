# Conditional double Pareto fits

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) ·
[C++ pilot](doublepareto64.hpp) · [Driver](check_doublepareto64.cpp) ·
[Checks](check_doublepareto64.py) · [Recorded results](doublepareto64.jsonl)

For observations (1, 2, 3, 4) with both rates fixed at 1, every scale in
[2, 3] maximizes the likelihood. The pilot returns both endpoints and
Lean rejects a certificate claiming that only 2 maximizes it.

Use the `certified64::doublepareto` namespace with a nonempty sample
and positive finite observations and holds.

* `fit_scale(xs, left, right)` computes the exact rank n right/(left + right).
  A noninteger rank selects the observation at the next one-based index.
  An integer k selects the interval from observation k to observation k+1
  in sorted order. Repeated observations can collapse this interval.
  [Lean](../../../lean/UnivariateML/Family/DoubleParetoScaleCheck.lean)
  checks both endpoints against exact weighted counts and proves the
  full maximizing set in the original scale.
* `fit_rates(xs, scale)` needs data strictly on both sides of the scale.
  All values equal to the scale give an unbounded likelihood. Data
  only at or above the scale with a strict excess approach the Pareto
  limit. Data only at or below it with a strict deficit approach the
  power limit. Neither limit is attained by finite rates.

For a finite pair let L and R be the mean positive log deviations
below and above the scale, counting zeros in both means. The optimal
rates are the reciprocals of L + sqrt(L R) and R + sqrt(L R).
Native code takes logs of exact ratios and uses integer square roots.
The [rate checker](../../../lean/UnivariateML/Family/DoubleParetoRateCheck.lean)
bounds the original logs, checks both square roots by squaring their
endpoints, then checks the two rounding cells. It uses the likelihood
up to the additive data term. The pilot can defer above 4096 observations
or when the 640-bit grid cannot separate the rates from rounding cuts.

Optimized and UBSan builds matched exact rational slope tests for scales
and 384-bit mpmath comparisons for rates. Among 41 requests, Lean checked
eight singleton fits, three nontrivial intervals, both limiting faces
and one unbounded case. It rejected 35 alterations. The drivers checked
27 invalid requests. A separate 160-case campaign gave 145 singleton
fits and 15 nontrivial intervals. These two holds leave the unrestricted
kink scan outside the rounding pilot.

## Reproduction

These per-input checks leave the installed fitters and U1 unchanged.
The campaign compares native outputs with the Python reference. Lean replay below uses
the recorded test corpus.

From this directory, using the cloud paths or local equivalents, run
the commands below. For UBSan replace `-O2` with
`-O1 -fsanitize=undefined -fno-sanitize-recover=all`.

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  -I../../../../univariateML-cpp/include \
  -isystem /workspace/.univariateML-env/library/BH/include \
  check_doublepareto64.cpp -o /tmp/doublepareto64
python3 check_doublepareto64.py /tmp/doublepareto64 --output /tmp/doublepareto64.jsonl
cmp doublepareto64.jsonl /tmp/doublepareto64.jsonl
python3 check_doublepareto64.py /tmp/doublepareto64 --campaign
cd ../../../lean
export LEAN_NUM_THREADS=1
lake --packages=/workspace/lean-cloud/packages.json build \
  UnivariateML.Family.DoubleParetoRateCheck UnivariateML.Family.DoubleParetoScaleCheck
lake --packages=/workspace/lean-cloud/packages.json env python3 \
  ../validation/rounding/native/check_doublepareto64.py /tmp/doublepareto64 --lean
```
