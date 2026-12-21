# Checking a C++ fit independently in Lean

[U1 format](FORMAT.md) · [Proof inventory](../../../correct-rounding/proof-status.md)

Keep the original sample words. Send a copy to [produce.cpp](produce.cpp)
and give [Verify.lean](Verify.lean) the original request followed by the
producer's response. Only use the outcome in the accepted record. The
verifier reads data from stdin and never evaluates generated source.

U1 covers **19 of 29** native configurations with samples of 1 to 64
observations. The ten single-free profile fits have [separate checks](../held.md).

* For all 14 exact configurations Lean recomputes the full outcome,
  including any held parameter. [PortableExact](../../../lean/UnivariateML/Family/PortableExact.lean)
  handles 13 configurations alongside the original [normal checker](../../../lean/UnivariateML/Family/Certificate.lean).
  Inspect the status and domain flag. An accepted record may report an
  unbounded likelihood or a positive scale that rounds to zero.
* For Weibull, Gumbel and fixed-threshold Fréchet, the producer uses
  Boost.Multiprecision to bisect a transformed score for 84 steps and
  propose bounds on logarithms and powers. [The transformations](inverse.hpp)
  reverse the appropriate cuts. Lean reconstructs Fréchet excesses from
  the original observation and threshold words.
* For logistic and log-logistic, [four Newton steps](rectangle.hpp) propose
  a rectangle in location and precision. Lean checks the face signs or
  uses exact symmetry to establish the center. The finer coordinate grid
  allows an exact midpoint between adjacent binary64 values near one.

For each profile the [typed checkers](../../../correct-rounding/proof-status.md)
verify both public words against the same global maximizer with rational
arithmetic. The fixed grids, exponential range and native fitter can limit
coverage. A deferred or rejected record leaves the result unverified.
The theorems exclude byte parsing, dispatch, rendering, IO, compilation and
the native implementation. This validation program adds no dependency to
the production fitter.

## Reproduce

From the repository root in the [cloud environment](../../../lean/README.md),
use C++17, Boost headers, Python 3.10 or later and Lean 4.36.0.

```sh
export LEAN_NUM_THREADS=1
python3 dev/tools/cloud-lean-check.py UnivariateML.Family.Certificate \
  UnivariateML.Family.PortableExact UnivariateML.Family.GumbelCheck \
  UnivariateML.Family.FrechetCheck UnivariateML.Family.LogLogisticCheck
export LEAN_PATH="$(cd dev/lean && lake --packages=/workspace/lean-cloud/packages.json env printenv LEAN_PATH)"
dir=dev/validation/rounding/certificates
g++ -std=c++17 -O2 -fno-fast-math -ffp-contract=off -IunivariateML-cpp/include \
  -isystem /workspace/.univariateML-env/library/BH/include "$dir/produce.cpp" -o /tmp/u-produce
python3 "$dir/test_wire.py"
python3 "$dir/check_bridge.py" /tmp/u-produce
python3 "$dir/check_extended.py" /tmp/u-produce
```

For a single Weibull fit on 1, 2 and 3, the following prints `accept`.

```sh
request='U1 weibull 3 4607182418800017408 4611686018427387904 4613937818241073152'
{ printf '%s\n' "$request"; printf '%s\n' "$request" | /tmp/u-produce; } |
  (cd dev/lean && lean --run ../validation/rounding/certificates/Verify.lean)
```

For batches, alternate the original request and response for each sample,
close stdin and require exactly one verdict per pair and successful process
exit. [check_bridge.py](check_bridge.py) implements these checks.

## Recorded replay

The two drivers checked 81 valid records, 146 negative cases and one
post-error recovery pair. Both producers and verifiers ran in batches.
All 21 malformed producer requests returned `error`.

| Driver | Accepted records | Negative cases | Production | Valid replay | Negative replay |
|---|---|---:|---:|---:|---:|
| [Original](check_bridge.py) | 21 normal, 4 Weibull | 46 plus recovery | 0.088 s | 11.046 s | 10.843 s |
| [Extension](check_extended.py) | 37 exact, 19 profile | 100 | 0.331 s | 9.659 s | 5.193 s |

The extension includes signed integer endpoints, substituted holds, wrong
coefficient words, damaged probes and rectangle faces. Both logistic midpoint
cases reject the odd neighbor. In one Fréchet case the exact first excess
is 1 + 2⁻⁵³. Rounding that excess to one before fitting changes the rounded
shape by one word.

These single-core cloud timings include process startup and Lean imports,
with concurrent build work. They do not estimate steady-state fit latency.
