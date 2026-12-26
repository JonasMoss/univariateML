# Exact inverse exponential and inverse Gaussian coefficients

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) ·
[C++17 header](inverse64.hpp) · [Driver](check_inverse64.cpp) ·
[Comparison and replay](check_inverse64.py) · [Recorded words](inverse64.jsonl)

## Four configurations

The research pilot in `certified64::inverse` takes positive finite binary64
observations. Empty samples and invalid data or holds return `Invalid`.
After validation, samples larger than 4,096 return `Unresolved` to bound
the cost of exact sums. Installed fitters are unchanged.

* `invexp(xs)` returns the harmonic mean as the scale.
* `invgauss(xs)` returns the arithmetic mean and the shape at that exact mean.
* `invgauss(xs, Hold::Mean, m)` returns the held mean and fitted shape.
* `invgauss(xs, Hold::Shape, k)` returns the fitted mean and held shape.

For positive mean $m$ the shape estimate is $n/Q(m)$, where

$$
Q(m)=\sum_i\frac{(x_i-m)^2}{m^2x_i}
=\sum_i\frac{1}{x_i}+\frac{\sum_i x_i/m-2n}{m}.
$$

C++ uses the expansion with a balanced tree of exact reciprocal sums.
A common power of two handles the dyadic part of the denominator.
The product of odd significands adds at most 53 bits per observation.
The proof checker evaluates the squared residuals directly.
Both routes keep the fitted mean exact until the final rounding.
A zero residual gives `Unbounded` when shape is free. An overflowing
shape gives `OutOfRange`. A positive shape rounded to +0 gives a
certified pair with `in_domain == false`.

An example of a tie occurs for inverse exponential observations $u,3u$
with $u=2^{-1074}$. The scale is $3u/2$, which rounds to $2u$.
For inverse Gaussian observations $u,2u$, the same midpoint occurs for
the mean. The shape is $12u$ at the exact mean and $8u$ if the rounded
mean is used prematurely.

## Evidence

Optimized and UBSan builds agreed with [Python fractions](../exact.md) on
196 requests. There were 143 certified fits, including seven shapes
rounded to +0, 19 unbounded likelihoods, two overflows and 32 invalid
requests. Two additional probes check the sample cap and validation order.

The [Lean module](../../../lean/UnivariateML/Family/InverseCheck.lean)
proves the unique real maximizer and rounding for accepted words. Its
shape overflow check excludes every finite word. On joint overflow,
Python supplies a mean witness which Lean checks against the exact mean.
A separate constant-data check proves both joint and held-mean
unboundedness when the mean equals the common observation.

Lean replay accepted all 143 finite fits, 19 unbounded likelihoods and
both overflows. It rejected 192 corrupted requests. The 32 invalid
requests were checked in C++ and Python only. The generator represents
each sample as a named array indexed by a finite type. This keeps
checks practical for the longest samples of 256 observations.
The proofs cover per-input certificates and leave compiled execution
outside their scope.

## Reproduction

From this directory, with the rounding validation dependencies available,
use the cloud paths below or their local equivalents. For UBSan replace
`-O2` with `-O1 -fsanitize=undefined -fno-sanitize-recover=all`.

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  -I../../../../univariateML-cpp/include \
  -isystem /workspace/.univariateML-env/library/BH/include \
  check_inverse64.cpp -o /tmp/iv64
python3 check_inverse64.py /tmp/iv64 --output /tmp/iv64.jsonl
cmp inverse64.jsonl /tmp/iv64.jsonl
cd ../../../lean
export LEAN_NUM_THREADS=1
lake --packages=/workspace/lean-cloud/packages.json build UnivariateML.Family.InverseCheck
lake --packages=/workspace/lean-cloud/packages.json env python3 \
  ../validation/rounding/native/check_inverse64.py /tmp/iv64 --lean
```
