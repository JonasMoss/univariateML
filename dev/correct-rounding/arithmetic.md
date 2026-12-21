# Arithmetic behind a binary64 decision

[Handbook](README.md) · [Roadmap](roadmap.md) ·
[Native architecture](architecture.md) ·
[Certificate primitives](../validation/rounding/native/certification64.hpp) ·
[Midpoint evidence](../research/transcendence/rounding.md)

Both native paths ask which side of a rounding midpoint contains the real
coefficient. Exact equality belongs to the even word. The arithmetic needed
to answer that question depends on the form of the estimator.

## Integer comparisons

[Exact fits](../validation/rounding/native/exact64.hpp) use
[fixed unsigned magnitudes](../../univariateML-cpp/include/cppunivariate/core/fixed_uint.hpp)
with 72 little-endian 64-bit words each. Put $h=2^{-1074}$. Unpacking a
finite binary64 observation gives $x=Xh$, with $|X|<2^{2098}$.
Accumulate positive and negative terms separately before subtracting.
Products of two inputs use the $h^2$ grid.

For a nonnegative lower word with significand $m$ and grid shift $s$,
the upper midpoint is $K h/2$ with $K=(2m+1)2^s$. This works at zero,
where the cut is smaller than the least subnormal, and at the largest
finite value, where the virtual successor is $2^{1024}$. The search
advances if the target exceeds the cut or equals it and the lower word is
odd. Reaching the infinity sentinel signals overflow. The sign is applied
after the magnitude search. Exact zero maps to positive zero, and negative
nonzero targets can underflow to negative zero.

### Worked example · joint normal

With $S=\sum_i X_i$ and $Q=\sum_i X_i^2$, compare the following integers
at each candidate cut.

| Target magnitude | Left side | Right side |
| --- | --- | --- |
| Absolute mean | $2\lvert S\rvert$ | $nK$ |
| Standard deviation | $4(nQ-S^2)$ | $n^2 K^2$ |

The second comparison squares two nonnegative quantities. It uses the
exact sum even if the returned mean is inexact. In particular, no rounded
mean enters the variance and no floating-point square root is needed.
Other exact fits reuse ratio or squared comparisons. Fixed-location
discrete Laplace uses a polynomial sign test.

For $n<2^{64}$ the signed sum and sum of squares need at most 2162 and
4260 magnitude bits respectively. The [written bounds](../validation/rounding/native/exact64.md#bound-on-every-integer)
cover the larger shifted products and cuts too. The storage limit is
4608 bits per magnitude. A new target must bound **every intermediate**
and establish nonnegative subtraction. Debug assertions alone do not
establish either property.

## Enclosures and score signs

The [shared primitives](../validation/rounding/native/certification64.hpp)
use two binary64 parts to represent a center. The pair carries no error
bound by itself. Each family supplies a radius or proves a comparison.

* `inside({hi,lo}, radius)` checks the entire interval centered at
  $\mathrm{hi}+\mathrm{lo}$ against the cell of $\mathrm{hi}$.
  The two gaps can differ at a power of two. TwoSum retains the residual
  of each endpoint comparison. The least spacing and signed zero have
  separate rules.
* `Cell::contains` uses the signs of the target minus the lower and upper
  cuts. An interval containing zero does not establish equality. The
  [held fitter](../validation/rounding/native/held64.hpp) returns an
  unresolved decision when it cannot separate a score from zero.

The [profile error analysis](../validation/rounding/native/binary64.md#arithmetic-assumptions-and-hand-bounds)
covers the custom log and exp reductions, [generated tables](../validation/rounding/native/tables64.py),
weighted moments and reconstruction. The [logistic](../validation/rounding/logistic.md#native-bounds),
[log-logistic](../validation/rounding/llogistic.md) and
[held](../validation/rounding/held.md) analyses have distinct guards.
These paths cap samples at $2^{24}$. Range and conditioning checks can
also force `Unresolved`.

Use strict binary64 evaluation, nearest-even rounding, gradual underflow
and explicit fused operations where required. The
[build and test instructions](../validation/rounding/native/certification64.md#reproduce)
use `-fno-fast-math -ffp-contract=off`. Runtime checks cannot detect all
compiler transformations. The standard library and the shared integer
header suffice for exact comparisons. Arb runs separately for validation,
table generation and higher-precision retries.

## Verification boundary

[ExactAccumulator](../lean/UnivariateML/Generic/ExactAccumulator.lean)
models carry propagation and proves the moment bounds.
[Binary64](../lean/UnivariateML/Generic/Binary64.lean) proves that the
word-derived cells imply nearest-even selection.
[Normal.joint_binary64](../lean/UnivariateML/Family/NormalRounding.lean)
uses successful integer tests to certify both finite candidate words for
a nonconstant finite sample. The [axiom audit](../validation/rounding/Audit.lean)
lists the declarations checked.

[Binary64Search](../lean/UnivariateML/Generic/Binary64Search.lean) proves
a bound of 63 comparisons. With exact comparisons it characterizes
overflow, and with the right sign it proves nearest-even finite results.
[FixedMagnitude](../lean/UnivariateML/Generic/FixedMagnitude.lean) and
[FixedProduct](../lean/UnivariateML/Generic/FixedProduct.lean) prove the
modeled integer operations under their capacity conditions.
[NormalCapacity](../lean/UnivariateML/Family/NormalCapacity.lean) bounds the
joint normal operands. [NormalFit](../lean/UnivariateML/Family/NormalFit.lean)
derives the exact comparison and sign hypotheses from the moments.
The profile kernels still rely on written bounds and tests. A proof of cell
membership for a given input and a proof that refinement will succeed
on every input are separate results.
