# Fixed-width exact binary64 fits

[Entry points](fit64.hpp) · [Dyadic accumulator and solver](exact64.hpp) ·
[Shared integer operations](../../../../univariateML-cpp/include/cppunivariate/core/fixed_uint.hpp) ·
[Exact Python controls](../exact.md) · [Absolute deviations](../conditional.md#fixed-locations)

This C++17 pilot adds 14 fits to the [native certification API](certification64.md).
The accumulator and midpoint search use only fixed-size storage and the
standard library. No division of large integers or numerical root extraction
is required. The package's Bhattacharyya fitter also uses the extracted
integer primitives. Its statistical and rounding contract is unchanged.

```cpp
#include "fit64.hpp"

const double data[] = {1., 2., 3.};
const cppunivariate::span x{data, 3};
const auto normal = certified64::fit(x, certified64::Family::Normal);
const auto rate = certified64::fit_exponential(x);
const std::int64_t counts[] = {0, 2, 4};
const auto binomial = certified64::fit_binomial({counts, 3}, 4);
```

Use the following calls in namespace `certified64`. Real observations are
finite binary64 values. For counts use `Counts`, a span of signed 64-bit
integers. This preserves integer values beyond the exact consecutive
integer range of a double. The Python oracle supports larger integers.

| Calls | Parameters returned in order |
| --- | --- |
| `fit(x, Family::Normal)` | mean, sd |
| `fit(x, Family::HalfNormal)` | minimum, sigma |
| `fit_held(x, family, Free::Center, scale)` for either above | mean or minimum |
| `fit_held(x, family, Free::Spread, location)` for either above | sd or sigma |
| `fit_held(x, Family::Laplace, Free::Spread, mu)` | sigma |
| `fit_exponential(x)`, `fit_rayleigh(x)` | rate or sigma |
| `fit_counts(k, CountFamily::Poisson)`, `fit_counts(k, CountFamily::Geometric)` | lambda or probability |
| `fit_binomial(k, size)`, `fit_negative_binomial(k, size)` | probability for held int64 or binary64 size respectively |
| `fit_discrete_laplace(k, location)` | scale at held int64 location |

Only Certified returns coefficients. Also inspect `in_domain` before
evaluating a distribution. A positive scale can round to zero and a
discrete Laplace scale can round to one. OutOfRange indicates overflow
of at least one rounded coefficient. Unbounded covers zero residual with
free continuous scale and the all-zero exponential sample. Unattained
covers all observations at the held discrete Laplace location. Multiple
means all admissible free coefficients tie, either for Rayleigh with at
least one zero or for compatible size-zero binomial families. Invalid
covers empty inputs, inadmissible holds and support violations. An
unsupported floating-point environment gives Unresolved. These numerical
tests and hand bounds have no Lean proof of the C++ implementation.

## Bound on every integer

For $h=2^{-1074}$, each finite input is $Xh$ with $|X|<2^{2098}$.
Use $n<2^{64}$. The accumulator deposits a significand at its binary
offset, or a pair of 64-bit words for a product, splitting signs before
cancellation. The magnitudes of $S=\sum X_i$ and $Q=\sum X_i^2$ need
at most 2162 and 4260 bits. The exact normal variance is
$(nQ-S^2)h^2/n^2$. Both operands fit in 4324 bits. The held-center
expansion and its separate sign sums are bounded by $4n\max(|X_i|,|C|)^2$
with the maximum taken over all observations and the center. This needs
at most 4262 bits. The Bhattacharyya code retains its own grid and widths.

The upper cut of a positive word, including zero, is $K 2^{-1075}$,
where $K=(2m+1)2^s$ for significand m and shift s on the h grid.
The same formula at the largest word uses the virtual successor
$2^{1024}$. Thus K needs at most 2100 bits. Search the ordered words
up to the infinity sentinel with at most 63 midpoint comparisons.
An exact tie goes to the even word. Apply the sign at the end, preserving
negative underflow and mapping exact zero to positive zero.

* For a ratio $A 2^{-e}/B$ compare $A 2^{1075-e}$ with $BK$.
  The largest denominator among these fits needs at most 2163 bits
  (including negative binomial mass plus total on the h grid).
  The left side needs at most 3238 bits even before exploiting scale.
* For square roots compare $A 2^{2150-e}$ with $BK^2$. Here e is 2148
  and B needs at most 128 bits. The left and right sides need at most
  4326 and 4328 bits respectively.
* For discrete Laplace, $D=\sum |x_i-\mu|<2^{128}$. For cuts below
  one compare $D 2^{2150}$ with $K(DK+2n 2^{1075})$. Both sides
  fit within 2280 bits. Larger cuts exceed the target.

All fit within 72 unsigned 64-bit words per magnitude (576 bytes).
The generic primitives require the caller to establish capacity and
nonnegative subtraction. Debug assertions check final carry and borrow.
Reciprocal sums with growing odd denominators are outside this design.

## Lean coverage

[ExactAccumulator](../../../lean/UnivariateML/Generic/ExactAccumulator.lean)
models carry propagation by division and remainder. Under the input bounds
above, Lean proves that 72 words suffice for the positive and negative
sums and the sum of squares. Its half-step is $2^{-1075}$, half the $h$
used above. For consecutive grid points $m2^s h$ and $(m+1)2^s h$,
`prefer_upper` proves that crossing the cut, or hitting it with odd $m$,
is equivalent to choosing the closer point with ties to even.

For a nonconstant sample, [Normal.joint_cells](../../../lean/UnivariateML/Family/NormalRounding.lean)
uses the exact $S$ and $Q$ to locate the unique real MLE in two supplied
cells. For each signed mean cut $K$, compare $2S$ with $nK$. For each
nonnegative sd cut $K$, compare $4(nQ-S^2)$ with $n^2K^2$. The sd test
therefore uses the exact mean even when the returned mean rounds away from it.

[Binary64](../../../lean/UnivariateML/Generic/Binary64.lean) derives the
exponent, fraction and parity from natural-number words using the same
masks as the native pilot. The successor identity covers subnormals and
changes of binade. At the infinity sentinel it gives the virtual magnitude
$2^{1024}$. The two neighboring cuts suffice to prove minimum squared
distance among all magnitudes through that sentinel, with even parity
required at a tie. The sign follows the real target. Exact zero belongs
to positive zero and a negative target can underflow to negative zero.

`Normal.joint_binary64` takes finite sample words with distinct decoded
values, finite candidate words with a clear sd sign bit, and the two
integer interval checks. It derives the coordinates, bounds, cuts and
ownership flags internally and proves both candidates round the unique
MLE correctly.

[Binary64Search](../../../lean/UnivariateML/Generic/Binary64Search.lean)
bounds the number of probes by 63 independently of the comparator.
With exact cut comparisons, the result is absent exactly at or above
the last midpoint. A finite result rounds correctly when supplied
the true sign, including negative underflow.

[FixedMagnitude](../../../lean/UnivariateML/Generic/FixedMagnitude.lean)
models bounded words, carries, bit deposits, comparison and subtraction.
[FixedProduct](../../../lean/UnivariateML/Generic/FixedProduct.lean)
builds the two-word product from four half-word products and sums
shifted terms with indexed addition. The full product must fit.
[NormalCapacity](../../../lean/UnivariateML/Family/NormalCapacity.lean)
bounds the joint normal operands for every finite probe and proves
$S^2 \le nQ$, so the variance subtraction is nonnegative.

[WordFit.fit_correct](../../../lean/UnivariateML/Family/NormalFit.lean)
composes the proofs for [#101](https://github.com/JonasMoss/univariateML/issues/101).
The input is a function from a finite index set to natural-number words.
The [outcome contract](../../../lean/UnivariateML/Family/NormalOutcome.lean)
classifies empty samples, sizes of at least 2⁶⁴ and nonfinite or oversized
words as invalid. A valid constant sample gives unbounded likelihood.
All other valid samples produce both nearest-even words of the same unique
global maximum and a flag equivalent to positivity of the decoded sd.

[NormalSigns](../../../lean/UnivariateML/Family/NormalSigns.lean) derives
the comparison signs and identifies constant data by zero variance.
[NormalCompare](../../../lean/UnivariateML/Family/NormalCompare.lean)
implements the tests with 72-word arithmetic and proves that skipping
zero products preserves every digit. [NormalRange](../../../lean/UnivariateML/Family/NormalRange.lean)
rules out overflow. The mean and sd are each bounded in magnitude by the
root mean square of the observations, strictly below the overflow cut.

The model uses mathematical integers to decode words, form grid terms,
combine sign sums and test for zero variance. It uses the bounded carry
model for accumulation and re-encodes the operands before each comparison.
It multiplies by two or four where C++ shifts. The proof leaves C++ object
representation, indexing, machine execution and available resources
unchecked. See the [audit instructions](../README.md).

## Joint normal replay

From the repository root after the [Lean build](../README.md), with the
pinned toolchain on PATH and the default cloud dependency setup, run

```sh
g++ -std=c++17 -O3 -DNDEBUG -fno-fast-math -ffp-contract=off \
  -IunivariateML-cpp/include dev/validation/rounding/native/check_exact64.cpp -o /tmp/nfit-exact
export LEAN_NUM_THREADS=1
export LEAN_PATH="$(cd dev/lean && lake --packages=/workspace/lean-cloud/packages.json env printenv LEAN_PATH)"
python3 dev/validation/rounding/check_normal_fit.py /tmp/nfit-exact --extra 64
```

The [driver](../check_normal_fit.py) compares the [Lean program](../NormalReplay.lean),
native C++ and exact Python rational controls. It checks the status,
both words and the domain flag. Cases include a negative mean rounding
to negative zero, midpoint ties of both parities, adjacent values near
the finite maximum and signed zeros. The optional extra samples draw
finite words with seed 101. The default 22 cases and 64 extra cases
agreed on all fields. Of 79 certified pairs, three had sd rounding to
zero. Three samples gave unbounded likelihood and four were invalid.
These results check implementation agreement on the replay inputs.
Allow several minutes for the extended run under the Lean interpreter.

## Ten additional configurations

[Issue 102](https://github.com/JonasMoss/univariateML/issues/102) extends
the [search proof](../../../lean/UnivariateML/Generic/Binary64Search.lean)
to ten more calls. The inputs are the sample and any held parameter.
No candidate words or comparison signs are supplied.

[ScalarFit](../../../lean/UnivariateML/Generic/ScalarFit.lean) uses the
half-step $u=2^{-1075}$. If $vd=au$ for a nonnegative target and a positive
denominator, compare $a$ to $dK$. If $v^2d=au^2$, compare $a$ to $dK^2$.
In either case equality goes to the even neighbor. The sign of a held-sd
normal mean is handled by the existing signed search.

| Lean model | Statistical decisions |
| --- | --- |
| [NormalHeldFit](../../../lean/UnivariateML/Family/NormalHeldFit.lean) | At positive held sd the free mean exists even on constant samples. At a held mean, zero residual gives unbounded likelihood. |
| [HalfNormalFit](../../../lean/UnivariateML/Family/HalfNormalFit.lean) | The free endpoint is the sample minimum, with zero canonicalized to +0. A held endpoint above any observation is invalid. A free scale uses the same [residual RMS](../../../lean/UnivariateML/Family/NormalDistance.lean) as normal. |
| [PositiveFit](../../../lean/UnivariateML/Family/PositiveFit.lean) | All zeros give an unbounded exponential likelihood. For a valid Rayleigh sample containing zero, every positive scale maximizes the likelihood. Rayleigh scale cannot overflow. |
| [CountFit](../../../lean/UnivariateML/Family/CountFit.lean) | Counts and held binomial size retain their signed 64-bit input range. For valid size zero every probability in $[0,1]$ maximizes. The Poisson, geometric and fixed-size binomial estimates cannot overflow. |

The proofs classify the input, identify the global maximizer or exceptional
outcome, and account for the rounded parameter domain. An exact positive
scale may round to zero. Unbounded likelihood, a rounded zero and overflow
are three separate outcomes. The new scalar searches use mathematical
integers. The fixed-width normal mean comparator is reused when sd is
held. [ExactCapacity](../../../lean/UnivariateML/Family/ExactCapacity.lean)
bounds the scalar operands, including the final three configurations below.
[NativeWord](../../../lean/UnivariateML/Generic/NativeWord.lean) models
unsigned field extraction and single-limb steps. The correspondence between
complete compiled loops and mathematical integers remains open.

## Final three configurations

These three proofs bring the total to 14 exact configurations. Each
uses mathematical integers. The proofs leave the native limb operations
and compiled execution outside their scope.

* [Laplace](../../../lean/UnivariateML/Family/LaplaceFit.lean) takes
  binary64 data and a held binary64 location. The scale is the mean
  absolute deviation. Zero total distance gives unbounded likelihood.
  A positive scale may round to zero or overflow.
* [Discrete Laplace](../../../lean/UnivariateML/Family/DiscreteLaplaceFit.lean)
  takes signed 64-bit data and location. With zero distance the supremum
  is unattained. For positive total distance $D$, the unique scale $b$
  satisfies $D(1-b^2)=2nb$. At a cut $k/e$ below one, compare $De^2$
  with $k(Dk+2ne)$. The right side increases strictly with nonnegative
  $k$, so the sign orders the root and the cut. A rounded one lies
  outside the open scale domain.
* [Negative binomial](../../../lean/UnivariateML/Family/NegBinomialFit.lean)
  takes nonnegative signed 64-bit counts and a held binary64 size $r$.
  At size zero, all-zero data admit every probability in $(0,1]$ and
  a positive count is invalid. For positive size the unique probability
  is $nr/(nr+\sum x_i)$. A rounded one is admissible. A rounded zero
  is outside the domain.

After the [Lean build](../README.md), follow the compiler and environment
commands in [joint normal replay](#joint-normal-replay), then run

```sh
python3 dev/validation/rounding/check_fit_batch.py /tmp/nfit-exact --full
```

The [driver](../check_fit_batch.py) sends original inputs for all 13
configurations beyond joint normal to [Lean](../BatchReplay.lean) and C++.
It checks outcomes, coefficient words and domain flags against exact
Python controls. The 91 base cases exercise ties, overflow, signed zero,
invalid holds and counts above $2^{53}$. The full run adds 16 samples
per configuration with seed 9100. All 299 cases agreed. There were 254
certified results, 28 invalid inputs, seven overflows, five unbounded
likelihoods, four multiple maxima and one unattained supremum. Of the
certified results, 24 rounded outside the parameter domain.

## Reproduction

From this directory, with python-flint available for the Laplace driver,

```sh
flags="-std=c++17 -fno-fast-math -ffp-contract=off -I../../../../univariateML-cpp/include"
g++ $flags -O3 -DNDEBUG check_exact64.cpp -o /tmp/exact64
python3 check_exact64.py /tmp/exact64
g++ $flags -O1 -fsanitize=undefined -fno-sanitize-recover=all check_exact64.cpp -o /tmp/exact64-ubsan
python3 check_exact64.py /tmp/exact64-ubsan
```

The [driver](check_exact64.cpp) and [cross-check](check_exact64.py) compare
83 raw triples (sum, sum of squares, squared sum) with Python integers.
The 1,156 fits include signed underflow, halfway cases, adjacent overflow
inputs, reversed exponent ladders and both int64 extremes. They returned
1,015 certified results (93 outside the model domain), 81 invalid inputs,
42 unbounded likelihoods, 12 overflows, five ties and one unattained limit.
Both builds matched every reference status, domain flag and coefficient word.

[Paired normal benchmarks](normal64.md) compare exact rounding with two ordinary algorithms and the package fitter.
