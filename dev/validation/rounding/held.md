# Conditional binary64 MLE certificates

[Tracker #90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Contract](README.md) · [Arb implementation](held.py) ·
[Native implementation](native/held64.hpp) · [Fixtures](held.jsonl)

Each row below gives two fits. Hold one column fixed and estimate the other.
The Fréchet threshold is always held at a finite binary64 value, default zero.
A free threshold, all-held likelihood evaluation and package integration
are outside this experiment.

| Family | Center | Other coefficient | Observation y | Predictor t |
|---|---|---|---|---|
| gumbel | mu | sigma | x | $(a-y)/s$ |
| logis | location | scale | x | $(a-y)/s$ |
| weibull | scale | shape | x | $k\log(y/a)$ |
| frechet | sigma | lambda | $x-\mu$ | $k\log(a/y)$ |
| llogis | scale | shape | x | $k\log(a/y)$ |

Here a denotes the center, s the spread on the real axis, and k the
shape. All observations and held values must be finite. Require a
nonempty sample, positive s and k, and positive a and y on the log axis.
The Fréchet difference is taken on the exact input bits.

From this directory, for example,

```python
from held import verify
from verifier import decode

r = verify([1., 2., 3.], "weibull", held={"shape": 1.})
assert r["free"] == "scale" and decode(r["candidate"]) == 2.
assert verify([1., 2., 3.], "weibull", held={"shape": 1.},
              candidate=2.)["decision"] == "certified"
r = verify([1., 2., 3.], "frechet", held={"mu": -1., "sigma": 2.})
assert r["free"] == "lambda" and r["decision"] == "certified"
```

## Why two cut signs suffice

Let $f(t)=\tanh(t/2)$ for the two logistic families and
$f(t)=\exp(t)-1$ otherwise. Up to additive constants the negative log
likelihood on the working axis is
$-n\log b+\sum_i L(t_i)$ with $L'=f$, $b=1/s$ or $b=k$.
The Jacobians of the data transforms are constant in the fitted parameters.

* With b fixed solve $\sum f(t_i)=0$. This is strictly increasing in
  a except for Weibull, where it is strictly decreasing. The two data
  extremes bracket the root, and the derivative of the loss changes
  from negative to positive there. A constant sample gives that same
  center exactly. Equivalently Gumbel location is
  $-s\log(\operatorname{mean}\exp(-y/s))$. Weibull and Fréchet scales
  are power means of orders k and $-k$, respectively.
* With a fixed write $t_i=b d_i$. The log likelihood derivative in b
  is $n/b-\sum d_i f(bd_i)$, strictly decreasing by differentiation.
  If all distances vanish the likelihood is unbounded as b increases.
  Otherwise $\sum t_i f(t_i)-n$ increases strictly from $-n$ to infinity,
  since each nonzero term has positive derivative and diverges.
  This establishes a unique attained maximum even for a constant sample
  away from a. Reverse the comparison for the reciprocal coordinate s.

Evaluate these monotone equations **at the exact public rounding cuts**.
The sign recorded is always target minus cut. Apply the [cell ownership
rules](README.md#exact-cuts) including signed zero and the overflow cut.
A supplied candidate needs no root solve. To find a candidate, bisect
the ordered finite binary64 words at their upper cuts, then check both
sides again. A positive real estimate rounding to zero is flagged outside
the parameter domain. Inconclusive means an arithmetic budget ran out.

The Arb path forms dyadic differences before rounding, uses positive
log1p increments, and retries ambiguous comparisons through 3072 bits.
For logistic center scores split off the integer sign sum and add
$-2\operatorname{sign}(t)e^{-|t|}/(1+e^{-|t|})$ separately. This
preserves small tails between separated middle observations. A positive
exponential argument above n dominates the other center terms. For the
other equation $|t|>n+2$ alone implies $tf(t)>n$ for both choices of f.

Exact controls include constant centers, paired logistic sums,
[log-logistic products](llogistic.md#exact-scale-and-midpoint-exclusion)
and integer power means up to order 16 in absolute value. For the latter
compare rational moments with the same power of the cut, reversing order
for a negative power. These controls handle true ties such as a Weibull
scale at held shape one on two adjacent words. There is no universal
termination claim for all transcendental comparisons.

## Native test and assumptions

The [driver](native/check_held64.py) exposes `fit64(sample, family, held=...)`.
The C++ entry is `held64::fit(span, family, free, fixed, mu)` with
`Free::Center`, `Free::Spread` or `Free::Shape` as applicable. The scalar
prototype bisects in ordinary doubles, tries up to 64 nearby words and
accepts only strict double-double signs at both cuts. Library log, tanh
and expm1 affect the proposal alone. Unresolved triggers Arb on the
original observations and held bits. The driver returns the free word
and held words separately. Use the result only after checking the
decision and parameter domain.

These are hand bounds under the [existing binary64 kernel assumptions](native/binary64.md#arithmetic-assumptions-and-hand-bounds).
There is no machine-checked proof of either implementation.

1. Require $n\le2^{24}$, input and held magnitudes at most $2^{16}$,
   positive held parameters and positive-axis gaps at least $2^{-16}$,
   and candidate magnitude in $[2^{-16},2^{16}]$. TwoSum represents
   each cut exactly and preserves the Fréchet gap. The guarded positive
   operands at the cuts lie in $[2^{-17},2^{18}]$.
2. Subtract the leading parts with TwoSum. For the log ratio, the
   low-part additions cost below $10^{-29}$ times the larger operand
   by the double-double sum bound. If the ratio is near one, the small
   log1p formula bounds the induced absolute log error by
   $3\cdot10^{-29}$. Otherwise relative gap error contributes at most
   $3\cdot10^{-29}$ absolute in the log since the derivative in the
   gap is the reciprocal of the larger operand. Add the kernel error
   $4\cdot10^{-27}|\log(a/y)|$ and multiply by k. In real coordinates
   subtracting the observed double from the leading part of a is exact
   as a pair, then add the trailing part. Its magnitude is at most
   $2^{-36}$ and the division costs at most $32\cdot2^{-106}$ relative.
   In either case allow $10^{-23}+10^{-25}|t|$ absolute in t, including
   negligible underflow terms.
3. For computed $|t|\le60$, exponential relative error is below
   $10^{-26}$ at the computed argument. The derivative of expm1 is
   $1+f$ and that of tanh here is at most 1/2. For $tf(t)-1$ use
   derivative $f+tf'$ and $|t|\le60$. These give per-term error below
   $10^{-21}(1+|\mathrm{term}|)$ including double-double operations.
   Above 60 a positive exponential dominates even $2^{24}$ negative
   units. Otherwise replacing f by its limiting sign costs below
   $2\cdot10^{-26}$ in f, or $2\cdot10^{-24}$ in its product with t
   by exponential decay. For a large t the predictor error is also
   small relative to the product.
4. At most 16 sequential additions and 20 pairwise merges cost below
   $10^{-29}$ times the sum of absolute terms. Require the high sum to
   exceed $10^{-20}(n+\sum |\mathrm{term}_{hi}|)$ in magnitude. The
   factor ten covers rounding of the magnitude sum, threshold and high
   parts. Ambiguous signs, including exact ties, go to the Arb path.

## Reproduction

From this directory use Python 3.11+, python-flint 0.9.0 and mpmath.

```sh
python3 check_held.py
cd native
g++ -std=c++17 -O3 -march=native -fno-fast-math -ffp-contract=off \
    -I../../../../univariateML-cpp/include check_held.cpp -o /tmp/held64
python3 check_held64.py
```

[Arb tests](check_held.py) certified 223 samples and excluded 446 adjacent
wrong words. For 160 ordinary samples the 220-bit mpmath closed forms
or independent scalar solves agreed. This is numerical evidence.
Of 223 searches, 221 used 96 bits. A logistic gap at the least positive
spread needed 768 bits. Gumbel location with adjacent data and maximum
finite spread needed 1536 bits to distinguish the root from a midpoint.

The native build certified 374 of 446 forward and reverse runs directly,
including all 320 ordinary runs. Arb resolved the other 72. All ten
additional 1001-point tests passed natively and were rechecked at the
public cuts with Arb. The checks also cover invalid inputs, unbounded
fits, exact ties, signed zero, rounded scale zero, overflow, budget
exhaustion and replay. Counts describe this selected corpus.

## Lean held replay

The [portable verifier](certificates/README.md) reads the original sample,
held word and any Fréchet threshold independently of the C++ response.
The [wire format](certificates/FORMAT.md) names each fit by its free
coordinate. For logistic location the producer first tries exact pairing
in reverse order. This also works when the ordinary strict signs defer.

[Held.check_correct](../../lean/UnivariateML/Family/HeldCheck.lean)
covers both directions in each of the five rows above. Acceptance proves
that the full conditional maximizing set is a singleton and the candidate
is the nearest-even binary64 word of its member. The inputs are the
original words, a family, the free coordinate, the held word and a
threshold word (zero outside Fréchet). For Fréchet the subtraction
precedes all rounding and the threshold remains fixed.

The [score checker](../../lean/UnivariateML/Family/HeldScores.lean)
works on the transformed observations below. It verifies supplied
logarithm and exponential boxes using the [rational Taylor bounds](../../lean/UnivariateML/Generic/RationalExp.lean).
Write $c$ for the transformed center and $k$ for shape or reciprocal
spread. Let $r_i$ be transformed observation minus transformed center.
The scores are $F=\sum f(kr_i)$ and $G=\sum(r_i f(kr_i)-1/k)$.
In the table, E means $f(t)=\exp(t)-1$ and S means $f(t)=1-2/(1+\exp t)$.
Each pair of signs is ordered by the lower and upper **public** cut.

| Conditional proof | Observation | Center | Response | Free center, F | Free shape or spread, G |
|---|---|---|---|---|---|
| [Weibull](../../lean/UnivariateML/Family/WeibullHeld.lean) | $\log x$ | $\log a$ | E | +, − | −, + |
| [Gumbel](../../lean/UnivariateML/Family/GumbelHeld.lean) | $-x$ | $-a$ | E | −, + | +, − |
| [Fréchet](../../lean/UnivariateML/Family/FrechetHeld.lean) | $-\log(x-\mu)$ | $-\log a$ | E | −, + | −, + |
| [Logistic](../../lean/UnivariateML/Family/LogisticHeld.lean) | $x$ | $a$ | S | +, − | +, − |
| [Log-logistic](../../lean/UnivariateML/Family/LogLogisticHeld.lean) | $\log x$ | $\log a$ | S | +, − | −, + |

The logistic response is odd. This lets the Lean checker reverse the
predictor used in the earlier native description for the two S rows.
With a free shape or spread, a positive G at one probe excludes the
all-zero residual case. The strict test can defer on ties, overflow,
nonpositive cuts of a positive parameter or insufficient precision.
[Held.reflection_correct](../../lean/UnivariateML/Family/HeldReflection.lean)
also accepts exact centers from a verified logistic reflection pairing
with spread held, including ties and signed zero. A failed check is
inconclusive. Neither theorem verifies compiled execution or guarantees
that a witness can always be found.

After the [Lean build](README.md), run from the repository root. Set
`BOOST_INCLUDE` if the Boost headers are outside the system search path.

```sh
g++ -O3 -std=c++17 -fno-fast-math -ffp-contract=off -IunivariateML-cpp/include \
  ${BOOST_INCLUDE:+-isystem "$BOOST_INCLUDE"} dev/validation/rounding/native/check_held.cpp -o /tmp/heldpair
export LEAN_NUM_THREADS=1
export LEAN_PATH="$(cd dev/lean && lake --packages=/workspace/lean-cloud/packages.json env printenv LEAN_PATH)"
python3 dev/validation/rounding/check_held_pair.py /tmp/heldpair --reflection
```

The [driver](check_held_pair.py) supplies 90-digit Decimal proposals on
a rational grid. Lean checks the bounds with reduction factor 6 and 34
Taylor terms. All 30 native candidates passed, three per configuration.
Samples include duplicates, constant data, negative locations and an
exact Fréchet excess of $1+2^{-53}$. On all-ones samples the log interval
$[0,0]$ also passed. The native pilot deferred all four additional
symmetric logistic samples. Lean certified both midpoint parities,
positive zero and a repeated symmetric sample using rational pairings.
All 237 negative checks failed acceptance, including adjacent words,
corrupted bounds, zero residuals for free shape or spread, invalid
holds, nonfinite inputs and pairings that reuse a partner.
