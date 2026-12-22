# What it takes to round a maximum likelihood estimate

[Handbook](README.md) · [Proof inventory](proof-status.md) · [Reproducible experiments](benchmarks.md)

Take two consecutive binary64 numbers near one. Fit a logistic distribution
to the pair. Then fit a log-logistic distribution to the very same data.
Both likelihoods have a unique maximum. In both fits, symmetry determines
one coefficient exactly. Yet **the last bit can change when we change
models**, even though the two exact answers differ by far less than one
floating-point step.

This example explains much of what we learned in building correctly
rounded estimators for the first [29 configurations across 15 families](coverage.md).
The work lives in a research implementation. The installed package retains
its [existing accuracy contract](../design/accuracy-contract.md).

## Two observations and the last bit

Write the observations as $a<b$, their midpoint as $M=(a+b)/2$ and
their half-gap as $h=(b-a)/2$. Reflection about $M$ swaps the observations.
Uniqueness therefore forces the logistic location to equal $M$. This is
an exact tie between two binary64 numbers. Round to the one with an even
last significand bit.

On the log axis the same reflection argument gives the mean of the two
logs. Back on the original scale, the log-logistic scale is $G=\sqrt{ab}$.
How far is it from the rounding boundary?

$$
M-G=\frac{M^2-ab}{M+G}=\frac{h^2}{M+G}.
$$

Since $a<G<M$, the rounded scale is always $a$. Take $a=1+2^{-52}$
and $b=1+2^{-51}$. Now $a$ is odd and $b$ is even. Logistic location
rounds **up** to $b$, while log-logistic scale rounds **down** to $a$.
The distance from $G$ to the midpoint is about $2^{-107}$. Even a very
accurate evaluation of the geometric mean can lose the deciding bit.

This calculation suggested a practical fix. Bound the positive correction
to the midpoint directly. The [native implementation](../validation/rounding/llogistic.md)
recovered all 16 previously unresolved adjacent log-logistic pairs in our
stress sample. The shape still needs its own check. Symmetry settles only
one of the two coefficients.

## Start with the maximizing set

We initially asked which families have a unique maximizer given enough
distinct data. That question determines what a numerical answer could mean.
A constant sample in the normal location-scale family lets the likelihood
grow without bound as scale tends to zero. More iterations cannot supply a
finite maximizer. In other models several stationary points may compete
with one another and with a limiting distribution.

Three kinds of equality repeatedly arose.

| Question | Example | What settles it |
|---|---|---|
| Do two candidates have the same likelihood? | Two stationary Lomax rates | A global comparison of heights, including any competing boundary |
| Is a coefficient exactly at a rounding midpoint? | Logistic location for the pair above | Reflection and parity |
| Can rounding erase a distinction in the model? | A positive fitted standard deviation rounds to zero | Separate the exact statistical outcome from the domain of the rounded answer |

For the third case, let $\delta=2^{-1074}$, the smallest positive
binary64 number. On the sample $0,\delta$ the normal MLE has mean and
standard deviation both equal to $\delta/2$. Both round to positive zero.
The real maximizer exists and is unique. Using its rounded coefficients
as parameters of a normal density would nevertheless be invalid. This
is why the [API](architecture.md) returns a separate domain flag.

The distinction matters for harder families as well. On positive algebraic
Lomax data the [comparison with the optimized exponential limit](../research/transcendence/README.md)
excludes a stationary tie with that limit unconditionally. Our argument
excluding equal heights at two distinct stationary rates assumes real
Schanuel. Even with that assumption one still has to find the candidates
and establish which one wins. A theorem about unequal heights supplies
no numerical bound on their separation.

## Turn the global argument into a rounding test

For an interior binary64 word, take the exact midpoints to its predecessor
and successor. These are the two cuts that decide whether the word is
correct. Parity decides ownership of either endpoint. At a power of two
the two gaps can differ. The [arithmetic rules](arithmetic.md) also handle
signed zero, subnormal values and overflow.

This gives the implementer considerable freedom. Use any efficient method
to propose the word. Then ask whether the **real public coefficient**
belongs to that word's rounding cell. Every free coefficient must refer to
the same global maximizer of the likelihood for the original input words.

### Sometimes we can remove approximation entirely

Every finite binary64 observation is an integer multiple of $\delta$.
Write $x_i=\delta z_i$, $S=\sum_i z_i$ and $Q=\sum_i z_i^2$. For
a nonconstant normal sample the MLE satisfies

$$
\hat\mu=\delta S/n,\qquad
\hat\sigma^2=\delta^2(nQ-S^2)/n^2.
$$

Comparing the mean with a dyadic cut takes integer arithmetic. For the
standard deviation, square a nonnegative cut and clear denominators.
The comparison remains exact even when almost all significant digits
would disappear in a floating-point subtraction of moments. Equality is
an ordinary comparison result.

This approach extends to ratios, square roots and observed endpoints.
[Fourteen configurations](proof-status.md) have executable Lean proofs
of their outcomes. The proof of an integer algorithm and the evidence
that compiled C++ implements it faithfully are distinct parts of the work.

### A nonlinear fit can have a short certificate

For positive, nonconstant Weibull data put $z_i=\log x_i$. After profiling
out scale, the score per observation for shape $k>0$ is

$$
F(k)=\frac1k+\bar z-\sum_i w_i(k)z_i,\qquad
w_i(k)=\frac{e^{kz_i}}{\sum_j e^{kz_j}}.
$$

Differentiating gives $F'(k)=-1/k^2-\operatorname{Var}_{w(k)}(z)<0$.
At zero from the right the score tends to positive infinity. At infinity
it tends to $\bar z-\max_i z_i<0$. So there is exactly one root and
the profile increases before it and decreases afterward.

Two rigorously checked signs now bracket the global optimum. The fitted
scale at shape $k$ is the power mean
$((\sum_i x_i^k)/n)^{1/k}$, increasing in $k$. Bounds at those same
two probes can therefore settle both scale cuts as well. A verifier can
check this evidence without reproducing the optimizer's iteration history.

[The same argument](../validation/rounding/profiles.md) works on transformed
coordinates for Gumbel and fixed-threshold Fréchet. The transformed log
observations are $-x_i$ and $-\log(x_i-\mu)$ respectively. Decreasing
maps reverse the cuts. The Fréchet threshold stays fixed throughout.

Those details matter. In one [Fréchet regression case](../validation/rounding/certificates/check_scalar_grids.py)
two distinct observations have exact excesses that round to the same
binary64 value. Subtract the threshold in ordinary floating point first
and the transformed sample appears constant. The checker reconstructs
the excesses from the original words. A transformation can preserve the
whole mathematical problem while its rounded implementation destroys it.

### How much evidence does a fit need?

For [joint logistic fits](../validation/rounding/logistic.md) we can bound
the signs of two scores on the four faces of a rectangle in location and
precision. The signs establish a root inside the rectangle. The likelihood
argument identifies it as the unique global solution. Log-logistic fits
use the same geometry on the log axis, with extra bounds to return to
the public scale. Exact reflection can replace one pair of sign checks.

[Holding one parameter fixed](../validation/rounding/held.md) changes the
optimization problem. In the ten held profile configurations we can often
test the free score directly at the two public cuts. The held word belongs
to the request. Substituting the rounded value from a joint fit would
silently change the question.

## Why transcendence appeared

Suppose we can enclose a coefficient in intervals of arbitrarily small
width. If the coefficient is strictly inside a rounding cell, eventually
an enclosure will lie inside that cell. If the coefficient equals a cut,
every interval in the sequence might straddle it. Uniqueness and the
ability to compute arbitrarily many digits leave this equality question
open.

Every finite binary64 midpoint is rational. Proving a particular
coefficient irrational rules out all those equalities at once. Our
[written midpoint arguments](../research/transcendence/rounding.md)
illustrate three different outcomes.

* For nonconstant rational Gumbel data both coefficients are irrational.
* For nonconstant rational logistic data the location is rational exactly
  in the reflection-symmetric case. That exception gives an exact test.
* For positive nonconstant algebraic Weibull data the shape is irrational.
  Our transcendence argument for scale assumes real Schanuel. Unconditional
  midpoint exclusion for scale remains open here.

These results concern eventual separation under sufficiently precise
refinement. They give no fixed precision budget. Conversely, a successful
strict comparison on a particular sample needs no conjecture about every
possible sample. This is why we could make progress on verified fits
while the general arithmetic questions remained open.

## When a better approximation makes a worse witness

We learned this most clearly from three Weibull failures on a second
ordinary sample set. The shape estimates agreed with Arb. Our probes were
so close to the root that the bounds on the residual still included zero.
Inside the proposed rounding cell there was room to move farther away.
Doing so increased the signal in the sign test. All three checks passed
without changing either reported coefficient.

The [paired experiments](../validation/rounding/certificates/improvements.md)
exposed two more ways to improve the evidence for an unchanged answer.

* **Change the origin.** Subtracting the same shift from the observations
  and the cut on the log axis multiplies all unnormalized weights and the
  cut power by one positive factor. It cancels in the comparisons. This
  keeps exponential arguments in range even when each unshifted term
  would be expensive to enclose.
* **Change the shape of the rectangle.** A wider location interval can
  help the vertical faces establish opposite signs while making the
  horizontal bounds worse. Checking the actual rational face bounds lets
  the producer try both wider and narrower intervals before handing the
  result to Lean.

Some samples genuinely need more precision. In a [logistic experiment](../validation/rounding/logistic.md)
the sample $(-1,0,1)$ loses its symmetry when the middle observation
moves by the smallest positive binary64 step. The perturbed case took
1,536 bits in the recorded refinement schedule. Exact symmetry and
approximate symmetry require different treatment.

## The experiment that changed our priorities

We originally grouped every missing portable certificate under the same
question. Did the fit verify? To decide what to improve, we needed to
observe three events separately. Did C++ return coefficients? Could it
construct a witness? Did Lean accept that witness against the original
request?

We added a diagnostic channel to recover the native words even when
witness construction failed. Arb solved the same problems independently
without seeing the proposed answers. The [joint audit](../validation/rounding/certificates/joint-audit.md)
then replayed the earlier and revised producers on identical requests.

| Outcome on 640 stress requests | Earlier | Revised |
|---|---:|---:|
| C++ returned no certified pair | 96 | 0 |
| C++ returned a pair but could not construct a witness | 98 | 80 |
| Lean rejected a proposed witness | 65 | 0 |
| Lean accepted both coefficients | 381 | 560 |

In the earlier run, **163 of the 259 misses already had the right bits**.
We could establish that because the independent calculation agreed with
both native words in all 98 missing-witness cases and all 65 rejections.
Tuning the optimizer would have left the main obstacle untouched.

The totals hide a useful detail. The 80 missing witnesses in the revised
run are a different group from the original 98. All 98 acquired proofs,
as did all 65 rejected cases and the 16 adjacent log-logistic cases.
The [exponent extension](../validation/rounding/native/wide64.md) brought
80 previously unresolved extreme inputs into the native solver's range.
Their answers matched Arb. At this stage none had a portable proof.

Across the five families, all 960 ordinary requests passed in both
versions. In the revised run all 3,200 coefficient words across both
strata matched Arb. These are regression results on designed samples,
some repeated. They measure neither the chance of success on future
data nor the correctness of the C++ implementation on every input.

The [proof inventory](proof-status.md) describes the stronger and narrower
claim we can make about Lean. For a typed profile certificate, acceptance
establishes the claimed rounding at the global solution. The theorem
does not cover byte parsing, dispatch or compilation. We test those
interfaces separately, including by changing a coefficient, a held
parameter or an enclosure while leaving the other fields intact.

## How we would start the next family

1. **Describe every statistical outcome first.** State the support,
   held parameters, competing stationary points and limits. Find a
   global argument that identifies the maximizing set. Record explicitly
   where an assumption enters that argument.
2. **Write down the public cuts before choosing the iteration.** Work
   backward through each transformation. Look for an exact integer
   comparison, a monotone score or a symmetry that decides equality.
   Specify how the two words will be tied to the same solution.
3. **Design the verifier and its failure cases together.** Keep the
   original words. Try adjacent inputs of both parities, a broken
   symmetry, a threshold that hides a difference, and data spanning
   hundreds of exponents. Make sure a changed answer fails verification.
4. **Measure each stage independently.** Retain the native result for
   diagnosis, solve independently, and replay every available witness.
   Keep a fresh sample set for the next revision. Report losses alongside
   gains, including a change from rejection to deferral.
5. **Optimize under one correctness contract.** A cheap proposal can be
   valuable if the final check remains decisive. In the [normal benchmark](benchmarks.md)
   at ten observations, checking a proposal took 2.95 microseconds against
   44.04 for exact search. At 100,000 observations the times were 4,482
   and 4,685 microseconds. The attractive optimization depends on where
   the work goes. Both paths still have to decide the same cuts.

## Returning to the original units

The [rescaling follow-up](../validation/rounding/certificates/rescaling.md)
recovered all 80 extreme cases. For positive data Lean split each large
logarithm into a checked multiple of log 2 and a small residual. For the
two real-line models we changed the units of the witness. Lean restored
the coordinates in exact rational arithmetic and tested them against
the original observations. The smallest observation could disappear
entirely in a binary64 normalization and still be present in the proof.

There was a useful warning in the first trial. With two adjacent numbers
near one, expressing location in units of the tiny spread made the
location too large for our Gumbel certificate. We kept the original
units for that case. The two observations we started with now serve
as a regression test for a method designed for the opposite extreme.
