# Counting all-free binomial fits exactly

For any nonempty finite sample of nonnegative integer counts,
[`mleCount`](../../lean/UnivariateML/Family/BinomialCardinality.lean)
uses exact arithmetic. Its return value `none` means infinitely many
maximizers. A return value `some k` means exactly k joint maximizers,
including the possibility of zero.
[`mleCount_correct`](../../lean/UnivariateML/Family/BinomialCardinality.lean#L105)
and [the singleton test](../../lean/UnivariateML/Family/BinomialCardinality.lean#L128)
prove both interpretations.

## Exact cardinality

Let m denote the largest count, μ the empirical mean and v the variance
with sample-size divisor n. The parameter domain includes size zero and
both probability endpoints.

- All-zero samples maximize on the two axes N = 0 or p = 0.
- A positive constant sample has the sole maximizing pair (m, 1).
- For μ > 0 and v ≥ μ the finite maximizing set is empty.
- For μ > v, including positive constants, compare the rational likelihoods
  over m ≤ N ≤ B. Retain **all** sizes with the largest value. Each
  contributes the distinct pair (N, μ/N).

The [existing strict Poisson witness cutoff](../../lean/UnivariateML/Family/MC2Binomial.lean#L53)
remains valid. The [rational version](../../lean/UnivariateML/Family/BinomialRational.lean)
requires only the observations. Write g = μ − v > 0 and set

\[
 B=1+\max\{m,\lfloor m\mu^2/g\rfloor\}.
\]

Here is the argument for the new bound. For inverse sizes 0 < u < t ≤ 1/B,
the loss from each log factor on moving from u to t satisfies

\[
 \log(1-ju)-\log(1-jt) \le \frac{j(t-u)}{1-mt},
 \qquad 0\le j<X_i.
\]

This follows by applying the log bound to the ratio. The total of the j's
is n(μ² − g)/2. The entropy term per observation is
\(((1-\mu t)\log(1-\mu t)+\mu t)/t\). Its power series has nonnegative
coefficients, so the linear term alone gives a gain of at least
μ²(t − u)/2. Since mtμ² < g, this exceeds the upper bound on the loss
per observation. Thus the profile decreases strictly in N from B onward.

For each size the product of binomial masses at μ/N is rational. Lean
proves it equals the exponential of the existing log profile. The exact
scan discards infeasible sizes, keeps every tie, and counts each pair once.
For example, the sample (0, 0, 1, 2) gives B = 19 and the sole size 5,
so the fitted probability is 3/20. The bound can be large and the rational
products expensive. This is a correctness result. No fitter code changed.

## Four sizes and real forward differences

For positive mean there are at most four joint MLEs. On the nonconstant
underdispersed branch, consecutive maximizing sizes A < D have a
nonpositive increment at A and a nonnegative increment at D − 1. There
is a real zero in [A, D − 1], including when D = A + 1. The intervals are
disjoint, so five sizes would force at least four distinct zeros.
[Four-size theorem](../../lean/UnivariateML/Family/BP3BinomialWinners.lean#L89)

The [order bounds](../../lean/UnivariateML/Family/BP3BinomialMultiplicity.lean#L100)
for nonconstant underdispersed data count multiplicities on the real extension of the normalized forward
difference for z > max(m − 1, μ). The upper bound is three in general,
two if m < μ + 1 and one if m = μ + 1. In the
[Stieltjes argument](../../lean/UnivariateML/Family/BP3Stieltjes.lean),
removing a separator p at a zero u gives
\((c-u)G(c)=(p-c)T(c)\). Analytic division loses at most one order at u
and preserves the other orders on the ray. The first step uses zero
total mass and costs no order.

## Two interior peaks

For one zero, 3766 observations of 1999 and 150 of 2000, the signs of
the four successive increments starting at 2000 are +, −, +, −.
The middle two sum to a positive number. The sign-change bound rules
out every later positive increment. The two strict peaks are 2001 and
2003, with sole global pair (2003, 7828234/7845751).
[Log bounds](../../lean/UnivariateML/Family/BP4BinomialLogs.lean) ·
[Sample and joint optimum](../../lean/UnivariateML/Family/BP4BinomialPeaks.lean)

## Scope and checks

The atlas preserves the original compound uniqueness claim and records
the new results as named cases. Two assertions in the compound claim
still lack Lean proofs.

1. The [continuous score](2026-11-29-binom-peaks-theory-report.md#1-uniform-bound-on-peaks)
   requires its own zero count. The forward-difference theorem alone
   does not establish it.
2. The [length-20 result](2026-11-29-binom-peaks-theory-report.md#4-sufficient-conditions-and-small-samples)
   has a written reduction and an interval computation. Running
   [check.py](2026-11-29-binom-peaks-theory-data/check.py) reproduced
   [results.json](2026-11-29-binom-peaks-theory-data/results.json) byte for byte.

The scan decides each individual sample. Whether a nonconstant sample can
actually produce several globally winning sizes remains open here.

The focused cloud build used Lean 4.36.0 and `LEAN_NUM_THREADS=1` for these
targets under `UnivariateML.Family`.

- `BinomialSize`, `BinomialRational`, `BinomialCardinality`, `MC2Binomial`
- `BP1BinomialPeaks`, `BP2BinomialPeaks`, `BP3Stieltjes`,
  `BP3BinomialMultiplicity`, `BP3BinomialWinners`
- `BP4BinomialLogs`, `BP4BinomialPeaks`
- `Endpoint2ParetoII`, `NIGHeldFailure` in the same integration check

Axiom inspection of the count, unique-fit test, rational profile, tail,
scan, four-winner bounds, multiplicity bounds, strict Poisson comparison
and two-peak witness returned only `propext`, `Classical.choice` and
`Quot.sound`. Direct evaluations covered all-zero, positive constant,
equidispersed, overdispersed and underdispersed samples.
