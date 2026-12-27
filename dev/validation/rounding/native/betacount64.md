# Conditional beta count fits

[Issue #90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Header](betacount64.hpp) · [Controls](check_betacount64.py)

The pilot takes integer observations and positive finite binary64
held shapes. Lean checks free trial counts with both shapes held.
The six real fits rely on written arguments and native arithmetic.

## Fixed-size beta-binomial

Let $m$ be the trial count and $a,b$ the shapes. For both shapes free,
apply the [fixed-size uniqueness result](../../../research/evaluations/2026-12-13-bbinom-uniqueness.md).
At $m=0$ every pair wins. For mixed Bernoulli data a ray wins. For
$m\ge2$ require an interior observation and empirical variance (divisor
$n$) strictly greater than $mp(1-p)$, where $p=\bar x/m$. Otherwise the
supremum is unattained, as it is for constant Bernoulli data.

The classification uses integers. For a unique fit use tail counts to
evaluate the score and negative Hessian of the rising factorials.
Moment estimates initialize a search. The [Arb step](arb64.hpp) must
enclose a root in a positive box by Krawczyk inclusion and certify
both rounding cells. This uses uniqueness to identify the global fit.
The search allows 512 trials, 4096 observations and up to 640 bits.

## Five scalar fits

Write $D_j(u)=\psi(u+j)-\psi(u)$. With $b$ held the score is
$\sum_i D_{x_i}(a)-nD_m(a+b)$. Reflect $x$ to $m-x$ for free $b$.
For $m>0$ with at least one success and one failure the ratio of the
positive to the subtracted term decreases strictly from infinity to
$p<1$. Indeed their negative log derivatives are weighted means of
$1/(a+j)$ and $1/(a+b+j)$ over $0\le j<m$. The ratio of weights
$\#\{i:x_i>j\}(a+b+j)/(n(a+j))$ is nonincreasing in $j$.
Thus the first weights favor smaller indices by the covariance
inequality, and the first reciprocal is strictly larger at every
index. This gives a unique global maximum. With no successes or
no failures the optimum is unattained. Zero trials give a flat fit.

For beta-negative-binomial size $r$ and shapes $a,b$, free any one.
The per-observation scores for $r$ and $a$ are
$D_x(r)-D_{b+x}(r+a)$ and $D_r(a)-D_{r+x}(a+b)$.
Exchange $r$ and $b$ for the last score. The
[single-crossing proof](../../../../univariateML-cpp/include/cppunivariate/distributions/bnbinom/README.md#scalar-certificates)
requires a positive observation. All-zero data give an unattained limit.
The exchange symmetry complicates joint fits, which are outside this pilot.

Search ordered positive binary64 words by comparing the score at exact
midpoints, including the zero and overflow cuts. Arb precision ranges
from 160 to 4608 bits. If a sign is ambiguous at 384 bits, try rational
harmonic sums for integer lengths (up to 32 distinct counts, with
counts, trial count and integral length parameter each at most 256).
Exact zero selects the even word. For example with one trial, data
$(0,0,1)$ and $b=2^{-1074}$, $a=2^{-1075}$ rounds to positive zero
outside the domain. More than 128 distinct counts or an unresolved
comparison can defer a fit.

## Free beta-binomial trial count

Hold both shapes. Start at $M=\max x$. The ratio for a step from $j$
to $j+1$ has factors

$$
\frac{(j+1)(j-x+b)}{(j+1-x)(j+a+b)}.
$$

The numerator minus denominator is $x(a+b-1)-a(j+1)$.
Thus every factor is below one for $j+1>C=M(a+b-1)/a$
(or always if $a+b<1$). For constant data the answer is
$\max(M,\lfloor C\rfloor)$ with its predecessor also winning for
integral $C>M$. For example $x=1,a=1,b=2$ gives both 1 and 2.
Check int64 range before conversion. For mixed data compare exact
likelihoods relative to the best so far through the cutoff, retaining
every tie. If enumeration is needed, defer above 64 observations,
$C>4096$ or a relative numerator or denominator reaching $2^{65537}$.

## Lean replay for integer size

[BBinomTrials](../../../lean/UnivariateML/Family/BBinomTrials.lean)
checks a proposed [finite search interval](../../../research/bbinom-trials.md)
against all feasible natural trial counts. `Accept.correct` proves that
the returned list is strictly increasing and contains exactly the maximizers.
The driver proposes the first winner as the lower bound on constant data.
This keeps the interval small even for counts near the signed 64-bit limit.
`Overflow.correct` proves that at least one winner exceeds that limit.
The driver supplies integer counts and exact rational shapes. Conversion,
invalid input and resource deferrals remain external.

## Reproduction

From this directory with Boost, FLINT 3 (tested with 3.1.3), GMP and
Python mpmath and [Lean](../README.md) available, run

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  check_betacount64.cpp -lflint -lgmp -o /tmp/betc
python3 check_betacount64.py /tmp/betc --lean
python3 check_betacount64.py /tmp/betc --lean --campaign
```

Optimized and UBSan builds matched 78 fixed and 320 seeded requests.
The latter gave 306 certified, 13 unattained and one multiple.
Controls use rational scalar cuts and direct small trial probabilities,
high-precision joint roots and differentiated log masses. For free trial counts, Lean accepted
13 fixed outcomes and 40 seeded outcomes, including six ties and two
overflows. It rejected 58 fixed and 123 seeded mutations, including
incomplete ties, duplicate winners and shortened search intervals.
