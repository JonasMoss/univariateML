# How hard can it be to fit a binomial?

Suppose we observe independent binomial counts. Both the number of trials
$N$ and the success probability $p$ are unknown. For any feasible $N>0$, the
best estimate of $p$ is just $\bar x/N$. All that remains is to search
over the integers, starting at the largest observation.

**Can we stop as soon as the likelihood falls?**

Try a sample with one zero, 3,766 observations of 1,999 and 150 observations
of 2,000. The first five possible trial counts tell the story.

![Binomial profile log likelihood relative to its maximum. It rises from 2,000 to 2,001 trials, dips at 2,002, then reaches a higher peak at 2,003 before falling again.](figures/binomial-profile.svg)

At 2,001 trials, moving one step in either direction makes the fit worse.
Yet 2,003 fits better. A search that stops at the first decline will miss it.

## How do we know that 2,003 wins?

The plot leaves infinitely many larger trial counts unchecked. Could
there be a third peak?

For this sample, [a proof checked by Lean](../lean/UnivariateML/Family/BP4BinomialPeaks.lean)
shows that these are the only two strict peaks and **2,003 is the unique
global maximizer**. The key is a bound on how often the difference between
successive profile values can change sign. The first five values already
use up all three possible sign changes.

The [development fitter](../../univariateML-cpp/include/cppunivariate/distributions/binom/README.md#details)
also finds 2,003. It uses bounds on those successive differences to rule
out whole ranges of trial counts. In a [regression test](../../univariateML-cpp/include/cppunivariate/distributions/binom/test.cpp#L1111),
we give the search a starting hint of 2,001. It still returns 2,003.

<details>
<summary>Reproduce the profile in base R</summary>

```r
x <- c(0, rep(1999, 3766), rep(2000, 150))
N <- 2000:2004
ll <- sapply(N, function(k) sum(dbinom(x, k, mean(x) / k, log = TRUE)))
plot(N, ll - max(ll), type = "b", xlab = "Trials",
     ylab = "Log likelihood relative to the maximum")
```

</details>

## What if the search never ends?

Now try just two observations, **0 and 2**. Their mean and variance
(with divisor two) are both one. No finite trial count maximizes the
likelihood. As $N$ grows and $p=1/N$ shrinks, the fitted binomial
approaches a Poisson distribution with mean one.

Switch to a negative binomial and the same thing happens. Both models
approach the same Poisson likelihood. The binomial variance approaches
one from below and the negative-binomial variance approaches it from above.

For any sample of nonnegative counts with positive mean, let $v$ be the
sample variance with divisor $n$. With both parameters free in each model,
the [binomial](evaluations/2026-12-13-binom-cardinality-report.md#exact-cardinality)
and [negative binomial](../../univariateML-cpp/include/cppunivariate/distributions/nbinom/README.md#existence-and-uniqueness-proof)
give a particularly neat pair of results.

| Sample | Binomial | Negative binomial |
| --- | --- | --- |
| $v < \bar x$ | Finite MLE | Poisson limit |
| $v = \bar x$ | Poisson limit | Poisson limit |
| $v > \bar x$ | Poisson limit | Finite MLE |

## How many answers should a fit return?

Even a continuous model with two parameters can have several equally good
answers. [Three observations suffice](evaluations/2026-12-13-lomax-three.md)
for a Lomax likelihood to have two distinct global maxima. In contrast,
a [discretized gamma](evaluations/2026-12-13-dgamma-uniqueness.md) sample
has a unique maximum whenever its range is at least two. At smaller ranges
there is no finite maximum.

These questions guide the design of univariateML. A fitting algorithm
needs to know when to keep searching, when to return several answers
and when to report a limiting distribution.

The [existence atlas](existence-atlas/overview.md) covers 523 configurations
across 88 families, including fits with parameters held fixed. For all 523,
Lean checks the mathematical conditions for existence and the ways a fit
can fail to attain its supremum. For 413 we also have a complete
classification of the maximizing set. The remaining 110 have partial
results on uniqueness. A numerical fit can still be inconclusive, in which
case the software reports its uncertainty.

[Back to univariateML](../../README.md) · [Explore the Lean proofs](../lean/README.md) · [What happens as the sample grows?](nig-asymptotics.md)
