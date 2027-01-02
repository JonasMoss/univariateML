# Which families need which cutoff?

Part of [Uniform Wilks sets](README.md). Written 2027-01-01, sorted by edge 2027-01-02. Not reviewed. [Table](faces.csv), [its checks and simulations](check_face_survey.py), [correlations at regular edges](survey.py).

**Question.** All coefficients are free and the closure is included in the fit. Let the truth drift to any law in the closure as $n$ grows. Which constant cutoff keeps 95 percent coverage for every single coefficient?

**Answer.** Each of the 105 families is placed by its worst known edge.

| Cutoff needed | Count | Families |
|---|---:|---|
| $3.84$, or $3.85$ | 18 | cauchy, exp, gompertz, gumbel, invexp, invgauss, invweibull, laplace, llogis, lnorm, logis, logitnorm, lst, norm, rayleigh, slash, std, weibull |
| At most $4.23$ | 3 | foldnorm, frechet, sgomp |
| Clearly more, $5.99$ to $7.4$ in the cases with a number | 48 | beta, betapr, binom, burr, cmp, dblpareto, dgamma, dlaplace, dnorm, dunif, dweibull, emg, expweibull, gamma, gb2, geom, gev, hcauchy, hnorm, ht, invburr, invgamma, invparalogis, invpareto, invtrgamma, kumar, lgamma, lgser, lomax, naka, nbinom, paralogis, pareto, poilog, pois, power, qgauss, sged, skellam, sn, snorm, sstd, st, tlambda, trgamma, unif, yulesimon, zeta |
| No finite cutoff | 16 | fatigue, ferguson, fpareto, gandh, genbeta, gh, gk, gpd, nsbeta, pareto2, pareto3, pareto4, sas, sinexp, ssqnorm, vg |
| Undecided | 20 | bbinom, bhatt, bnbinom, cmb, fkml, ged, gengamma, gig, huber, hyper, hyperbolic, nhyper, nig, pearson4, pgw, pig, powbend, sichel, triang, zipfmand |

So $3.84$ is uniformly right for a minority, mostly families where all truths are equivalent. The usual reason for failure is that a few observations carry all the information about one coefficient.

**How to read it.**

- The cutoff is for the worst coefficient. Others in the same family often need only $3.84$, such as the gamma shape.
- It is the worst case over all truths. At a fixed truth inside a regular family $3.84$ is right in the limit.
- "Clearly more" is established once one edge needs it. It does not say that a finite cutoff works for the whole family, and where the table says $\ge$ no upper bound is known.
- The 48 rest on a theorem in 11 cases, a simulation in 8, a short argument in 17 and only on analogy in 12: betapr, dunif, expweibull, gev, invparalogis, paralogis, qgauss, sged, snorm, sstd, st and tlambda.
- In the second row only `foldnorm` has an argument. `frechet` and `sgomp` are placed by analogy.
- Shape bounds are those of the fitter, such as $\nu\ge1$ for the Student t. `gpd` has a free threshold here; with a known one see [its chapter](generalized-pareto.md).
- In the 14 families in the fourth row other than `sinexp` and `ferguson` the likelihood is unbounded, so the set is empty or every cutoff fails. That calls for another method, not another cutoff.

## The table

[faces.csv](faces.csv) has one row per family and edge, 147 in all. `parameter` names the coefficients that need the cutoff. `basis` is one of

- *theorem* (17 rows): proved in a chapter, some with a computed constant,
- *argument* (59): a short proof here, or a direct use of a chapter's theorem,
- *simulated* (9): a limit law known or derived, the number simulated,
- *expected* (38): by analogy with an edge of the same kind. These are guesses,
- *open* (24): we do not know.

The edges come from the [law closures](../law-closure/README.md). Edges that we judged to need no more than one already listed may be missing, so the table is not proved complete.

Nearly every edge is of one of these kinds, and the kind gives the cutoff.

| Kind | What happens | Cutoff for one coefficient | Worked out in |
|---|---|---|---|
| none | all truths equivalent, regular | 3.84 | [below](#one-truth) |
| flat | the limit law is a smooth boundary | 3.84 to 4.23 | [criterion](criterion.md#case-2-one-smooth-face) |
| singular | two scores merge at the limit law | 4.23, or 5.14 for the skew normal | [below](#new-arguments), [skew normal](skew-normal.md) |
| wall | an endpoint of the support | 5.99 | [generalized Pareto](generalized-pareto.md) |
| vanishing index | a tail index tends to zero, one scale to locate | 5.99 | [Theorem 9](vanishing-index.md) |
| lost knee | the same, with a second coefficient lost | 6.4 to 7.0 | [lost knee](lost-knee.md) |
| rare counts | the total count of informative events stays bounded | 5.99 to 7.38 | [counts](counts.md) |
| too flexible | the family can follow any sample | $\infty$ | [finiteness](finiteness.md) |

The script checks that the rows obey this table. That is a consistency check and not a test of the rules, which were read off the same chapters. The independent tests are the simulations in the next two sections and in the chapters.

**What is open.** The hard edges are those where two things happen together: two walls that collide (triang), a wall with a fitted bound on the shape (ged, sged, fkml), two knees at once (bhatt, gb2), a singular corner (st at the normal, huber, nig), and lattice designs (hyper, nhyper, cmb).

## One truth

In a location-scale family, possibly after a fixed transformation of the data, the law of $D$ is the same for all truths. So its limit at one truth settles everything: $3.84$ when that truth is regular. If the support has an endpoint to estimate, the limit for the endpoint is $\chi^2_2$, hence $5.99$. This covers the normal, logistic, Cauchy, Weibull, uniform, Pareto and the like.

## New arguments

These edges had no chapter. The arguments are short and unreviewed.

**Inverse Gaussian: no correction.** With $V=\overline{1/x}-1/\bar x$ the statistic for the mean is
$$D=n\log\Bigl\{1+\frac{(\bar x-\mu)^2}{\mu^2\bar xV}\Bigr\}=n\log\Bigl\{1+\frac{F}{n-1}\Bigr\},\qquad F\sim F_{1,n-1},$$
by the classical independence of $\bar x$ and $V$. The statistic for $\lambda$ is a function of $n\lambda V\sim\chi^2_{n-1}$. Both are exact pivots, so the infinite-mean limit is harmless although the mean is not identified well there.

**Singular members where one score repeats another.** At $\mu=0$ the folded normal score for $\mu^2$ is that of $\sigma^2$. Use $t=\sigma^2+\mu^2$ and $b=\mu^4\ge0$, whose scores are the orthogonal second and fourth Hermite polynomials. Holding $\sigma$ gives the curve $t-\sigma^2=\sqrt b$. At the scale $n^{-1/2}$ it flattens to the ray $t\ge\sigma^2$ in the face $b=0$. So
$$D\to(Z_1^-)^2+(Z_2^+)^2\sim\tfrac14\chi^2_0+\tfrac12\chi^2_1+\tfrac14\chi^2_2,$$
with cutoff $4.23$. Truths with $b$ of order $n^{-1/2}$ have a full line as null and need only $3.84$. The same happens at the normal member of `bhatt` and, with $b=\beta^3$ and the third polynomial, at the normal limit of `emg`. Simulation for the folded normal with $n=10^5$ gives size $5.9\%$ for $3.84$, against $6.2\%$ in the limit.

**Kumaraswamy.** Let $Z=-\log(-\log X)$, which has location $\log a$ and index $b$. Its density is log-concave because $w/(1-e^{-w})$ increases, and [Theorem 9](vanishing-index.md) gives $5.99$ for $a$ as $b\to0$.

**Beta.** Let $p\to0$ with $np=\mu$. The second shape $q$ is then a one-parameter exponential family with statistic $S=\sum\log(1-x_i)$ and log-likelihood $qS+\mu\psi(q)$, so [7.38 is enough](rare.md) if $p$ may be treated as known. As $\mu\to0$ the largest observation has $x^\mu$ nearly uniform and $D\to\chi^2_2$, so $5.99$ is needed. Simulation: $4.0$ at $\mu=5$, $4.8$ at $.5$ and $5.6$ at $.1$.

**Counts near a point mass.** Suppose that the fraction of observations off the point mass tends to zero, and that no value of the other coefficients can make it smaller than it is at the truth when the interest coefficient is held. If no such observation occurs, which has probability $e^{-\kappa}$, then $D=2\kappa$. Taking $\kappa$ just below $\log20$ gives $c\ge5.99$. This covers `cmp` ($\lambda\to0$), `skellam`, `poilog`, `dnorm`, `dlaplace`, `dgamma` and `dweibull`. In `pig` the other coefficient can absorb the event, so it stays open. For $\nu\to\infty$ in `cmp` the rare events are the twos.

**Double Pareto.** Near the Pareto limit the other rate is a lost knee with an explicit statistic. Simulation puts the worst 95 percent quantile near $6.6$ for the scale and $7.1$ for the vanishing rate, when 6 to 8 observations are expected on the minor side.

## Regular edges

The remaining sections are the earlier survey of flat edges. Regularity is taken from the [asymptotics map](../asymptotics-coverage/coverage.csv) and the family reports, not reproved.

## Single value on the edge

By the [proposition in chapter 1](criterion.md#a-quick-test-one-value-on-the-face) no correction is needed for

- size and success probability: binomial, negative binomial → Poisson,
- both coefficients: Lomax → exponential, inverse Pareto → inverse exponential,
- all three: Fréchet → Gumbel, exponentiated Weibull → inverse Weibull, transformed and inverse transformed gamma → lognormal,
- the degrees of freedom of every t family at its normal or skew-normal edge, and the coefficient that diverges or vanishes in the families below.

Uncorrelated with the edge, so also fine: the mean for negative binomial and Poisson-inverse Gaussian → Poisson, the location for Student t → normal, and the SD in the `std` parametrization.

## Coefficients that vary along the edge

| Edge | Coefficient | Truth on the edge | $\rho$ | Size of 3.84 |
|---|---|---|---:|---:|
| gompertz → exponential | $a$ | any | $-.71$ | .050 |
| sgomp → exponential | $b$ | any | $.87$ | .051 |
| lst → normal | scale | any | $-.76$ | .050 |
| burr, invburr → Weibull, inverse Weibull | power | any | $\pm.78$ | .050 |
| st → skew normal | location, scale, slant | slant 1 to 4 | up to $.79$ | .050 |
| poilog → Poisson | log mean | mean .3 to 20 | $-.79$ to $-.16$ | .050 |
| betapr → gamma | shape | 1, 3, 10 | $.62,\ .82,\ .94$ | .050, .051, .054 |
| cmp → geometric | $\lambda$ | .2, .5, .8 | $.71,\ .90,\ .97$ | .050, .052, .056 |
| bbinom, bnbinom → negative binomial | NB size | .5, 2, 5 | $\pm.84,\ .91,\ .95$ | .051, .052, .054 |
| gig → gamma | $\lambda$ | 3, 5, 10 | $-.82,\ -.94,\ -.98$ | .051, .054, .057 |
| gig → gamma | $\psi$ | 3, 5, 10 | $-.64,\ -.83,\ -.93$ | .050, .051, .053 |
| sichel → negative binomial | $\lambda$ | 2, 3, 5 | $-.94,\ -.96,\ -.98$ | .054, .055, .056 |
| nig → inverse Gaussian | threshold | one member | $.96$ | .055 |
| gb2 → transformed gamma | shape | 1, 3, 10 | $-.90,\ -.94,\ -.98$ | .052, .054, .057 |
| gb2 → transformed gamma | power | shape 1, 3, 10 | $.94,\ .97,\ .99$ | .054, .056, .058 |
| powbend → zeta | $s$ | 5, 7 | $-.96,\ -.99$ | .055, .058 |

In several families $|\rho|$ grows toward $1$ along the edge, so their supremum may approach the one-face worst case $6.2\%$.

## Two faces: FKML

The fitter keeps both tail shapes in $[-1,1]$. At $a=b=-1$, where the variance is already infinite, two smooth faces meet. This is a boundary of the **fitted** model. The correlations at the corner are

| | $\mu$ | $\log\sigma$ | $a$ | $b$ |
|---|---:|---:|---:|---:|
| $a$ | .03 | .65 | 1 | .36 |
| $b$ | $-.03$ | .65 | .36 | 1 |

For the scale the simulated size of $3.84$ is $6.7\%$ at the corner, which is more than any single face can give, and about $4.4$ is the right cutoff there. The universal two-face cutoff $6.25$ is far too
cautious. For the location and the shapes the largest simulated size over a coarse grid of distances was $5.1\%$.

## The lognormal limit of GB2

This is a second example of the uniform corner: $4.23$ is approached for the scale and for large shapes, but only extremely close to the lognormal. See the [GB2 chapter](gb2.md).

## What to conclude

1. At regular edges the correction is mostly of theoretical interest. $3.84$ is off by at most about one percentage point with one face, and $4.23$ removes the doubt.
2. Most failures are not about boundaries in the parameter space. They come from too few informative observations, and there the needed cutoffs fall in the narrow range $5.99$ to $7.4$.
3. In the worst case $3.84$ has size $15$ to $25$ percent at such edges. This needs a handful of informative observations, so it matters most for small counts and for extreme shapes.
4. Including the edge model in the maximization is always needed. Without it $D$ is not the right statistic.
5. The most useful next step is one theorem for the lost knee that covers the two-piece and slant families, since four of the twelve cases based on analogy are of that kind.
