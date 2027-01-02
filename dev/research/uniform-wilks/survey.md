# Which families need which cutoff?

Part of [Uniform Wilks sets](README.md). Written 2027-01-01, sorted by edge 2027-01-02. Reviewed once by an independent AI agent, corrections included. [Table](faces.csv), [its checks and simulations](check_face_survey.py), [correlations at regular edges](survey.py).

**Question.** All coefficients are free and the closure is included in the fit. Let the truth drift to any law in the closure as $n$ grows. Which constant cutoff keeps 95 percent coverage for every single coefficient?

**Answer.** Each of the 105 families is placed by its worst known edge.

| Cutoff needed | Count | Families |
|---|---:|---|
| $3.84$, or $3.85$ | 18 | cauchy, exp, gompertz, gumbel, invexp, invgauss, invweibull, laplace, llogis, lnorm, logis, logitnorm, lst, norm, rayleigh, slash, std, weibull |
| At most $4.23$ | 4 | foldnorm, frechet, gev, sgomp |
| Clearly more, from $5.99$ to about $10.4$ in the cases with a number | 52 | beta, betapr, bhatt, binom, burr, cmp, dblpareto, dgamma, dlaplace, dnorm, dunif, dweibull, emg, expweibull, fkml, gamma, gb2, ged, gengamma, geom, hcauchy, hnorm, ht, invburr, invgamma, invparalogis, invpareto, invtrgamma, kumar, lgamma, lgser, lomax, naka, nbinom, paralogis, pareto, poilog, pois, power, qgauss, sged, skellam, sn, snorm, sstd, st, tlambda, trgamma, triang, unif, yulesimon, zeta |
| No finite cutoff | 16 | fatigue, ferguson, fpareto, gandh, genbeta, gh, gk, gpd, nsbeta, pareto2, pareto3, pareto4, sas, sinexp, ssqnorm, vg |
| Undecided | 15 | bbinom, bnbinom, cmb, gig, huber, hyper, hyperbolic, nhyper, nig, pearson4, pgw, pig, powbend, sichel, zipfmand |

So $3.84$ is uniformly right for a minority, mostly families where all truths are equivalent. The usual reason for failure is that a few observations carry all the information about one coefficient.

**How to read it.**

- The cutoff is for the worst coefficient. Others in the same family often need only $3.84$, such as the gamma shape.
- It is the worst case over all truths. At a fixed truth inside a regular family $3.84$ is right in the limit.
- "Clearly more" is established once one edge needs it. It does not say that a finite cutoff works for the whole family, and where the table says $\ge$ no upper bound is known.
- The 52 rest on a theorem in 11 cases, a simulation in 8, a short argument in 26 and only on analogy in 7: expweibull, invparalogis, paralogis, sged, snorm, sstd and st.
- In the second row `foldnorm` has an argument, and `gev` has one for its lower fitted bound. `frechet` and `sgomp` are placed by analogy. Their correlations with the edge suggest about $3.85$ and $3.88$.
- Shape bounds are those of the fitter, such as $\nu\ge1$ for the Student t. `gpd` has a free threshold here; with a known one see [its chapter](generalized-pareto.md).
- In the 14 families in the fourth row other than `sinexp` and `ferguson` the likelihood is unbounded, so the set is empty or every cutoff fails. That calls for another method, not another cutoff.

## The table

[faces.csv](faces.csv) has one row per family and edge, 148 in all. `parameter` names the coefficients that need the cutoff. `basis` is one of

- *theorem* (17 rows): proved in a chapter, some with a computed constant,
- *argument* (70): a short proof here, or a direct use of a chapter's theorem,
- *simulated* (9): a limit law known or derived, the number simulated,
- *expected* (34): by analogy with an edge of the same kind. These are guesses,
- *open* (18): we do not know.

The edges come from the [law closures](../law-closure/README.md). Edges that we judged to need no more than one already listed may be missing, so the table is not proved complete.

Nearly every edge is of one of these kinds, and the kind gives the cutoff.

| Kind | What happens | Cutoff for one coefficient | Worked out in |
|---|---|---|---|
| none | all truths equivalent, regular | 3.84 | [below](#one-truth) |
| flat | the limit law is a smooth boundary | 3.84 to 4.23 | [criterion](criterion.md#case-2-one-smooth-face) |
| singular | two scores merge at the limit law | 4.23, or 5.14 for the skew normal | [below](#new-arguments), [skew normal](skew-normal.md) |
| wall | an endpoint of the support | 5.99 | [generalized Pareto](generalized-pareto.md) |
| two walls | a uniform law whose width is held fixed | 9.49 to 10.4 | [below](#new-arguments) |
| vanishing index | a tail index tends to zero, one scale to locate | 5.99 | [Theorem 9](vanishing-index.md) |
| lost knee | the same, with a second coefficient lost | 6.4 to 7.1 | [lost knee](lost-knee.md) |
| rare counts | the total count of informative events stays bounded | 5.99 to 7.38 | [counts](counts.md) |
| too flexible | the family can follow any sample | $\infty$ | [finiteness](finiteness.md) |

The script checks that the rows obey this table. That is a consistency check and not a test of the rules, which were read off the same chapters. The independent tests are the simulations in the next two sections and in the chapters.

**What is open.** The hard edges are those where two things happen together: two knees at once (gb2), a singular corner (st at the normal, huber, nig), and lattice designs (hyper, nhyper, cmb).

## One truth

In a location-scale family, possibly after a fixed transformation of the data, the law of $D$ is the same for all truths. So its limit at one truth settles everything: $3.84$ when that truth is regular. If the support has an endpoint to estimate, and the density is positive there, the limit for the endpoint is $\chi^2_2$, hence $5.99$. Its scale or shape needs only $3.84$. This covers the normal, logistic, Cauchy, Weibull, uniform, Pareto and the like.

## New arguments

These edges had no chapter. The arguments are short. The same reviewer checked them, and several are the reviewer's.

**Two walls: the scale at a uniform law.** Suppose that with the scale held at $\sigma_0$ no density in the model exceeds $1/(2\sigma_0)$, with equality for a uniform law of half-width $\sigma_0$. At that uniform truth the null cannot do better than the truth. The full model can shrink to the sample range $R$, so at every $n$
$$D\ge2n\log\frac{2\sigma_0}{R}\to\chi^2_4,$$
because both ends contribute an independent exponential variable. So at least $9.49$ is needed, and $3.84$ has size at least about $42$ percent. The density bound is immediate for `bhatt` (the half-width $a$), and for `tlambda` and `fkml`, whose densities are $1/\{\sigma(u^{a-1}+(1-u)^{b-1})\}$ with $a,b\le1$. For `qgauss` we checked it numerically.
For the SD of `ged` the held-scale supremum tends to the truth's likelihood instead, since a large finite shape $\nu$ gains $O(n\nu^{-2})$ and loses order $n/\nu$. In `qgauss` the free shape adds one face, which suggests $\frac12\chi^2_4+\frac12\chi^2_5$ and the cutoff $10.4$. Simulated 95 percent points are $9.6$ at $n=400$ here and $10.0$ in the review. The locations need about $5.99$ there, since $D\to2|E_1-E_2|\sim\chi^2_2$.

**Generalized extreme value at $\xi=-1$: no wall effect.** With $\mu$ or $\sigma$ held the endpoint can still move at its own rate, because a third coefficient adjusts at no cost. So the wall cancels from $D$ and one smooth face remains. Full fits at $n=200$ give size $5.3$ and $4.7$ percent for $3.84$. The generalized Pareto with a known threshold has no third coefficient, which is why it needs $5.99$. Uniformity over $-1<\xi<-1/2$ is assumed.

**Triangular, mode at an end.** With the mode held at the lower end, the null gains nothing from that end. The full model moves end and mode to the smallest observation and gains an exponential variable. So $D\ge\chi^2_2$ in the limit, and at least $5.99$ is needed.

**Generalized gamma.** In the coordinates of the transformed gamma the knee width is $w=\sigma/|Q|$ and the index is $a=1/(|Q|\sigma)$, so $w=a\sigma^2=1/(aQ^2)$. The index is known to relative order $n^{-1/2}$. Holding $\sigma$ or $Q$ therefore holds the width, which needs about $6.8$ by [Theorem 11](lost-knee.md). Holding $\mu$ does so as well, since then $w$ can move only by order $1/|\log k|$ with $k=Q^{-2}\to0$.

**Discrete uniform.** Given the smallest observation, the likelihood ratio for the upper end equals the probability of a gap at least as large. So $P(D\ge d)=e^{-d/2}$ at each atom $d$, and $5.99$ is right when the width is large against $n$.

**Inverse Gaussian: no correction.** With $V=\overline{1/x}-1/\bar x$ the statistic for the mean is
$$D=n\log\Bigl\{1+\frac{(\bar x-\mu)^2}{\mu^2\bar xV}\Bigr\}=n\log\Bigl\{1+\frac{F}{n-1}\Bigr\},\qquad F\sim F_{1,n-1},$$
by the classical independence of $\bar x$ and $V$. The statistic for $\lambda$ is a function of $n\lambda V\sim\chi^2_{n-1}$. Both are exact pivots, so the infinite-mean limit is harmless although the mean is not identified well there.

**Singular members where one score repeats another.** At $\mu=0$ the folded normal score for $\mu^2$ is that of $\sigma^2$. Use $t=\sigma^2+\mu^2$ and $b=\mu^4\ge0$, whose scores are the orthogonal second and fourth Hermite polynomials. Holding $\sigma$ gives the curve $t-\sigma^2=\sqrt b$. At the scale $n^{-1/2}$ it flattens to the ray $t\ge\sigma^2$ in the face $b=0$. So
$$D\to(Z_1^-)^2+(Z_2^+)^2\sim\tfrac14\chi^2_0+\tfrac12\chi^2_1+\tfrac14\chi^2_2,$$
with cutoff $4.23$. Truths with $b$ of order $n^{-1/2}$ have a full line as null and need only $3.84$. The same happens at the normal member of `bhatt` and, with $b=\beta^3$ and the third polynomial, at the normal limit of `emg`. Simulation for the folded normal with $n=10^5$ gives size $5.9\%$ for $3.84$, against $6.2\%$ in the limit.

**Kumaraswamy.** Let $Z=-\log(-\log X)$, which has location $\log a$ and index $b$. Its density is log-concave because $w/(1-e^{-w})$ increases, and [Theorem 9](vanishing-index.md) gives $5.99$ for $a$ as $b\to0$.

**Beta.** Let $p\to0$ with $np=\mu$. The second shape $q$ is then a one-parameter exponential family with statistic $S=\sum\log(1-x_i)$ and log-likelihood $qS+\mu\psi(q)$, so [7.38 is enough](rare.md) if $p$ may be treated as known. As $\mu\to0$ the largest observation has $x^\mu$ nearly uniform and $D\to\chi^2_2$, so $5.99$ is needed. Simulation: $4.0$ at $\mu=5$, $4.8$ at $.5$ and $5.6$ at $.1$.
It is worse when $q\to0$ too, but more slowly, with $np/q\to\lambda$. Then $J\sim\text{Poisson}(\lambda)$ observations are near one. With $E,E_i$ standard exponential, $D=2(\lambda+E)$ if $J=0$ and $D=2(\sqrt\lambda-\sqrt{E_1+\dots+E_J})^2$ otherwise. The largest 95 percent point is $6.17$, for $\lambda$ between $2$ and $3$, so $5.99$ is not enough. If $p$ and $q$ vanish at comparable rates the limit is regular.

**Beta prime with both shapes to zero.** Here $\log X$ approaches the double Pareto below. If one shape vanishes faster, the scale needs about $6.6$ and the slower shape $7.1$.

**Counts near a point mass.** Suppose that the fraction of observations off the point mass tends to zero, and choose the truth so that no value of the other coefficients can make it smaller than it is at the truth when the interest coefficient is held. If no such observation occurs, which has probability $e^{-\kappa}$, then $D=2\kappa$. Taking $\kappa$ just below $\log20$ gives $c\ge5.99$. This covers `cmp` ($\lambda\to0$), `skellam`, `poilog`, `dnorm`, `dlaplace`, `dgamma` and `dweibull`. In `pig` the other coefficient can absorb the event, so it stays open. For `dgamma` the point mass must be at $k\ge1$, for `dnorm` the mean at the middle of a cell, and for `skellam` and `poilog` the other coefficient zero. For $\nu\to\infty$ in `cmp` the limit is a Bernoulli law and the rare events are the twos.
In `cmp`, `skellam`, `dlaplace` and `dweibull` the events follow the Poisson statistic exactly, so they need $6.19$ as the [Poisson mean](counts.md) does.

**Binomial.** Near the Poisson limit let $n\,\text{mean}^2/2\to b$. If no observation exceeds one, which has probability $e^{-b}$, size one fits with gain $b$ and $D=2b$. So size and probability need at least $5.99$. As the probability tends to one the maximum reveals the size, and the failures are Poisson, which gives $6.19$.

**Double Pareto.** Near the Pareto limit the other rate is a lost knee with an explicit statistic. Simulation puts the worst 95 percent quantile near $6.6$ for the scale and $7.1$ for the rate of the minor side, when 6 to 8 observations are expected on the minor side.

## Regular edges

The remaining sections are the earlier survey of flat edges. Regularity is taken from the [asymptotics map](../asymptotics-coverage/coverage.csv) and the family reports, not reproved.

## Single value on the edge

By the [proposition in chapter 1](criterion.md#a-quick-test-one-value-on-the-face) no correction is needed for

- size and success probability: binomial, negative binomial → Poisson, if $n\,\text{mean}^2\to\infty$,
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
2. Most failures are not about boundaries in the parameter space. They come from too few informative observations, and there the needed cutoffs fall between $5.99$ and $7.4$. Worse is a uniform law with its width held, where two endpoints count at once and about $10$ is needed.
3. In the worst case $3.84$ has size $15$ to $25$ percent with few informative observations, and above $40$ percent at a uniform law. The former needs a handful of informative observations, so it matters most for small counts and for extreme shapes.
4. Including the edge model in the maximization is always needed. Without it $D$ is not the right statistic.
5. The most useful next step is one theorem for the lost knee that covers the two-piece and slant families, since four of the seven cases based on analogy are of that kind.
