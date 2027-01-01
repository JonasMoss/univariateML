# How much does this matter in our families?

Part of [Uniform Wilks sets](README.md). A rough survey, 2027-01-01. [Computation](survey.py).

**Short answer.** At every regular edge we examined the usual cutoff $3.84$ is off by little: its size is between $5.0\%$ and $5.8\%$ in the cases computed, $6.2\%$ at worst for one face.
The serious problems are the edges the theory does not cover.

**Scope.** All coefficients free, one coefficient of the package's own parametrization at a time, *near the named edge only*. This does not establish uniform coverage over a whole family.
Regularity of each edge is taken from the [asymptotics map](../asymptotics-coverage/coverage.csv) and the later family reports, not reproved. The classification by coefficient is ours.

| Group | Families | Count |
|---|---|---:|
| $3.84$ is enough for every coefficient at the regular edge | binom, nbinom, pig, lomax, invpareto, frechet, expweibull, trgamma, invtrgamma, std | 10 |
| One regular face, some coefficient needs a little more | betapr, bbinom, bnbinom, burr, invburr, cmp, gompertz, sgomp, lst, gb2, st, gig, sichel, powbend, poilog, nig | 16 |
| Two regular faces at once | fkml | 1 |
| Ordinary data can select an edge, but we found no regular one | sn, snorm, sstd, ged, sged, emg, huber, bhatt, gengamma, dblpareto, ht, pgw, hyper, hyperbolic | 14 |
| Not classified here | the rest: mostly families whose limits need special data, and those with no unrestricted MLE | 64 |

Many families in the first three groups **also** have an irregular edge, for example Burr → Pareto, skew t → half-t and GIG → gamma with shape at most two.
For `zipfmand`, `hyperbolic` and the Poisson limit of `sichel` the local geometry is not worked out.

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

This is a second example of the uniform corner in the [truncated normal](truncated-normal.md). [Simulation](check_gb2.py).

**Coordinates.** Take logs and standardize at the mode. Write $\pi=p/(p+q)$ for the two shapes $p$ (`shape3`) and $q$ (`shape1`), $h=1/\{(p+q)\pi(1-\pi)\}$ and $s=(1-2\pi)\sqrt h$. The third and fourth derivatives of the log density at the mode are $-s$ and $h/2-3s^2/2$. The model is $h\ge s^2$:
the curve $h=s^2$ is the two gamma edges and $h=0$ is the lognormal. At the scale $n^{-1/2}$ this is the half-plane $h\ge0$ with $s$ free, so one flat face.
The efficient estimates of $s$ and $h$ are uncorrelated there, with variances $6/n$ and $96/n$.

**Scale.** Suppose $\log(\text{scale})$ is $\delta$ SDs above the mode. Then $s=\sqrt h\tanh(\delta\sqrt h/2)\approx\delta h/2$. All values of the scale are rays that meet at the lognormal, and the correlation with the face is
$$\rho=\frac{2\delta}{\sqrt{1+4\delta^2}}.$$
This gives $0,\ .89,\ .97,\ .99$ for $\delta=0,1,2,3$, and the one-face worst case $4.23$ is approached as $\delta\to\infty$.

**A shape.** For $q$ of order $n$ the null is, locally, the part of the face with $s\ge-1/\sqrt q$. At its end point the limit is
$\tfrac14\chi^2_0+\tfrac12\chi^2_1+\tfrac14\chi^2_2$, the same worst case: $3.84$ has size $6.2\%$.

**Simulation.** Every truth is a proper GB2 member. 8000 replications per cell, standard error about $0.25$ points.

| Null | Truth | $n=10^3$ | $n=10^5$ | $n=10^7$ | Limit |
|---|---|---:|---:|---:|---:|
| scale, $\delta=1$ | $\sqrt n\,h=.01$ | 4.5% | 4.9% | 5.4% | 5.2% |
| scale, $\delta=3$ | $\sqrt n\,h=.01$ | 4.9% | 5.2% | 5.9% | 5.7% |
| scale, $\delta=3$ | $\sqrt n\,h=.5$ | 3.4% | 4.2% | 4.0% | 4.2% |
| shape $q=n$ | $p=20q$ | 5.1% | 5.5% | 5.8% | 5.9% |

These are sizes of $3.84$. A separate run of the last cell with 60000 replications gave $5.9\%$.

**In practice this hardly matters.** The excess appears only extremely close to the lognormal. With $\sqrt n\,h=.5$, only $.05$ standard errors from it, the size for $\delta=3$ is already below $5\%$.
Convergence is slow and from below, so at $n=1000$ no cell exceeded the nominal level by more than simulation error.

## What to conclude

1. For regular edges the correction is mostly of theoretical interest. $3.84$ is never off by more than about one percentage point with one face, and $4.23$ removes the doubt.
2. Two regular faces at once are rare here. FKML is the only clear case found.
3. The value of the theory in practice is the **closure**: including the edge model in the maximization is what makes $D$ right.
4. Work on intervals should go to the irregular edges: support changes, vanishing information and merging shapes. For them neither $3.84$ nor any cutoff in this folder is justified.
