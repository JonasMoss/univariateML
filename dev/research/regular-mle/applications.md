# How the families satisfy the assumptions

The [ledger](coverage.csv) has 422 rows across 84 families. A row is one family, one set of held
coordinates and one stratum of true values, and may describe a continuum of truths. These are the regular
and nonsmooth rows among the 1,049 in the [asymptotics map](../asymptotics-coverage/README.md). The other 627 have another local
geometry. Counts are rows, not theorems.

Everything here is a **local written argument** at a fixed truth under the conditions listed in the ledger. Lean
proofs of individual limits are recorded there row by row. Rank and recovery are in [identification](identification.md), consistency in
[consistency](consistency.md). A limit for the fitted parameter needs all of them.

| Status of the fit | Rows | What follows |
|---|---:|---|
| Interior | 366 | Efficient expansion for a consistent near-maximizer |
| Interior and bound | 12 | Treat the interior and the active half-space separately |
| Bound only | 9 | GED or SGED at exponent one. Use the ambient expansion and a cone |
| Within cell | 3 | Recover size one, then use the continuous coordinate |
| Local only | 32 | Ordinary likelihood is unbounded. Compare over a small ball or [restrict the fit](restricted-fits.md) |

The first two lines are the 378 **open** rows. Every row has the uniform remainder (U), an empirical bound and strict
differentiability by the [segment test](#the-segment-test-for-every-row).

A stationary point or a consistent local root does not certify the likelihood gap. Under an active coordinate bound the
projection describes the scaled fit and the gain, not exact selection of the face. A local result can also
hold where the global fit fails: a nonstandard beta endpoint above exponent two has a Gaussian local law although a free shape there permits a spike.

## Family table

Routes refer to the [calculations](#calculations). "Square modulus" is the argument for (SM), "Selectors" the
argument for a short selector (or "smooth" for a common envelope), and "Dominated $C^1$" the number of rows passing the [dominated score test](#dominated-scores).
Consistency letters refer to [the window proofs](consistency.md#4-proofs-for-the-ledger). Recovery links to the path classification behind the [recovery audit](identification.md#3-recovering-the-chart-from-the-law). The last column gives the condition on the truth when more than a strict interior point is needed. Every other quantity is local to the truth, with positive shapes and scales away from forbidden endpoints.

<!-- family table: python3 screens.py -->
| Family | Route | Rows | Open | Local only | Bound or cell | Square modulus | Selectors | Dominated $C^1$ | Consistency | Recovery | Truths beyond a strict interior point |
|---|---|---:|---:|---:|---:|---|---|---:|---|---|---|
| bbinom | D | 7 | 5 | 0 | 2 | Lipschitz root | finite | 7 | C | [counts](../law-closure/counts.md) | At size one fit one shape only within cell. Otherwise size >= 2. |
| beta | E | 3 | 3 | 0 | 0 | Lipschitz root | elementary | 3 | T | [beta](../law-closure/beta.md) |  |
| betapr | P | 7 | 7 | 0 | 0 | Lipschitz root | elementary | 7 | T | [gb2](../law-closure/gb2.md) |  |
| bhatt | M | 7 | 7 | 0 | 0 | fiber norm | Pfaffian | 7 | L | [mixtures](../law-closure/mixtures.md) | Positive smoothing SD and positive half-width. |
| binom | E | 1 | 1 | 0 | 0 | Lipschitz root | finite | 1 | C | [counts](../law-closure/counts.md) | Fixed positive integer size. |
| bnbinom | D | 7 | 7 | 0 | 0 | Lipschitz root | smooth | 7 | C | [counts](../law-closure/counts.md) | Use identified labeling. If size and beta both free, exclude equality for inverse information. |
| burr | P | 7 | 7 | 0 | 0 | Lipschitz root | elementary | 7 | T | [gb2](../law-closure/gb2.md) |  |
| cauchy | L | 3 | 3 | 0 | 0 | Lipschitz root | elementary | 3 | S | [elementary](../law-closure/elementary.md) |  |
| cmb | E | 5 | 4 | 0 | 1 | Lipschitz root | finite | 5 | C | [counts](../law-closure/counts.md) | At size one fit probability only within cell. Otherwise size >= 2. |
| cmp | E | 3 | 3 | 0 | 0 | Lipschitz root | smooth, elementary | 3 | C | [counts](../law-closure/counts.md) | Positive dispersion and intensity. |
| dblpareto | J | 7 | 7 | 0 | 0 | Lipschitz root | elementary | 3 | T | [elementary](../law-closure/elementary.md) |  |
| dgamma | M | 3 | 3 | 0 | 0 | fiber norm | smooth, Pfaffian | 3 | C | [gamma](../law-closure/gamma.md) |  |
| dlaplace | E | 1 | 1 | 0 | 0 | Lipschitz root | elementary | 1 | C | [gamma](../law-closure/gamma.md) |  |
| dnorm | M | 3 | 3 | 0 | 0 | fiber norm | Pfaffian | 3 | C | [gamma](../law-closure/gamma.md) |  |
| dweibull | M | 3 | 3 | 0 | 0 | fiber norm | elementary | 3 | C | [gamma](../law-closure/gamma.md) |  |
| emg | M | 7 | 7 | 0 | 0 | fiber norm | Pfaffian | 7 | L | [mixtures](../law-closure/mixtures.md) |  |
| exp | E | 1 | 1 | 0 | 0 | Lipschitz root | elementary | 1 | L | [elementary](../law-closure/elementary.md) |  |
| expweibull | W | 7 | 7 | 0 | 0 | Lipschitz root | elementary | 7 | T | [beta](../law-closure/beta.md) |  |
| fatigue | W | 7 | 6 | 1 | 0 | Lipschitz root | elementary | 3 | X, F, V | [mixtures](../law-closure/mixtures.md) |  |
| foldnorm | M | 3 | 3 | 0 | 0 | fiber norm | elementary | 3 | L | [mixtures](../law-closure/mixtures.md) | Nonzero location for its free derivative. |
| fpareto | P | 21 | 8 | 13 | 0 | moving power, Lipschitz root | elementary | 5 | X, T, P | [gb2](../law-closure/gb2.md) | Free minimum, require shape2 * shape3 > 2. |
| frechet | W | 7 | 7 | 0 | 0 | Lipschitz root | elementary | 3 | Q, T | [elementary](../law-closure/elementary.md) |  |
| gamma | E | 3 | 3 | 0 | 0 | Lipschitz root | elementary | 3 | T | [gamma](../law-closure/gamma.md) |  |
| gb2 | P | 7 | 7 | 0 | 0 | Lipschitz root | elementary | 7 | T | [gb2](../law-closure/gb2.md) |  |
| ged | J | 11 | 9 | 0 | 2 | moving power | elementary | 3 | S | [shapes](../law-closure/shapes.md) | nu > 1/2 in ambient moving-knot model. Preserve the fit restriction when nu is free. |
| genbeta | B | 14 | 10 | 4 | 0 | moving power, Lipschitz root | elementary | 6 | X, B, T | [beta](../law-closure/beta.md) | Free scale requires shape2 > 2. Exclude shape2 = 1 for inverse information if shape1 and shape3 both free. |
| gengamma | W | 7 | 7 | 0 | 0 | Lipschitz root | elementary | 7 | T | [gamma](../law-closure/gamma.md) |  |
| geom | E | 1 | 1 | 0 | 0 | Lipschitz root | elementary | 1 | C | [counts](../law-closure/counts.md) |  |
| gev | Q | 4 | 4 | 0 | 0 | quantile tails | elementary | 0 | Q | [elementary](../law-closure/elementary.md) | xi > -1/2. Keep any fitted upper bound. |
| gompertz | W | 3 | 3 | 0 | 0 | Lipschitz root | elementary | 3 | L | [mixtures](../law-closure/mixtures.md) |  |
| gpd | Q | 3 | 3 | 0 | 0 | quantile tails | elementary | 0 | A | [elementary](../law-closure/elementary.md) | Threshold held, xi > -1/2. |
| gumbel | L | 3 | 3 | 0 | 0 | Lipschitz root | elementary | 3 | L | [elementary](../law-closure/elementary.md) |  |
| hcauchy | L | 1 | 1 | 0 | 0 | Lipschitz root | elementary | 1 | S | [elementary](../law-closure/elementary.md) |  |
| hnorm | E | 1 | 1 | 0 | 0 | Lipschitz root | elementary | 1 | L | [elementary](../law-closure/elementary.md) |  |
| ht | T | 3 | 3 | 0 | 0 | Lipschitz root | elementary | 3 | A | [shapes](../law-closure/shapes.md) |  |
| huber | J | 7 | 7 | 0 | 0 | Lipschitz root | elementary | 7 | L | [shapes](../law-closure/shapes.md) | Join finite and positive. |
| invburr | P | 7 | 7 | 0 | 0 | Lipschitz root | elementary | 7 | T | [gb2](../law-closure/gb2.md) |  |
| invexp | E | 1 | 1 | 0 | 0 | Lipschitz root | elementary | 1 | T | [elementary](../law-closure/elementary.md) |  |
| invgamma | E | 3 | 3 | 0 | 0 | Lipschitz root | elementary | 3 | T | [gamma](../law-closure/gamma.md) |  |
| invgauss | E | 3 | 3 | 0 | 0 | Lipschitz root | elementary | 3 | T | [mixtures](../law-closure/mixtures.md) |  |
| invparalogis | P | 3 | 3 | 0 | 0 | Lipschitz root | elementary | 3 | T | [gb2](../law-closure/gb2.md) |  |
| invpareto | P | 3 | 3 | 0 | 0 | Lipschitz root | elementary | 3 | T | [elementary](../law-closure/elementary.md) |  |
| invtrgamma | W | 7 | 7 | 0 | 0 | Lipschitz root | elementary | 7 | T | [gamma](../law-closure/gamma.md) |  |
| invweibull | L | 3 | 3 | 0 | 0 | Lipschitz root | elementary | 3 | T | [elementary](../law-closure/elementary.md) |  |
| kumar | B | 3 | 3 | 0 | 0 | Lipschitz root | elementary | 3 | B | [beta](../law-closure/beta.md) |  |
| laplace | L | 3 | 3 | 0 | 0 | Lipschitz root | elementary | 1 | L | [elementary](../law-closure/elementary.md) |  |
| lgamma | E | 3 | 3 | 0 | 0 | Lipschitz root | elementary | 3 | T | [gamma](../law-closure/gamma.md) |  |
| lgser | E | 1 | 1 | 0 | 0 | Lipschitz root | elementary | 1 | C | [elementary](../law-closure/elementary.md) |  |
| llogis | L | 3 | 3 | 0 | 0 | Lipschitz root | elementary | 3 | T | [elementary](../law-closure/elementary.md) |  |
| lnorm | E | 3 | 3 | 0 | 0 | Lipschitz root | elementary | 3 | T | [elementary](../law-closure/elementary.md) |  |
| logis | L | 3 | 3 | 0 | 0 | Lipschitz root | elementary | 3 | L | [elementary](../law-closure/elementary.md) |  |
| logitnorm | E | 3 | 3 | 0 | 0 | Lipschitz root | elementary | 3 | T | [elementary](../law-closure/elementary.md) |  |
| lomax | P | 3 | 3 | 0 | 0 | Lipschitz root | elementary | 3 | T | [elementary](../law-closure/elementary.md) |  |
| lst | T | 7 | 7 | 0 | 0 | Lipschitz root | elementary | 7 | S, A | [shapes](../law-closure/shapes.md) |  |
| naka | E | 3 | 3 | 0 | 0 | Lipschitz root | elementary | 3 | T | [gamma](../law-closure/gamma.md) |  |
| nbinom | D | 3 | 3 | 0 | 0 | Lipschitz root | smooth, elementary | 3 | C | [counts](../law-closure/counts.md) |  |
| nig | M | 3 | 3 | 0 | 0 | fiber norm | Pfaffian | 3 | N | [mixtures](../law-closure/mixtures.md) | alpha > abs(beta), delta > 0. |
| norm | E | 3 | 3 | 0 | 0 | Lipschitz root | elementary | 3 | L | [elementary](../law-closure/elementary.md) |  |
| nsbeta | B | 15 | 8 | 7 | 0 | moving power, Lipschitz root | elementary | 3 | X, T, L | [beta](../law-closure/beta.md) | Require shape > 2 at each moving endpoint only. Other shapes positive. |
| paralogis | P | 3 | 3 | 0 | 0 | Lipschitz root | elementary | 3 | T | [gb2](../law-closure/gb2.md) |  |
| pareto | E | 1 | 1 | 0 | 0 | Lipschitz root | elementary | 1 | A | [elementary](../law-closure/elementary.md) |  |
| pareto2 | P | 3 | 3 | 0 | 0 | Lipschitz root | elementary | 3 | T | [elementary](../law-closure/elementary.md) |  |
| pareto3 | P | 7 | 5 | 2 | 0 | moving power, Lipschitz root | elementary | 3 | X, T, P | [gb2](../law-closure/gb2.md) | Free minimum, require shape > 2. |
| pareto4 | P | 15 | 10 | 5 | 0 | moving power, Lipschitz root | elementary | 7 | X, T, P | [gb2](../law-closure/gb2.md) | Free minimum, require shape2 > 2. |
| pgw | W | 7 | 7 | 0 | 0 | Lipschitz root | elementary | 7 | T | [beta](../law-closure/beta.md) | Mathematical family, no fitter claim. |
| pig | M | 3 | 3 | 0 | 0 | fiber norm | smooth | 3 | C | [mixtures](../law-closure/mixtures.md) |  |
| pois | E | 1 | 1 | 0 | 0 | Lipschitz root | elementary | 1 | C | [elementary](../law-closure/elementary.md) |  |
| power | E | 1 | 1 | 0 | 0 | Lipschitz root | elementary | 1 | T | [elementary](../law-closure/elementary.md) |  |
| rayleigh | E | 1 | 1 | 0 | 0 | Lipschitz root | elementary | 1 | L | [elementary](../law-closure/elementary.md) |  |
| sged | J | 29 | 22 | 0 | 7 | moving power | elementary | 0 | S | [shapes](../law-closure/shapes.md) | nu > 1/2 in ambient moving-knot model. Preserve the fit restriction when nu is free. |
| sgomp | W | 3 | 3 | 0 | 0 | Lipschitz root | elementary | 3 | L | [mixtures](../law-closure/mixtures.md) |  |
| skellam | M | 3 | 3 | 0 | 0 | fiber norm | smooth | 3 | C | [elementary](../law-closure/elementary.md) |  |
| slash | L | 3 | 3 | 0 | 0 | Lipschitz root | elementary | 3 | S | [elementary](../law-closure/elementary.md) |  |
| sn | T | 9 | 9 | 0 | 0 | Lipschitz root | Pfaffian | 9 | L | [shapes](../law-closure/shapes.md) | At zero slant do not fit location and slant together in the regular chart. |
| snorm | J | 7 | 7 | 0 | 0 | Lipschitz root | elementary | 7 | L | [shapes](../law-closure/shapes.md) |  |
| sstd | J | 14 | 14 | 0 | 0 | Lipschitz root | elementary | 14 | S | [shapes](../law-closure/shapes.md) | nu > 2 in mean and SD coordinates. |
| st | T | 9 | 9 | 0 | 0 | Lipschitz root | analytic | 9 | S | [shapes](../law-closure/shapes.md) |  |
| std | T | 7 | 7 | 0 | 0 | Lipschitz root | elementary | 7 | S | [shapes](../law-closure/shapes.md) | nu > 2 in mean and SD coordinates. |
| tlambda | Q | 6 | 6 | 0 | 0 | quantile tails | elementary | 0 | Q, A | [shapes](../law-closure/shapes.md) | lambda < 1/2. Keep any fitted lower bound. |
| trgamma | W | 7 | 7 | 0 | 0 | Lipschitz root | elementary | 7 | T | [gamma](../law-closure/gamma.md) |  |
| triang | J | 1 | 1 | 0 | 0 | Lipschitz root | elementary | 0 | L | [elementary](../law-closure/elementary.md) | Fixed endpoints, mode strictly inside. |
| weibull | L | 3 | 3 | 0 | 0 | Lipschitz root | elementary | 3 | T | [elementary](../law-closure/elementary.md) |  |
| yulesimon | D | 1 | 1 | 0 | 0 | Lipschitz root | smooth | 1 | C | [elementary](../law-closure/elementary.md) |  |
| zeta | E | 1 | 1 | 0 | 0 | Lipschitz root | elementary | 1 | C | [elementary](../law-closure/elementary.md) |  |
| **Total** |  | 422 | 378 | 32 | 12 |  |  | 309 |  |  |  |
<!-- end of family table -->

## Calculations

Work on a sufficiently small compact parameter box in the stated open domain. All positive parameters then have positive lower bounds. Constants can depend on the box. For a density proportional to $k$ use $w=\sqrt{k}$, so $4|\nabla w|^2=k|\nabla\log k|^2$ in its positive region. Omit fixed null points. At moving boundaries use the stated continuous extension. Smooth changes of coordinates and holding any subset are covered by the [normalization and restriction rules](envelopes.md#4-normalization-restriction-marginalization-and-projection). In particular, smooth scalar normalizers need not be definable. The elementary kernels with powers below use the real exponential field. When a normalizer is removed, apply the energy argument to the raw kernel and normalize by its norm. A parameter-dependent substitution in an energy integral is only an integration device. Take derivatives at fixed observation first.

### E. Natural exponential charts

For a fixed carrier and statistic $T$, let $w_\eta=\exp(\eta^TT/2)$ relative to that carrier. Put a closed coordinate box strictly inside the natural domain and surround it by a slightly larger such box. The squared derivative supremum on the inner box is bounded by a constant times the sum of the exponential kernels at the outer vertices, since the extra coordinate margins absorb $1+|T|^2$. These integrals are finite by construction. The [smooth alternative](envelopes.md#a-smooth-envelope) gives the conclusion without any definability assumption. Information in natural coordinates is the covariance of $T$, positive definite exactly when there is no affine dependence a.s. Normalization and restriction give the claimed charts.

| Families | Statistics or fixed reduction | Interior conditions |
|---|---|---|
| beta | $\log x,\log(1-x)$ | positive shapes |
| gamma, exp, invgamma, invexp, lgamma | $\log y,y$ for gamma, $y$ for exponential. Use reciprocal for inverse families and $y=\log x$ for lgamma | positive shape and rate or scale |
| norm, lnorm, logitnorm | $y,y^2$ after identity, log or logit | positive scale |
| invgauss | $x,1/x$ with carrier $x^{-3/2}$ | both natural coefficients negative |
| naka, rayleigh | squared observation is gamma or exponential | positive parameters |
| hnorm | square the distance above the fixed endpoint | positive scale |
| pareto, power | signed log ratio to fixed endpoint is exponential | positive shape |
| pois, geom, lgser, zeta, dlaplace | count, log count for zeta, absolute distance to fixed integer for dlaplace | positive Poisson mean, zeta exponent above one, remaining probabilities strictly between zero and one |
| cmp | $k,\log(k!)$ | positive intensity and dispersion |
| binom, cmb | $k,\log {N\choose k}$ with fixed size, omitting the second statistic for binom | interior probability, finite dispersion in its ambient chart |

The binomial coefficient statistic is constant at size one. Drop an unidentified coordinate before making an inverse-information assertion. This calculation never differentiates a size label.

### L. Elementary location and scale

For $z=(x-m)/s$ and a fixed locally absolutely continuous root $q(z)$, the two derivatives of $s^{-1/2}q(z)$ are $-s^{-3/2}q'(z)$ and $-s^{-3/2}(q/2+zq')$. Thus $\int(1+z^2)|q'|^2<\infty$ gives continuous energy by substitution. Use the [energy test](envelopes.md#strict-differentiability) for definable roots. For logis and Laplace the density decays exponentially and the log slope is bounded a.e. For Gumbel $e^{-z}$ is exponential and the log slope is $e^{-z}-1$. Its squared product with $1+|z|$ is integrable by finite polynomial moments of an exponential variable and integrability of squared logs at zero. For Cauchy and slash the density is $O(|z|^{-2})$ at infinity with log slope $O(1/|z|)$. For slash use the removable value of $(1-e^{-z^2/2})/z^2$ at zero. For hcauchy fix the endpoint and restrict the scale calculation to one half. The log data for Weibull, inverse Weibull and llogis are location-scale forms of reflected Gumbel, Gumbel and logistic. The transformations have fixed Jacobians.

### P. Power tails and moving lower endpoints

One kernel covers GB2, Feller–Pareto, beta prime, Burr, inverse Burr, both paralogistics, inverse Pareto, Lomax and Pareto II–IV. Write $y=(x-m)/s>0$ and use
$$
k=s^{-1}y^{pa-1}(1+y^p)^{-(a+b)},\qquad a,b,p,s>0.
$$
GB2 and Feller–Pareto use $(a,b,p)=(\text{shape3},\text{shape1},\text{shape2})$. Beta prime fixes $p=1$. Burr and Pareto IV fix $a=1$, inverse Burr fixes $b=1$, Pareto III fixes both to one. Paralogistic ties $b=p$ in Burr, its inverse ties $a=p$ in inverse Burr. Inverse Pareto takes $b=p=1$. Lomax and Pareto II take $a=p=1$, with reciprocal scale for the rate convention.

At fixed observation all shape log derivatives are bounded by $C(1+|\log y|)$ since $y^p/(1+y^p)\le1$. The scale log derivative is bounded. The threshold log derivative is bounded by $C/y$. Against $k\,dx$ the resulting squares are dominated by powers $y^{\inf(pa)-1}$ at zero and $y^{-1-\inf(pb)}$ at infinity times $C(1+\log^2 y)$ and, only for a moving threshold, an additional $1+y^{-2}$. Thus take $pa>2$ when the threshold moves. At that edge the zero extension is continuous. With fixed threshold no such restriction applies. This gives continuous energy by dominated convergence. The stationary and moving cases use the same nuisance calculation.

### B. Bounded power edges

Let $l<u$ and $a,b>2$. Use the unnormalized square root
$$
w(x)=(x-l)_+^{(a-1)/2}(u-x)_+^{(b-1)/2}.
$$
Its section is continuous in all four parameters, and smooth locally at the truth for every $x$ except the two endpoints. Inside the support its four derivatives are $w$ times
$$
-\frac{a-1}{2(x-l)},\qquad \frac{b-1}{2(u-x)},\qquad
\tfrac12\log(x-l),\qquad \tfrac12\log(u-x).
$$
Outside, they vanish away from contact. After substituting $y=(x-l)/(u-l)$, the squared gradient integral varies continuously by domination on $0<y<1$. On a compact parameter box with shapes bounded below by $a_*,b_*>2$ and width bounded away from zero, a constant times $y^{a_*-3}(1-y)^{b_*-3}(1+|\log y|^2+|\log(1-y)|^2)$ suffices. This domination is in standardized coordinates. Taking the pointwise supremum of the squared endpoint derivative in the original observation coordinate could give infinity on a whole interval for a shape below three.

The [energy test](envelopes.md#strict-differentiability) and [normalization](envelopes.md#4-normalization-restriction-marginalization-and-projection) now give (U) jointly. The four score directions are independent after centering, by the distinct poles and logarithms at the two ends. A small closed ball in this chart admits a maximum. Allowing shapes below one far from the truth can destroy global attainment. With both endpoints held the same test works for **all** positive shapes, since only logarithms remain. At exponent two a free endpoint has a nonintegrable squared derivative. Below two the lost mass alone rules out DQM for an inward displacement.

For nsbeta with just one endpoint moving, only that endpoint contributes a pole. The opposite shape need only be positive. For example, differentiate $\log[(x-l)^{a-1}(u-x)^{b-1}]$ with $u$ held. The only distance denominator is $x-l$.

For genbeta put $y=x/s\in(0,1)$ and
$$
k=s^{-1}y^{pa-1}(1-y^p)^{b-1}
$$
with $a,b,p$ the three shapes in order. Kumaraswamy fixes $a=s=1$. Near one, $1-y^p$ is uniformly comparable to $1-y$ and $y^p\log y/(1-y^p)$ is bounded. Shape log derivatives grow at most logarithmically at either end. The scale derivative is bounded near zero and $O((1-y)^{-1})$ near one. Thus $b>2$ suffices for moving scale. With scale held, all positive shapes give (U), even on the ridge $b=1$ where $a,p$ enter only through their product at fixed $b$. Restrict the rank conclusion accordingly.

### J. Joins and cusps

Use $w(x)=\exp(-|z|^v/2)$, $z=(x-m)/s$, $s>0$, $v>1/2$. At each fixed trial only the join $x=m$ needs to be omitted from differentiation. For $x$ different from the true join, an observation-dependent neighborhood avoids it. The absolute derivatives for location, scale and exponent respectively are
$$
w\frac{v}{2s}|z|^{v-1},\qquad
w\frac{v}{2s}|z|^v,\qquad
\tfrac12w|z|^v\big|\log|z|\big|.
$$
In the squared gradient integral use $dx=s\,dz$. For $v$ in a compact interval $[v_*,v^*]$ above $1/2$ and scale in a compact positive interval, the near-zero bound is a constant times $|z|^{2v_*-2}(1+\log^2|z|)$, and at infinity the factor $\exp(-|z|^{v_*})$ dominates all required powers and logarithms. This gives (U) in all three parameters. At $v=1/2$ the location derivative has infinite squared integral. With location held, all positive exponents work. This is the same calculation as for beta in the sense that we integrate at each trial before asking for continuity.

This proves GED with its physical scale replaced by the kernel width, a smooth positive conversion on compact positive exponent intervals. For SGED use the same two half-kernels with separate positive widths $s_-,s_+$ about a single knot. The integrals split into two copies. For snorm and sstd use the Gaussian and Student versions of these half-kernels, matching their heights at the knot. In each case join continuity is automatic. The conversion from knot, common width and width ratio to mean, standard deviation and skew uses the first two half-moments. They are smooth by the gamma formulas for GED and ordinary Student formulas for $\nu>2$. For example, for half-kernel integrals $M_j=\int_0^\infty z^j k(z)dz$ the signed moment about the knot is $(s_+^{j+1}+(-1)^j s_-^{j+1})M_j/[(s_++s_-)M_0]$. The variance is positive, so centering and scaling are smooth. A fixed reported mean alone need not freeze the knot. Use the moving-knot proof for $v>1/2$, including the ambient extension at $v=1$. For a genuinely fixed knot remove the location derivative.

For dblpareto take logs of data. The density about the knot is proportional to $e^{-r_+z}$ on the right and $e^{r_-z}$ on the left, with positive rates. Log derivatives grow at most linearly against uniform exponential tails. For Huber the loss is $z^2/2$ up to $|z|=e$ and $e|z|-e^2/2$ outside. At any finite positive join $e$ the same tail and derivative bounds apply, also for the $e$ derivative. For triang with endpoints standardized to zero and one and mode $c$ interior, the two roots $\sqrt{2x/c}$ and $\sqrt{2(1-x)/(1-c)}$ agree at the join. The two log slopes in $c$ are $-1/c$ and $1/(1-c)$ on sets of masses $c$ and $1-c$. The information $1/[c(1-c)]$ is continuous.

### T. Student tails and skew

For lst, std and ht use the kernel $(1+z^2/\nu)^{-(\nu+1)/2}$ in the usual standardized coordinate. Location and scale log derivatives are bounded, and the degrees-of-freedom derivative is $O(1+\log(1+|z|))$. A common squared root-gradient bound in the original observation is $C(1+|x|)^{-1-\nu_*}(1+\log^2(1+|x|))$ with $\nu_*>0$. Restrict to a fixed half-line for ht and use the smooth variance conversion for std at $\nu>2$. For st multiply the ordinary Student density by
$$
2T_{\nu+1}\left(\alpha z\sqrt{(\nu+1)/(\nu+z^2)}\right).
$$
Its argument and parameter derivatives are bounded on the box. The cdf and its needed first derivatives are continuous on compact argument and shape ranges by integrating the same Student derivative bound. The multiplier is bounded away from zero. The [smooth alternative](envelopes.md#a-smooth-envelope) therefore applies directly without assuming definability of a varying cdf. For sn replace the factor by $2\Phi(\alpha z)$ and the base by normal. The normal reverse hazard is $O(1+|\alpha z|)$ by the Mills bound, so polynomial factors times a common Gaussian tail dominate. At zero slant the location and slant scores are collinear if both are fitted.

### W. Positive shapes and thin tails

Write $z=x/s>0$ with fixed lower support unless stated otherwise. The following bounds are uniform on small compact boxes.

* For trgamma the density in $z$ is proportional to $z^{pk-1}e^{-z^p}$. All log derivatives are bounded by $C(1+z^p)(1+|\log z|)$. At zero use $\inf(pk)>0$, and at infinity use the stretched exponential with the smallest power. Reciprocal data give invtrgamma.
* For expweibull the extra factor beyond Weibull is $(1-e^{-z^p})^{b-1}$ up to a constant. At zero the combined density is $O(z^{\inf(pb)-1})$, with at most logarithmic score growth since $u/(e^u-1)\le1$. At infinity the extra log derivatives are bounded. For pgw use $z^{p-1}(1+z^p)^{b-1}\exp(1-(1+z^p)^b)$. The near-zero exponent is $p-1$ and the upper tail is bounded by a polynomial times $\exp(-z^{\inf(pb)})$ for $z\ge1$. Differentiation adds only powers and logs.
* For positive Gompertz parameters $a,b$ the density is $a\exp(bx-a(e^{bx}-1)/b)$. The squared log derivatives grow at most as $C(1+x)^2 e^{2b^*x}$, dominated after multiplication by the double exponential tail. Shifted Gompertz has density $b e^{-bx-\eta e^{-bx}}[1+\eta(1-e^{-bx})]$ for $x>0$. Positive parameters give bounded bracket away from zero and at most linear scores against exponential tails.
* For frechet take $z=(x-m)/s>0$ and density proportional to $s^{-1}z^{-1-a}e^{-z^{-a}}$. The location score adds a factor $1/z$ to the bound $C(1+z^{-a})(1+|\log z|)$ for other scores. The left exponential dominates all powers, and the right power tail integrates squared logs. For fatigue use $y=x-m>0$, density proportional to $(y+b)y^{-3/2}\exp[-(y/b+b/y-2)/(2a^2)]$. Scores are bounded by a polynomial in $y,1/y$ against $C(y+b)y^{-3/2}e^{-c(y+1/y)}$. Both roots extend continuously by zero, so the argument includes moving location.
* For gengamma in the Prentice chart use $z=(\log x-m)/s$ and the unnormalized kernel density on log data $s^{-1}\exp[-z^2 H(Qz)]$, $H(t)=(e^t-1-t)/t^2$, $H(0)=1/2$. This removes the possibly singular normalizing formula at zero. From $H(t)=\int_0^1(1-v)e^{vt}dv$ we have $0\le H'\le H$. Also $H(t)\ge c/(1+|t|)$ by integrating over the first $1/(2+2|t|)$ units. Write $D=z^2 H(Qz)$. For $|z|\ge1$, $D\ge c'|z|$, and log derivatives are bounded by $C(1+|z|)^2(1+D)$. Multiplication by $e^{-D}$ absorbs the powers of $D$. On bounded $z$ all expressions extend smoothly. This includes $Q=0$.

### Q. Moving supports through quantiles

For a monotone representation $x=m+s z(u)$ with fixed latent density $b(u)$, the log density at the trial's own quantile is $\log b(u)-\log s-\log|z'(u)|$. To compute its score, differentiate first holding $x$ fixed, thus using
$$
\partial_\theta u=-\frac{\partial_\theta(m+s z(u))}{s z'(u)}
$$
with the derivative in the numerator taken at fixed $u$. Integrate the squared score against $b(u)du$. Definability follows by uniqueness of the inverse and the elementary formulas, with the exponential field understood. At finite moving endpoints below, the limiting density is zero. For parameters tending to an interior trial and observations approaching a finite endpoint the inverse coordinate must tend to the corresponding end by monotonicity. The density bounds below then give continuity of the zero extension.

**Tukey lambda.** Use uniform $0<u<1$ and $z=(u^\lambda-(1-u)^\lambda)/\lambda$ with the logarithmic limit at zero. On $u<1/2$ put $A=z'=u^{\lambda-1}+(1-u)^{\lambda-1}$. On a compact interval with $\lambda\le L<1/2$, $A\asymp u^{\lambda-1}$, $|A'/A|\le C/u$ and $|\partial_\lambda\log A|\le C(1+|\log u|)$. Integrating $t^{\lambda-1}$ between $u$ and $1-u$ and differentiating under this integral gives
$$
|z|+|\partial_\lambda z|\le C(1+|\log u|^2)\max(1,u^\lambda).
$$
Thus all scores are bounded by $C(1+|\log u|^2)u^{-\max(0,L)}$, square integrable. Reflect at the other end. This includes the logistic chart. The inverse density factor $1/A$ vanishes uniformly at the ends.

**GEV and GPD.** Take $Y$ standard exponential for GEV and uniform on $(0,1)$ for GPD, put $u=\log Y$ and $z=(e^{-\xi u}-1)/\xi$, extended to $-u$ at zero. The threshold $m$ is fixed for GPD. The density at the quantile is $s^{-1}e^{(1+\xi)u}$ times $e^{-e^u}$ for GEV and times one for GPD. On a compact shape interval $l\le\xi\le L$ with $l>-1/2$, $z'=-e^{-\xi u}$. From $z=-\int_0^u e^{-\xi t}dt$,
$$
|\partial_\theta u|\le C(1+u^2)\max(1,e^{\xi u}).
$$
The score also includes the explicit $u$ shape term and a factor bounded by $C(1+e^u)$ multiplying $\partial_\theta u$. At minus infinity squared integrability follows from $1+2\min(l,0)>0$ against $e^u du$. At plus infinity GEV has superexponential decay. The density vanishes uniformly at the moving ends by the same formulas. These bounds and pointwise continuity in parameters at fixed latent coordinate prove energy continuity through zero. For GPD the finite left endpoint is fixed and may be discarded as a common null point.

### M. Integrating out a latent variable

We verify the [smooth alternative](envelopes.md#a-smooth-envelope) **before** observation. In each case the complete log derivatives have polynomial bounds in the listed variables. The product of the density and the squared bounds is integrable uniformly by the majorants given here. These are bounds on the original joint observation coordinates with fixed integration measure. Strictly positive marginal norms hold on their fixed support.

* For bhatt take independent uniform $U$ on $[-1,1]$ with $X\mid U\sim N(m+aU,s^2)$. The means are bounded and a common Gaussian tail times a polynomial works. For emg use $Y$ exponential of rate $\lambda$, $X\mid Y\sim N(m+Y,s^2)$. Use $Ce^{-cY-c(x-Y)^2}$ times a polynomial. For foldnorm sum the two normal densities at $x,-x$ for $x>0$, treating sign as latent.
* For nig put $\gamma=\sqrt{\alpha^2-\beta^2}>0$, $\delta>0$. Use mixing density proportional to $y^{-3/2}\exp[\delta\gamma-(\delta^2/y+\gamma^2 y)/2]$ with factor $\delta/\sqrt{2\pi}$ and conditional $N(m+\beta y,y)$. Integration gives the dossier kernel by the integral representation of $K_1$. A common joint bound is $Cy^{-2}\exp[-c(y+1/y+x^2/y)]$. Indeed $x^2/y\le3[(x-m-\beta y)^2/y+m^2/y+\beta^2 y]$, and the mixing exponent controls the last two terms uniformly. Derivatives add powers of $x,y,1/y$ only. Integrate in $x$ first. This is strictly inside $\alpha>|\beta|$.
* For pig use a Poisson count conditional on an inverse Gaussian mean variable $Y$ of mean $m$ and shape $a$. Its mixing density is bounded by $Cy^{-3/2}e^{-c(y+1/y)}$, and its scores grow at most linearly in $y+1/y$. The conditional Poisson kernel sums to one and has no model parameters. The mixture identity follows by integrating $y^{k-3/2}\exp[-(1+a/(2m^2))y-a/(2y)]$ using the defining Bessel integral.
* For skellam observe the difference of independent Poisson counts, with counting measure on each fiber. Complete score bounds grow linearly in the two counts and the factorial tails dominate them uniformly.
* For dgamma and dnorm the observation is the integer bin $[k,k+1)$ of a gamma or normal draw. Integrate using Lebesgue measure in that bin. The larger-box bound in E is a common majorant for the complete gradients and the bin probabilities are positive. A similar binning of Weibull with survival $\exp(-a x^b)$ gives dweibull with $a=-\log(\mathrm{shape1})$, $b=\mathrm{shape2}$. Near zero the common squared-gradient bound is $C x^{b_*-1}(1+\log^2 x)$ and at infinity polynomial times stretched exponential.

### D. Other counts

For bbinom and fixed integer size the probabilities are positive smooth functions on a finite set, so the smooth alternative is immediate. For nbinom with real size $r$, probabilities have a uniform exponentially decaying bound times a polynomial in $1+k$, with score growth $O(1+k)$. For bnbinom and yulesimon the uniform bound is $C(1+k)^{-1-a_*}$ and scores grow at most logarithmically. Here $a_*$ is a positive lower bound on alpha and on rho respectively. Indeed the count-dependent factors apart from a geometric term for nbinom are
$$
\frac{\Gamma(k+r)}{\Gamma(k+1)},\qquad
\frac{\Gamma(k+r)\Gamma(k+b)}{\Gamma(k+1)\Gamma(k+a+b+r)},\qquad
\frac{\Gamma(k)}{\Gamma(k+1+\rho)}
$$
respectively, with $b$ the beta shape. Uniformity follows by expressing each gamma ratio as the exponential of the integral of the digamma function between the two arguments and using $\psi(k+t)=\log k+O(1/k)$ uniformly for bounded shifts at large $k$. Differentiate the log ratios directly for the score bounds. Hence the smooth alternative works. Bnbinom allows the exchange $b\leftrightarrow r$ and the free directions can lose rank at equality. This does not affect the square-root expansion.

## The segment test for every row

| Routes | Families | Rows | Source of the assumptions |
|---|---:|---:|---|
| L, P, B, J, W, Q | 43 | 287 | Continuous definable sections, smooth away from trial-specific exceptional points, continuous integrated energy |
| E | 23 | 47 | Exponential domination at outer vertices |
| T, D | 9 | 53 | Common square-integrable derivative bound |
| M | 9 | 35 | Common bound after taking a norm over each latent fiber |
| Total | 84 | 422 | Local charts only |

* **L.** Away from the Laplace knot and fixed support edges the displayed roots are smooth, including the removable slash value. Substitution in the two location-scale derivative formulas expresses $J$ through fixed finite integrals times continuous scale factors. Fixed data transformations include Weibull, inverse Weibull and log-logistic.
* **P, B.** Off finitely many endpoints, each fixed observation stays on the same smooth branch locally. For P the standardized squared location derivative has lower-edge power $pa-3$, requiring $pa>2$ when location moves. For B the corresponding power is the moving edge's shape minus three. A fixed edge contributes no such pole. The integrable bounds after substitution in [P and B](#p-power-tails-and-moving-lower-endpoints) give continuity of $J$. In particular, the shape-only beta chart needs no shape-above-two restriction.
* **J.** Omit the finitely many true joins for gradient continuity and the trial joins for differentiability at each trial. Split the energy integral there. The GED and SGED moving-knot bound has power $2v_*-2>-1$. The two-piece Gaussian and Student bounds, Huber and double-Pareto tails, and the triangular mode calculation give continuous energy in the other charts. Preserve the actual moving-knot restriction when reported parameters are held.
* **W.** The positive-coordinate powers, exponential tails and the Prentice continuation in [W](#w-positive-shapes-and-thin-tails) give continuity under the integral. For shifted Fréchet and fatigue use the shifted variable in the integral, omitting the current endpoint for differentiation.
* **Q.** Interior inverses are smooth by nonzero quantile slope, including the removable zero-shape limits. Off the true finite endpoints, exterior observations stay exterior locally. Integrate the fixed-observation derivatives in the trial quantile coordinate. The bounds in [Q](#q-moving-supports-through-quantiles) are integrable for Tukey $\lambda<1/2$ and GEV/GPD $\xi>-1/2$, with the GPD threshold held.
* In all six routes the kernel versions used in the calculations have continuous definable restrictions to compact segments off fixed null sets. Finite smooth monotone pieces and continuity yield absolute continuity by integrating on each piece up to its endpoints. Work before nondefinable normalizations or smooth changes of coordinate. The energy majorants in the **trial's integration variable** establish assumption 3. Assumption 2 is checked at **fixed observation**.
* **E, T, D.** The larger exponential box or the common smooth derivative bounds in the calculations give all three assumptions by ordinary differentiation and dominated convergence. The exponential shortcut for normalized natural parameters is $\rho(\eta,\zeta)=\exp(\psi((\eta+\zeta)/2)-(\psi(\eta)+\psi(\zeta))/2)$, with log partition $\psi$. Taylor expansion gives the doubled-root ray energy $v^T\nabla^2\psi(\eta)v$. The same formula covers smooth subcharts by the chain rule.
* **M.** For each observation take the norm of the joint root in the latent fiber. A positive fiber norm is differentiable with derivative bounded by the norm of the joint derivative. The common joint majorant in [M](#m-integrating-out-a-latent-variable) therefore gives a common marginal majorant by Fubini. This uses the marginal derivative, since the joint information alone can be strictly too large.

## The square modulus for every row

The two-point condition (SM) needs no VC bound. It holds in all 422 rows and in every regular FKML slice. Of the open rows 282 have a common root slope, 35 a slope after a norm on latent fibers, 48 a moving power and 13 quantile tails.

Use the fixed-observation majorants of E, T, D, W and L in the
calculations above, integrating between $h$ and
$k$. For instance, on fixed power edges every free shape derivative
adds at most logarithms to a strictly integrable power. This includes
ordinary beta at arbitrary positive shapes. At moving thin edges the
decaying exponential absorbs each inverse power. Laplace and the
bounded-slope J joins have matching heights, so the same bound holds
across the join. One can split a segment at a crossing or use the
fact that a continuous selection of finitely many uniformly Lipschitz
pieces on an interval has the same Lipschitz bound. Use the fixed-edge
calculations of P and B when the edge does not move.

The moving powers use the [two-trial bound](envelopes.md#features-that-move-with-several-parameters). Endpoints of P and B with density power $b-1$ have root exponent $(b-1)/2$ and need $b>2$ only at a moving edge. GED and SGED knots have the shape itself as exponent. At $k=0$ the condition bounds squared root differences over squared parameter distance by one integrable function, which the energy calculations alone do not give. The quantile rows are in [the quantile note](quantiles.md#a-direct-square-root-bound).

### Moving beta endpoints

Use a fixed increasing affine transformation putting the true endpoints
strictly inside $[0,1]$. For NSBeta let $l,u$ be the transformed endpoints
and $a,b$ the two density shapes. A raw square root is
$$
 w(x)=(x-l)_+^{(a-1)/2}(u-x)_+^{(b-1)/2}.
$$
Take $0<l_0<u_0<1$, $a_0,b_0>2$. The endpoints stay inside the interval
and remain ordered near truth. Translation and rescaling of the
ordinary beta density give this formula up to a positive constant
independent of $x$. Lean's **nsbeta_regular** proves the bound for
$q=w^2/\int_0^1 w^2$ with moving endpoints and moving shapes.

#### One moving endpoint

Write $S,p,a,b$ for genbeta scale, shape3, shape1 and shape2. Only
$S_0,p_0,a_0>0$ and $b_0>2$ are needed. Fix $L>S_0$ and change
observations by
$$
 X=L x^d,\qquad d>\max\{1/p_0,\ 3/(p_0a_0)\}.
$$
Both $L$ and $d$ are **constant across trials**. The original density
is proportional to $X^{pa-1}(1-(X/S)^p)^{b-1}$ for $0<X<S$.
Multiplying by the Jacobian $Ld x^{d-1}$ and taking square roots
gives, up to a trial-dependent constant,
$$
 w(x)=x^q(c-x^P)_+^B,\quad
 P=dp,\quad q=(dpa-1)/2,\quad c=(S/L)^p,\quad B=(b-1)/2.
$$
Near truth $P,q>1$, $0<c<1$ and $B>1/2$. The power change removes
any singular slope at the fixed end, even when $a_0$ is very small.
The observation is in $[0,1]$ under every local trial. Lean's
**genbeta_regular** constructs such a $d$ and proves the bound for
the normalized density. In this expression $z_0=c_0^{1/P_0}$
is the true edge in observation coordinates.

A single moving NSBeta edge gives exactly this experiment with $p=1$.

* For fixed lower endpoint $l$, put $X=Y-l$ and $S=u-l$.
  The shapes remain in their original order.
* For fixed upper endpoint $u$, put $X=u-Y$ and $S=u-l$.
  Interchange the shapes. The original lower shape is now $b$.

These are maps from data using only **held** endpoints. Standardizing
each observation by a moving endpoint would change the likelihood
comparison. With the fixed maps the Jacobian cancels from log gains.
For an unrestricted fit only the local chart needs the change of
variables. Consistency brings the fit into that chart with probability
tending to one. Retain the original global comparison.

#### The common bound

Write $R=\|h\|+\|k\|$, $\Delta=\|h-k\|$ for chart increments. Suppose
a signed feature $g_h(x)\le1$ is uniformly Lipschitz in $h$ and
$|g_0(x)|\ge m|x-z|$ for a fixed $m>0$. For a locally Lipschitz root
exponent $B_h$ with $B_0>1/2$, choose
$1/2<\alpha<\min(1,B_0)$. Shrink the ball so $B_h/\alpha\ge1$.

1. Apply the [translated power estimate](envelopes.md) with observation
   $g_0(x)$ and shifts $g_0(x)-g_h(x)$ and $g_0(x)-g_k(x)$. If $K$
   bounds the parameter Lipschitz constant, then
   $$
     |(g_h)_+^\alpha-(g_k)_+^\alpha|^2
       \le 3 K^2 m^{2\alpha-2}|x-z|^{2\alpha-2}R\Delta .
   $$
   The squared envelope is integrable. Omit only the true feature
   point, simultaneously for every trial. This is **Bound.edge**.
2. For $x,y\in[0,1]$ and $s,t\ge1$,
   $|x^s-y^t|\le s|x-y|+|s-t|$. Use the slope in $x$ and
   $x^s|\log x|\le1$ with the continuous value at zero. Apply this
   to the inner power raised again to $B_h/\alpha$. Products of
   bounded factors obey the same type of estimate by subtraction
   and $(u+v)^2\le2u^2+2v^2$.
3. The two affine features have $m=1$. For the generalized beta edge,
   $|z^P-x^P|\ge z^{P-1}|z-x|$ for $P\ge1$, $z>0$ and $x\ge0$.
   Indeed $x^P$ is at most $xz^{P-1}$ below $z$ and at least that
   above $z$. Apply this at truth. The exponent bound in step 2
   gives the needed Lipschitz control of $c-x^P$ and of $x^q$.
4. Write $N_h=\|w_h\|_2$. The squared bound
   $|w_h-w_k|^2\le W R\Delta$ gives
   $|N_h-N_k|^2\le \|W\|_1 R\Delta$. Since $N_0>0$, a smaller ball
   has $N_h\ge m'>0$. The reciprocal obeys the same bound with
   factor $(m')^{-4}$. Apply the product rule to $w_h/N_h$.
   This is **Bound.normalize**. The proof does not compute any beta
   constants or their derivatives.

#### Rank and the ordinary limit

At fixed observations away from the true endpoints the raw roots are
differentiable at truth, vanishing locally outside the support. The
case $k=0$ of the bound dominates their difference quotients in
$L^2$, hence gives the derivative into $L^2$ by dominated convergence
along any sequence. The norm is differentiable at a nonzero vector,
so this also supplies pointwise differentiability of the normalized
roots. A null direction of the normalized derivative is exactly a
direction in which the raw log-root derivative is constant in $x$
on the open support. Almost-everywhere equality there implies equality
by continuity.

For two moving edges, the poles at $l,u$ force both endpoint velocities
to vanish. The logarithms at each end then force both shape velocities
to vanish.

For one moving edge let the velocities of $(q,c,P,B)$ be $(Q,C,H,D)$.
The expression required to be constant is
$$
  Q\log x+D\log(c-x^P)+B\frac{C-Hx^P\log x}{c-x^P},
  \qquad 0<x<z=c^{1/P}.
$$
At zero $Q=0$. Multiplication by $c-x^P$ and passage to $z$ force
$C=H z^P\log z$. Thus the quotient is bounded there and $D=0$.
The constant is $BC/c$ by the limit at zero. Subtraction gives
$H\log x=C/c$ throughout the interior, so $H=C=0$. The coordinate
map is nonsingular since one recovers $p=P/d$, $a=(2q+1)/P$,
$S=Lc^{1/p}$ and $b=2B+1$. The same rank check applies after any
selection of free physical coordinates, or any smooth immersion.

Thus the [open-chart theorem](theorems.md) gives the inverse-information
limit for an IID, measurable, consistent feasible fit with vanishing
total likelihood gap under the stated guards. For normalized
$q_h$, the information in the chosen free coordinates is the Gram
matrix of $2D\sqrt q$. A fixed observation change preserves this
matrix by change of variables. These arguments verify local hypotheses
only. For the library theorems retain the sample transformation,
the extended log objective, measurability, consistency, attainment and
reporting arguments. In particular [GenBetaJointRegularGlobal](../../lean/Asymptotics/Families/GenBetaJointRegularGlobal.lean)
and [NSBetaBothGlobal](../../lean/Asymptotics/Families/NSBetaBothGlobal.lean)
give more than a conditional local limit.

**Sharpness.** Keep other physical parameters fixed and move one
endpoint inward by $t$. For its shape $b<2$ the removed probability
is asymptotic to a positive constant times $t^b$, which rules out
even the radial bound. At $b=2$ the pointwise doubled-root derivative
has squared magnitude asymptotic to a positive constant divided by
distance to the edge. It cannot have an integrable squared envelope.
Conversely no threshold at two is needed for a held endpoint.

#### The ordinary fits

| Setting | Open | Globally unbounded | Shape guard |
|---|---:|---:|---|
| Genbeta, moving scale | 4 | 4 | shape2 above two |
| NSBeta, moving maximum only | 2 | 2 | shape2 above two |
| NSBeta, moving minimum only | 2 | 2 | shape1 above two |
| NSBeta, both endpoints moving | 1 | 3 | both above two |
| **Total** | **9** | **11** | |

In these masks a free shape at a moving edge can be chosen below one
somewhere in the unrestricted model. The density then diverges as that
endpoint approaches the corresponding sample extreme from outside.
The other observations stay in the interior for a distinct sample.
For example, the all-free NSBeta maximum likelihood is unbounded even
if the two true shapes exceed two. The local theorem does not repair
this. The nine ordinary open rows hold the moving-edge shapes fixed.

The Lean statements `nsbeta_regular` and `genbeta_regular` are in the research file [BetaPower.lean](lean/BetaPower.lean), outside the library.

### Fixed-shape GED

Fix the truth $(\mu,w,a)$ with kernel width $w>0$. Write $r=(w/w')^a$
for the relative rate of a trial of width $w'$. The truth in this chart is
$(\mu,1)$. The trial log density is

$$
\ell_x(m,r)=-\log(2w\Gamma(1+1/a))+\frac{\log r}{a}
                -r\left|\frac{x-m}{w}\right|^a,\qquad r>0.
$$

* Observe IID draws from this truth on a probability space.
* Take an open set $D\subset\mathbb R^k$ with truth $t\in D$ and a
  measurable chart $f$ defined on $\mathbb R^k$. Require positive rate on
  $D$, $f(t)=(\mu,1)$ and an injective derivative $A=Df(t)$.
  A left inverse $g$ on the chart image of $D$ must be continuous at
  $(\mu,1)$. Differentiability elsewhere is unnecessary.
* The fitted criterion agrees with $\ell_x(f(u))$ for every $x$ and
  $u\in D$. A measurable estimator sequence belongs to $D$ and maximizes
  that criterion there with probability tending to one.

Then the estimator is consistent for $t$, and its root-$n$ error has a
centered normal limit with covariance $(A^\top J A)^{-1}$, where

$$
J=\operatorname{diag}\left(
\left(\frac a w\right)^2\frac{\Gamma((2a-1)/a)}{\Gamma(1/a)},\frac1a
\right).
$$

This is pointwise. The theorem assumes the maximization event and leaves
attainment open. The separate joint consistency result covers all $a>0$.
Shape estimation and the critical and subcritical regimes are outside this
reduction. For shapes above one the existing regular treatment stays in place.

#### Why it works

At equal baseline widths the two-piece chart contains this model via
$T(m,r)=(m,r,r)$. Reading the first two coordinates gives a continuous
left inverse. The log likelihoods agree on the entire fitted domain,
so even a constrained maximizer can be used directly in the pullback
theorem. It need never maximize over unequal rates.

The join score equals the location score. Each half-rate score contributes
$1/(2a)$ minus its side's loss. Their sum is $1/a-| (x-\mu)/w |^a$.
The identities hold even at the chosen version of the join. Thus every
projection of the three-dimensional score along $TA$ equals the projection
of the joint GED score along $A$. Equality of variances and polarization
identify the information. The two reported specializations are immediate
from the coordinate line and the existing change of scale.

| Lean endpoint | Free coordinates | Information |
|---|---|---|
| [location_mle_limit and held_reported_mle_limit](../../lean/Asymptotics/Families/GedCuspLocationLimit.lean) | Location | $J_{11}$ |
| [joint_rate_mle_limit](../../lean/Asymptotics/Families/GedFixedShapeJoint.lean) | Location and rate | $J$ |
| [held_shape_reported_mle_limit](../../lean/Asymptotics/Families/GedFixedShapeReported.lean) | Location and standard deviation $\sigma$ | $\operatorname{diag}(J_{11},a/\sigma^2)$ |

The location case also follows from the two-point bound alone. The research file [GedEfficiency.lean](lean/GedEfficiency.lean) checks it for fixed width and shape $1/2<a\le1$, using the translation bound in [Power.lean](lean/Power.lean) and the library's consistency theorem.

## Log increments

| Argument | Rows | Families | Examples |
|---|---:|---:|---|
| Exponential families and fixed transformations | 47 | 23 | Beta, gamma, Poisson |
| Location and scale | 22 | 8 | Weibull, slash |
| Power edges with fixed endpoints | 70 | 15 | GB2, Burr, beta prime |
| Other smooth tail bounds | 47 | 9 | Transformed gamma, fixed-location Fréchet |
| Student tails | 40 | 5 | Student, skew Student, two-piece Student |
| Joins and skew normal | 34 | 6 | Huber, Laplace, triangular |
| Moving cusps | 40 | 2 | GED, skew GED |
| Other count laws | 18 | 4 | Negative binomial, Yule–Simon |
| **Direct written arguments** | **318** | **72** | **301 interior candidates, 5 interior and bound, 9 bound only, 3 within cell** |
| Marginalization by conditional Jensen | 35 | 9 | NIG, EMG, binned distributions |
| **Combined written coverage** | **353** | **81** | **336 interior candidates, 5 interior and bound, 9 bound only, 3 within cell** |
| Mixed support regimes deferred | 13 | 3 | GEV, GPD, Tukey lambda |
| Moving endpoints | 56 | 7 | Free endpoints of nonstandard beta and Pareto models |

### Why the direct bounds work

Use the parameterizations and tail calculations [above](#calculations). Work on a sufficiently small closed parameter box in the interior, or on a smooth ambient extension at a fitted bound. Smooth parameter changes with bounded derivative preserve the increment test locally. Restricting to held coordinates preserves it as well. A fixed change of data can absorb its Jacobian in the reference measure.

* **Exponential.** Enlarge a compact natural-parameter box slightly. The sum of the unnormalized kernels at the outer vertices absorbs the inner density supremum times $1+\|T\|^2$ for the sufficient statistic $T$. This covers all strictly positive beta shapes. The restriction that both shapes exceed two concerns moving endpoints. Fixed scale or threshold reductions include half-normal, Pareto and power.
* **Location.** On a bounded location and positive scale box, Cauchy and slash have quadratic reciprocal tails and bounded scores. Logistic scores grow at most linearly against exponential tails. On the thin side of Gumbel the largest score grows at most exponentially times a polynomial and the largest density decays double exponentially. On the other side polynomial growth suffices. Taking logs covers Weibull, its inverse and log-logistic.
* **Power.** For the fixed-threshold kernel in section P take $D$ proportional to $y^{c-1}$ near zero and $y^{-1-c}$ at infinity for some $c>0$, and $B=C(1+\log^2 y)$. Bounded beta edges, including Kumaraswamy and generalized beta, use the analogous positive powers at each end and both squared logs. For example $1-y^a$ is uniformly comparable to $1-y$ near one, and $y^a\log y/(1-y^a)$ remains bounded there.
* **Thin.** Use section W with the smallest tail exponent for decay and largest exponent for polynomial or exponential score growth. For generalized gamma at Prentice shape zero, $H(t)=\int_0^1(1-v)e^{vt}dv$ gives $D\le Ce^{-c|z|}$ uniformly for small shapes. The score bound grows at most polynomially times $e^{\epsilon |z|}$ by shrinking the shape interval. Choose $2\epsilon<c$. Away from zero the side with $Qz<0$ has polynomial scores against exponential tails and the other has double exponential decay. Differentiation of the normalizer is justified by the same bounds. Only fixed locations enter for fatigue and Fréchet.
* **Student.** Use $D=C(1+|x|)^{-1-\nu_*}$ and $B=C(1+\log^2(1+|x|))$ for a positive local lower bound $\nu_*$. The skew multiplier in section T is bounded away from zero on its compact argument range. The two-piece version uses bounded positive widths and matching heights at its knot. Reported mean and SD require the existing $\nu>2$ restriction.
* **Join.** For continuous pieces, telescope log increments across the join using the larger of the two slope bounds. Laplace, log double Pareto and Huber admit polynomial score growth against exponential tails. Two-piece normal and skew normal use polynomial growth against a Gaussian bound, by the Mills ratio for skew normal. With fixed triangular endpoints and interior mode the parameter slopes are bounded. A single exceptional observation at the truth is harmless.
* **Cusp.** The derivative supremum over moving knots may be infinite. Freeze the exponent at its truth value $v$ for the knot displacement $d$. For $1/2<v<1$ and $z=x-m\ne0$, the power increment is bounded by $C|d||z|^{v-1}$. Use the mean value theorem when $|d|<|z|/2$, and the bound $C|d|^v$ otherwise. This also handles a change of side with separate bounded coefficients. For $v\ge1$ use a polynomial bound. Vary widths and exponent at the new knot using bounded $t^a|\log t|$ near zero for $a$ bounded away from zero. A stretched exponential dominates the tails. Near the true knot the squared singularity is integrable precisely for $v>1/2$ when the knot moves. The restrictions on fitting the shape still apply.
* **Counts.** Use the uniform gamma-ratio and digamma bounds in section D. Polynomial tails with exponent strictly above one absorb squared logarithms for beta-negative-binomial and Yule–Simon. Negative binomial has exponential decay and at most linear scores. Beta-binomial on each fixed finite design is immediate.

### Marginal families

The joint bounds in [section M](#m-integrating-out-a-latent-variable) apply with these separate majorants. For the uniform–Gaussian convolution (`bhatt`), exponentially modified Gaussian and folded normal use polynomial factors against Gaussian or Gaussian–exponential tails. For NIG use the joint bound with exponential suppression in $y+1/y+x^2/y$, absorbing all polynomial factors. For Poisson–inverse Gaussian keep the conditional Poisson mass in $D$ and sum it first. Skellam uses two Poisson counts and factorial tails. Discrete gamma, normal and Weibull use fixed bins with the continuous bounds above. Fibers can carry counting measure, and values on common null sets can be discarded.

## Dominated scores

Work with a fixed carrier, possibly by restricting the observation type or absorbing a fixed Jacobian into the reference measure. Use specified finite log densities on it, measurable in the observation, normalized and differentiable in the parameter throughout an open domain. One may shrink to a common neighborhood of the truth for the local calculation. Any discarded null set must work simultaneously for every trial. For truth $p$, densities $f_q$ and scores $s_q$ seek, on one closed ball,

$$
 f_q\le M,\quad \|s_q\|\le L,\quad
 \|s_q-s_p\|\le L\|q-p\|,\quad
 \int L^4 f_p\,d\mu<\infty,\quad \int ML^2\,d\mu<\infty.
$$

A convenient stronger test is $\int M(1+L^4)<\infty$. When the first two parameter derivatives of the log density are bounded by $L$, the mean value theorem supplies the radial score bound. Piecewise bounds work by splitting at joins if the score is continuous there. Smooth chart changes with bounded first and second derivatives on a smaller box preserve the bounds. Normalizer derivatives can be taken under the integral using $M(L+L^2)$ for unnormalized kernels with locally positive mass.

These are the hypotheses of `dominatedC1` ([DominatedC1](../../lean/Asymptotics/Chaining/DominatedC1.lean)), whose chaining argument needs $0<d<4$. Centering follows by differentiating normalization under $ML$. The test passes on 309 rows in 79 families, 14 of them checked in Lean (Huber and two-piece normal). It holds on a subregion in 31 rows and fails in 82, where the support or a kink moves. With $d<4$ this leaves 301 open rows.

### Why one envelope works

Put $u=\ell_q-\ell_p$. By the mean value inequality $|u|\le L\|q-p\|$. The population argument uses $E_P e^u=1$ and the Taylor quotient of $e^u-1-u$. The [normalized mean theorem](../../lean/Asymptotics/Chaining/NormalizedShellMean.lean) needs a single integrable bound, supplied here by

$$
 \left(\frac{1+e^u}{2}+\frac12\right)L^2
 \le \frac{2ML^2}{f_p}.
$$

Multiplying by $f_p$ cancels the denominator. Thus normalization gives the quadratic drift without taking a derivative of the score, even at a moving join. The [normalized remainder theorem](../../lean/Asymptotics/Local/C1Remainder.lean) handles the empirical term. For Huber and the two-piece normal $L=B(1+|x|)^2$ and $M=Ce^{-a|x|}$, so the family proofs supply an eighth moment and a degree-four exponential tail integral.

### Envelopes by route

| Route | Rows | Common bound |
|---|---:|---|
| Exponential | 47 | $L=C(1+\|T\|)$ for statistic $T$. A slightly larger natural box absorbs fourth powers at its vertices. This includes all positive beta shapes. |
| Location | 22 | Cauchy and slash have bounded first two log derivatives. For slash expand $(1-e^{-z^2/2})/z^2$ at zero and use the reciprocal-square tail elsewhere. Logistic needs polynomial growth. Gumbel permits polynomial times exponential on its double exponential side and polynomial on the other. Use fixed log transformations for Weibull and its relatives. |
| Fixed power edges | 70 | Take $L=C(1+|\log y|^2)$ with the opposite endpoint log squared on bounded supports. Differentiating the logistic fraction gives a bounded factor times logs. At a fixed upper endpoint factor $1-y^a=(1-y)R_a(y)$ with smooth positive $R$ near one. Small positive margins in the edge and tail exponents absorb every log power. |
| Other thin tails | 47 | See below. |
| Student | 40 | $L=C(1+\log^2(1+|x|))$, $M=C(1+|x|)^{-1-\nu_*}$ for a positive lower df bound. The skew CDF argument and its first two derivatives stay bounded. CDF derivatives in df follow by integrating Student densities times log powers. At a two-piece join the two score limits agree, and either side has bounded second derivatives near the join. |
| Counts | 18 | Finite designs are immediate within cell. Gamma ratios have log derivatives bounded by logs via digamma and bounded second derivatives via trigamma. Negative binomial adds linear growth against an exponential tail. Beta-negative-binomial and Yule–Simon have power tails with exponent strictly above one. |
| Fixed knots | 7 | Four Laplace or double Pareto slices have fixed knot and polynomial log derivatives on log or original data. Three GED slices have fixed mean, so exponent derivatives cost $t^a(1+|\log t|^2)$ near zero with $a>0$. |
| Skew normal | 9 | The inverse Mills ratio grows at most linearly and its derivative at most quadratically by the Riccati identity. Gaussian decay absorbs all polynomial powers. Preserve the zero-slant rank exclusions. |
| Conditional moments | 32 | Eight marginal families below. |
| Binned Weibull | 3 | Use the discrete formula below. |
| Checked joins | 14 | [Shared proof](#why-one-envelope-works). |

**Thin tails.** In [section W](#w-positive-shapes-and-thin-tails), transformed gamma, exponentiated Weibull and PGW acquire at most squared logs near zero and polynomial times squared logs at infinity. In the exponentiated Weibull term, $u/(e^u-1)$ and its log-scale derivative are bounded. Positive Gompertz permits polynomial times $e^{b^*x}$ on a double exponential tail, shifted Gompertz polynomial on an exponential tail. Fixed-location fatigue permits powers of $y,1/y$ and fixed-location Fréchet powers of $1/y$ and logs, absorbed at zero by their thin tails. For Prentice generalized gamma at $Q=0$, differentiate $H(t)=\int_0^1(1-v)e^{vt}dv$ twice. Both derivatives are bounded by $H$. For standardized log data the density bound $Ce^{-c|z|}$ holds on one initial box. Shrink the shape interval until both log derivatives are bounded by a polynomial times $e^{\epsilon|z|}$ with $4\epsilon<c$, allowing for the scale change. Away from zero use exponential and double exponential sides separately.

### Marginalization with a fourth moment

Conditional Jensen for the population gap alone does not give the required supremum of score increments. Here is a stronger sufficient condition. For complete density $k_q$ suppose both log derivatives have norms bounded on the box by $H\ge1$ with $E_p e^{aH}<\infty$ for some $a>0$. Take a parameter-independent observation map and fixed conditional fibers as in the marginal models. Choose $0<b<a/20$, shrink the radius below $b/2$ and put $A(x)=E_p[e^{bH}\mid X=x]$. Then $E_p A^{20}<\infty$ by Jensen.

The complete likelihood ratio $R$ lies between $e^{-bH/2}$ and $e^{bH/2}$. Thus $1/A\le E_p[R\mid X]\le A$ by Cauchy–Schwarz. Both derivatives of this conditional ratio are bounded by $CA$ since $(H+H^2)e^{bH/2}\le Ce^{bH}$. These are simultaneous bounds by dominated differentiation on each fiber with finite $A$. The log derivative has size at most $CA^2$ and its derivative at most $CA^4$. Take $M=f_p A$ and $L=CA^4$. The fourth moment needs only $E_p A^{16}$ and the mixed integral needs $E_p A^9$.

* The uniform-normal mixture (bhatt) uses $1+x^2$ since the latent uniform is bounded. Folded normal uses the same bound before taking absolute value. EMG uses $1+y+(x-y)^2$ for exponential offset $y$.
* For NIG use $1+y+(1+x^2)/y$ from the Gaussian and inverse Gaussian exponents. The common joint density bound in section M absorbs a small exponential of this quantity. PIG needs $1+y+1/y$ only, since the conditional Poisson law is fixed.
* Skellam uses one plus the sum of the two Poisson counts. Binned normal uses one plus the squared latent observation, binned gamma uses $1+y+|\log y|$. Each has a small exponential moment.
* **Separate discrete Weibull argument.** For $k\ge1$, write the log probability as $-ak^b+\log(1-e^{-t})$, $t=a((k+1)^b-k^b)$. Since $t=ab\int_k^{k+1}z^{b-1}dz$, the first two log derivatives of $t$ grow at most as $C(1+\log^2(k+1))$. The first two derivatives of $\log(1-e^{-t})$ in $\log t$ are bounded by their endpoint limits and continuity. Thus polynomial growth suffices against $e^{-a_* k^{b_*}}$. At zero use $1-e^{-a}$. The complete Weibull shape score need not have an exponential moment.

### The sharp moving-knot test

For a moving GED location, write $z=x-m_p$, $v=\nu_p$. Away from the knot the location score is proportional to $\operatorname{sgn}(z)|z|^{v-1}$. If $1<v<2$, taking the directional derivative at the truth forces $L\gtrsim |z|^{v-2}$ near zero. The density there is strictly positive. Hence the required fourth moment forces $4(v-2)>-1$, or **$v>7/4$**, with logarithmic divergence at equality. The same obstruction holds in any smooth two-piece coordinate direction moving the knot to first order, since its second log derivative has a nonzero leading term of this order.

For sufficiency choose $7/4<w<\min(v,2)$ and shrink the box so all exponents exceed $w$. Near zero use $L=C(1+|z|^{w-2})$. If the parameter displacement $h$ satisfies $K\|h\|<|z|/2$ with $K$ bounding knot speed, the whole segment stays away from the knot. The log Hessian there is bounded by $L$, absorbing logs with the exponent margin. Otherwise the singular score terms at both ends have size $O(\|h\|^{w-1})$, which is $O(\|h\||z|^{w-2})$. Smooth terms have ordinary Lipschitz bounds. Stretched exponential tails handle infinity. Delete the single true knot from the observation space for this bound, a common null point for all densities. This removal is valid for a fixed-truth IID statement. When $v\le1$ and the knot sweeps an interval, deleting one null point cannot repair differentiability throughout the trial ball.

The ledger leaves 21 cusp rows partial and 16 low-exponent moving cusp rows blocked. For skew GED the reported mean and the knot can differ. Holding the mean and fixing symmetric skew at one freezes the knot, including on two low-exponent rows. The partial guards are sufficient subregions, with no claim of exhausting exceptional vanishing knot speeds. The seven other blocked kinks are two Laplace, four double Pareto and one triangular mode fit.

### Support and dimension

There are 56 explicit moving-edge rows and three more GEV rows varying shape. A finite log density on a fixed carrier cannot represent those support changes. Ten mixed rows admit subregions. Fixed GEV shape zero gives Gumbel. GPD with positive shape is a fixed-threshold power tail, and fixed zero shape gives exponential. Tukey lambda with fixed zero shape gives logistic. On a compact negative lambda interval, at either tail $|x|\asymp u^\lambda$ for the nearer endpoint probability $u$. To differentiate twice, set $t=-\log u$. The log absolute standardized quantile is $-\lambda t-\log(-\lambda)+O(e^{-ct})$ with the error derivatives through order three bounded by a polynomial times $e^{-ct}$ by the explicit quantile. Its $t$ derivative stays away from zero. Implicit derivatives of $t$ through order two grow polynomially in $t$, as do log density derivatives. The Jacobian gives a uniform density tail $O(|x|^{-1-c'})$ for some $c'>0$. Positive lambda gives moving finite endpoints.

### Score identities

These families use the [single-envelope information identity](envelopes.md#one-bound-for-the-information-identity).

| Family | Density bound | Bound on each of squared score and Hessian norm | Choice of $W$ |
|---|---|---|---|
| Slash | $C(1+x^2)^{-a}$, $a>1/2$ | $B$ | $C(1+2B)(1+x^2)^{-a}$ |
| Skew normal | $Ce^{-cx^2}$, $c>0$ | $B(1+x^{32})$ | $C(1+2B)(1+x^{32})e^{-cx^2}$ |
| Skew Student | $C(1+x^2)^{-a}$ | $B(1+x^2)^b$, $b>0$ | $C(1+2B)(1+x^2)^{-(a-b)}$ |

For skew Student, the [local envelopes](../../lean/Asymptotics/Families/SkewStudentMoments.lean#L30) give $a>1/2$ and allow any $b>0$. Choose $b=(a-1/2)/2$. The common bound then has tail order $|x|^{-2(a-b)}$, integrable since $a-b>1/2$. The same argument works for every positive degree of freedom. The margin can shrink as the degrees of freedom tend to zero. No uniform margin across all truths is needed.

Only the physical domain supplies the measurability lemmas here. In the shared proof each differentiation takes place at an interior point of $K$, so all observation measurability arguments can stay inside $K$. The unrestricted interior fit still requires $\nu>1$. The [held-df theorem](../../lean/Asymptotics/Families/SkewStudentLimit.lean#L139) allows every fixed $\nu>0$.

For skew normal the proof of the mean identity now works at every admissible truth, just as the original did. At zero slant the full score has a null direction. The [held theorem](../../lean/Asymptotics/Families/SkewNormalInteriorLimit.lean#L217) restricts the identity before requiring positive information. It still requires holding location or slant. This gives no unrestricted Gaussian theorem at zero slant.

For Student write $t=1/\nu$. On a neighborhood $f_q\le C(1+x^2)^{-a}$, $\|s_q\|^2\le Bw$ and $\|H_q\|\le Dw$ with $w\ge1$. Then $W=C(1+B+D)w(1+x^2)^{-a}$ works.

| Module | Truth for score identities | Weight | Sufficient tail condition |
|---|---|---|---|
| [StudentRegular](../../lean/Asymptotics/Families/StudentRegular.lean) | $\nu>2$ | $1+x^2$ | $a>3/2$ |
| [StudentHeavy](../../lean/Asymptotics/Families/StudentHeavy.lean) | $\nu>1$ | $1+\lvert x\rvert$ | $a>1$ |
| [StudentSmallDf](../../lean/Asymptotics/Families/StudentSmallDf.lean) | $\nu>0$ | $(1+x^2)^b$ | $b>0$, $a-b>1/2$ |

These domains overlap. The first two use convenient moment bounds. The last one lets the power depend on the truth and works even without a finite first absolute moment. Thus the first two thresholds are unnecessary for the **score identities** in this chart. The reported parameterizations and the permitted competitors still matter for the actual fits. In particular the result does not justify a standard deviation parameterization below the finite variance threshold.

GED uses a polynomial weight against an exponential envelope. The smooth theorem still assumes shape above two.

| Family | Reference construction in `reference_envelope` | Common profile $E$ | Required profile powers |
|---|---|---|---|
| Discrete Weibull | Lower log hazard and minimal local shape | $C(k+2)^N$ | $N,2N$ |
| Shifted Gompertz | Half the true rate, same shape | $C(1+\max(x,0))^2$ | 2, 4 |
| Bhatt | Keep width and location, increase Gaussian scale to four times the local upper bound | $C(1+\lvert x\rvert)^4$ | 4, 8 |

### Two-piece Student at the moving join

The reported model has positive standard deviation, positive skew parameter and $\nu>2$. In natural coordinates write $m$ for the mode, $u_i$ for a side scale and $t=1/\nu$. At fixed $x=m$, varying $m$ gives matching first derivatives but one-sided log density curvatures
$$
 -(1+t)/u_1^2,\qquad -(1+t)/u_2^2.
$$
This follows directly from `sideLog_formula` in [TwoPieceStudentBase](../../lean/Asymptotics/Families/TwoPieceStudentBase.lean). The reported location shifts the mode with unit derivative. Unequal widths therefore violate the score derivative hypothesis of [DominatedScore](../../lean/Asymptotics/Basic/DominatedScore.lean). Even at symmetry, nearby widths can differ. Excluding a single null set for all parameters also fails because the mode traverses an interval. At each fixed truth only one observation needs exclusion.

First derivatives and rank survive. `TwoPieceStudentLocal` proves `naturalSide_join`, `log_deriv`, `local_score_envelopes` for every positive exponent and `gradient_independent`. `TwoPieceStudentMoments` gives `information_posDef` even at symmetry. A coordinate restriction inherits positive information by injectivity.

The population identity still holds, because the score is [radially Lipschitz](envelopes.md#a-score-that-is-only-lipschitz). In the reported chart the density bound is $C(1+x^2)^{-a}$ and the score bound $B(1+x^2)^b$, so $M(L+L^2)$ is integrable for $a-2b>1/2$. Only the single observation at the mode of the truth is discarded. This application is written. The limit theorem for this family in the library uses another argument.

## Selectors for the whole table

### Common proof

1. Work in the local ambient coordinates of the [calculations](#calculations). The [segment calculations](envelopes.md) and [energy test](envelopes.md#strict-differentiability) give strict differentiability and local pairwise Lipschitz control. For smooth and marginal cases use the common gradient envelope, bounding the derivative of the marginal root by the fiber norm of the joint gradient. Subtract the baseline and true derivative. Normalized roots themselves can serve as raw kernels.
2. Use continuous parameter sections on one common full-measure observation set. Use zero extension at moving thin edges and matching values at joins. A fixed positive observation factor cancels from maximization of absolute increments. Derivatives of definable formulas at truth are definable by limits, choosing zero where missing. Choose the lexicographically first maximizer of the absolute remainder increment on each compact translated ball. Its graph is definable including center and radius. Uniform finiteness bounds the number of intervals and points of each strict coordinate superlevel uniformly also in the level, as in [FewLevels](../../lean/Asymptotics/Intrinsic/Selector.lean). Restricting intervals to integer observations preserves the bound. On finite designs the number of observations suffices.
3. Span the baseline, raw derivative directions and fitted tangent in a fixed space. In an orthonormal basis the integrated squared evaluation norm equals the dimension. Choose consistent versions by removing one null set for the finitely many linear dependencies. Keep the raw identities on that common domain. Work in the larger raw chart before smooth reported-coordinate restrictions such as SGED mean and width conversions. This avoids requiring tame formulas for those conversions.
4. At full rank after [guards](identification.md), strict differentiability of the normalized chart gives a local inverse Lipschitz bound and flat secants. On a small open patch the projected map fills a neighborhood by the strict inverse theorem. Apply [cancellation](envelopes.md#projection-without-expanding-coefficients). Ambient bounds restrict to constraints even when filling fails. For a larger trial set one must separately exclude distant branches approaching in Hellinger distance or cover them too.

### Additional selectors

**Elementary and finite.** The 287 L, P, B, J, W and Q rows use powers, removable limits and unique monotone inverses in the exponential field. For E use the [statistics table](#e-natural-exponential-charts) after removing fixed carriers. In single-coordinate CMP use either $k$ or $\log(k!)$ as the sole statistic. The latter is nondecreasing on nonnegative integers. Pull the interval bound back through it, including the tie at zero and one. With fixed size, negative binomial similarly leaves only $k$. Fixed binomial, CMB and beta-binomial designs use finite cells. Ordinary Student roots (lst, std, ht) admit the power kernel with gamma ratio removed. Folded normal uses a finite sum and discrete Weibull uses adjacent survival differences, treating the zero bin separately.

**Skew Student.** On a small compact box with $\nu>0$ the absolute CDF argument is bounded by $|\alpha|\sqrt{\nu+1}$ over the entire observation line. On compact rectangles with $d>0$,
$$
 T_d(t)=\tfrac12+t\,c(d)\int_0^1(1+t^2v^2/d)^{-(d+1)/2}\,dv
$$
is jointly real analytic. The normalizing gamma ratio is analytic there. Locally the integrand has a common complex neighborhood by compactness in $v$ and positivity of the real base. Restrict to a slightly larger compact rectangle and rescale. The real field with restricted analytic functions and exponential thus suffices even for free degrees of freedom.

**Pfaffian cases.** Use Speissegger, *The Pfaffian closure of an o-minimal structure* (1999), over the real exponential field. A Gaussian CDF is a primitive of the definable Gaussian density. This covers sn, Gaussian bin differences in dnorm, Gaussian CDF differences for uniform smoothing in bhatt and an exponential times a shifted Gaussian CDF by completing the square in emg. Fixed-shape dgamma uses two values of a single primitive of $t^{a-1}e^{-t}/\Gamma(a)$ on $t>0$, with zero value at zero. For nig let $Y=K_1(t)>0$ on $t>0$. The modified Bessel equation gives
$$
 u=Y'/Y,\qquad u'=1+t^{-2}-u/t-u^2,\qquad Y'=uY.
$$
Adjoin $1/t$, then $u$, then $Y$ as a triangular Pfaffian chain. The NIG argument $\alpha\sqrt{\delta^2+(x-\mu)^2}$ stays positive. This uses fixed order only.

### The remaining nineteen

| Family and masks | Rows | Why retain the envelope |
|---|---:|---|
| CMP joint | 1 | Two statistics vary |
| Discrete gamma with free shape | 2 | A fixed primitive no longer suffices |
| Negative binomial with free size | 2 | Gamma ratios at unbounded counts |
| Beta-negative-binomial | 7 | Gamma ratios and separate label symmetries |
| Yule–Simon | 1 | Gamma ratios |
| Poisson–inverse Gaussian | 3 | Count-dependent Bessel order |
| Skellam | 3 | Count-dependent Bessel order |

Short selectors might still exist. Ten rows are scalar, leaving nine multidimensional. All nineteen have the same alternative. For a continuously differentiable root with gradient dominated by an $L^2$ envelope put
$$
 B_R(x)=\sup_{\|h\|\le R}\|\nabla w_h(x)-\nabla w_0(x)\|.
$$
Dominated convergence gives $\|B_R\|_2=o(1)$. The mean value inequality for the remainder gives a global envelope $R B_R$ and cell width $\delta B_R$ for centers in the ball. Double the width using a cell representative for external centers. The E, D and M estimates give domination. The [shared Lean theorem](envelopes.md#8-what-lean-checks) now takes raw oscillation. In fact the smooth route only needs one fixed square-integrable Lipschitz envelope and pointwise differentiability at the truth. The 19 family-specific estimates are still written arguments.

## Complexity of the count models

The first 403 rows have VC-subgraph roots by definability, with an extra positive multiplier for a normalizer. A finite design is immediate. For the other nineteen the following proofs bound the [alternations](envelopes.md#comparisons-and-vc-dimension) directly.

1. **CMP (1) and consecutive ratios (10).** For CMP the first difference of the pairwise log mass ratio is affine in $\log(k+1)$. For negative binomial, beta-negative-binomial and Yule–Simon compare consecutive mass ratios from [rank](identification.md) and D. They are respectively $(k+r)(1-p)/(k+1)$, $(k+r)(k+b)/((k+1)(k+a+b+r))$ and $k/(k+1+\rho)$ starting at one for Yule–Simon. Clearing positive denominators gives a polynomial of bounded degree, possibly identically zero. Hence finitely many monotone runs uniformly for the log ratio, bounding strict alternations.
2. **Discrete gamma (2).** Each strict bin comparison supplies an interior point of the same sign. The continuous log ratio is $A+B\log x+Cx$, with at most two roots unless identical.
3. **Poisson–inverse Gaussian (3).** The difference of mixing densities has at most two sign changes since the log ratio is $A+B/y+Cy$. Multiply the difference by $e^{-y}$ and take moments $m_k$. The mass differences are $m_k/k!$. For a sign change at $c>0$, multiplication by $y-c$ removes one change and gives moments $m_{k+1}-cm_k$. If $m_k$ has an alternating subsequence of length $s$, then so does $m_k/c^k$, and its first differences have one of length at least $s-1$ by telescoping between successive indices. The differences have the signs of the new moments. Induct from a constant-sign integrand. All moments exist by the mixing tails. Thus at most three strict alternating terms occur.
4. **Skellam (3).** Remove common positive and negative Poisson components using the smaller rate on each side. The remaining signed difference is either a distribution minus a point mass at zero (up to sign), or a positive-side Poisson minus a reflected Poisson. It has at most two sign changes. Restoring each common component cannot increase them. For convolution with a Bernoulli on $\{0,1\}$, each strict output sign has a witness of that sign at the same or previous index. Along alternating output indices the witnesses are ordered and cannot coincide. The reflected argument is identical. Iterate for binomials and pass to Poisson by pointwise convergence of the convolutions (binomial masses converge in total variation). Any finite strict alternation persists in sufficiently close approximations. Hence at most three alternating terms occur.

These count proofs address VC only. They make no claim about definability of special functions at unbounded orders.

**Two-piece normal.** In four strictly alternating comparisons there must be a join between the first and last observation, including the last and excluding the first. Otherwise each candidate uses one Gaussian piece throughout, and log-quadratic pairs alternate at most three times. Three disjoint ordered blocks of four would need three joins, and a pair has at most two. Thus the alternating length is at most 11. The research file [TwoPiece.lean](lean/TwoPiece.lean) checks this and the reported-coordinate limit.
