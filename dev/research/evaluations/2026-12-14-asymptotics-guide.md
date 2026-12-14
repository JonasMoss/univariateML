# Pointwise likelihood limits for the last five rows

14 December 2026 · [Coverage map](../asymptotics-coverage/README.md) ·
[CSV](../asymptotics-coverage/coverage.csv)

The common question is whether the best fit **selects the true
boundary family exactly** as the sample grows. All five fits are
consistent in the closure. Their probabilities of exact selection
differ even in the limit.

| All coefficients free | True law | Limiting probability of selecting that face | What determines the decision |
|---|---|---:|---|
| [Huber](2026-12-14-huber-normal.md) | Normal | 0 | Exceedances beyond a growing cutoff |
| [Huber](2026-12-14-huber-laplace.md) | Laplace | 0 | Observations in a shrinking interval around the median |
| [Skew-t](2026-12-14-st-global.md) | Skew-normal, including normal | $1/2$ | Inward score at the fitted skew-normal |
| [Transformed gamma](2026-12-14-trgamma-edges.md) | Power | $\approx 0.9630$ | Spacings below the sample maximum on the log scale |
| [Inverse transformed gamma](2026-12-14-trgamma-edges.md) | Pareto | $\approx 0.9630$ | Spacings above the sample minimum on the log scale |

These are written results for global mathematical maximizers with
iid observations. The last two numbers estimate a common probability
given by an exact expectation. No new Lean verification or guarantee
about numerical stopping rules is claimed.

## What the estimators do

**Huber.** The [common global proof](2026-12-14-huber-global.md)
uses different scale coordinates at the two ends. At normal truth
the cutoff $\hat\epsilon$ grows like $\sqrt{2\log n}$, but to find
its fluctuations one must center at the positive solution $b$ of
$n\phi(b)=b^5$. Then $b(\hat\epsilon-b)$ converges to the maximizing
time of a Gaussian process with drift $-6e^{-t}$. The proof also
gives the smaller differences from the fitted normal location and SD.

At Laplace truth $n^{1/3}\hat\epsilon^2$ converges to the maximizer
of a different Gaussian process, with drift $-u^3/40$. The reported
scale $\hat\sigma$ and $\hat\epsilon$ both shrink at rate $n^{-1/6}$.
Their ratio estimates the Laplace scale at the usual root-$n$ rate.
In both problems the limiting gain over the best boundary fit is
strictly positive almost surely, independent of the leading location
and regular scale errors. It can be extremely small.

**Skew-t.** At nonzero slant there is an ordinary Gaussian projection
in inverse degrees of freedom and the other three parameters. At
[normal truth](2026-12-14-st-normal.md), fitting location and scale
absorbs the first two orders of slant. The slant then fluctuates at
order $n^{-1/6}$ with a signed cube-root Gaussian limit. Independently
at first order, $\sqrt n/\hat\nu$ has a positive-part Gaussian limit.
With probability tending to one, positive sample excess kurtosis
selects finite degrees of freedom and negative excess selects the
skew-normal. The proof gives a skewness correction to this rule.
At every finite true slant, twice the gain over the fitted skew-normal
has equal limiting weights at zero and on $\chi^2_1$.

**Transformed gamma.** Reflecting one log sample reduces both fits to
the same problem. The sharp endpoint and the finite fitted scale both
have errors of order $1/n$. The shape product $kp$ has an independent
root-$n$ Gaussian fluctuation. Conditional on a finite fit, $p$ grows
at order $n$ and $k$ shrinks at order $1/n$. The width comparison
matches the [generalized beta Poisson process](2026-12-13-genbeta-guide.md#probability-of-choosing-the-smaller-support-law)
exactly. The earlier conditional simulation gives 0.962985 with
Monte Carlo standard error 0.000109 for sharp selection.

## Numerical checks

Run these scripts from the repository root with Python 3, NumPy
and SciPy. All use seed 20261214.

```sh
export OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1
nice -n 10 python3 dev/research/evaluations/2026-12-14-huber-check.py
nice -n 10 python3 dev/research/evaluations/2026-12-14-st-check.py
nice -n 10 python3 dev/research/evaluations/2026-12-14-trgamma-check.py
```

### Huber

The [check](2026-12-14-huber-check.py) holds location and regular
scale at truth. For the normal trial use $\epsilon=b$ and for the
Laplace trial use $\epsilon^2=2n^{-1/3}$. Only affected observations
are needed. Draw their count from its binomial law and generate their
conditional absolute values by inverse CDF. This allows large sample
sizes without approximating the tail count by a Poisson variable.
The gain formulas agree with direct normalized Huber log densities
to within $1.4\times10^{-12}$ on the small test samples.

| Truth | $n$ | Mean by integration | Mean in 2,048 draws | Variance by integration | Sample variance |
|---|---:|---:|---:|---:|---:|
| Normal | 1,024 | −1.757 | −1.744 | 2.145 | 2.285 |
| Normal | 65,536 | −2.853 | −2.837 | 4.143 | 4.042 |
| Normal | $10^{12}$ | −4.689 | −4.745 | 8.352 | 8.433 |
| Normal | Limit | −6 | | 12 | |
| Laplace | 1,024 | −0.170 | −0.164 | 0.347 | 0.337 |
| Laplace | 16,384 | −0.187 | −0.206 | 0.378 | 0.389 |
| Laplace | 65,536 | −0.192 | −0.198 | 0.386 | 0.390 |
| Laplace | Limit | −0.2 | | 0.4 | |

The slow approach to the normal limit matters even at $10^{12}$.
There is also a numerical trap in simulating the limiting maximum.
Among 16,384 Gaussian paths per law the grid $-3\le t\le30$ found
positive gains on 96.84% of normal paths. The grid
$-12\le\log u\le3$ did so on 96.65% of Laplace paths. Extending to
$t=120$ and $\log u=-48$ respectively revealed a positive gain on
every simulated path. The extended median gains were 0.05406 and
0.03291, changing by less than 0.0001 when retaining alternate points.
These finite grids illustrate the sensitivity to search range. The
proofs establish positivity on the full domains.

### Skew-t

The [check](2026-12-14-st-check.py) compares actual log gains with
their quadratic approximations on 128 paired draws. The trial uses
$(m,v,\delta^3,t)=(0.3,-0.2,1,0.4)/\sqrt n$ at symmetry and increments
$(\xi,\log\omega,\alpha,t)$ by $(0.3,-0.2,0.6,0.4)/\sqrt n$ at
slant two, always with $t=1/\nu$. Compare the efficient score at
truth with the inward score at a numerical skew-normal root.

| True slant | $n$ | Median absolute log gain error | Positive inward scores | Score signs differing |
|---:|---:|---:|---:|---:|
| 0 | 1,024 | 0.09171 | 60 | 6 |
| 0 | 16,384 | 0.05522 | 60 | 3 |
| 2 | 1,024 | 0.04023 | 61 | 5 |
| 2 | 16,384 | 0.00933 | 65 | 2 |

At symmetry the empirical kurtosis sign disagreed with the restricted
score on 7 and 3 draws respectively. Including the correction gave
2 and 3 disagreements. The numerical roots passed local score and
curvature checks. Global optimality was not tested in this simulation.

### Transformed gamma

The [paired check](2026-12-14-trgamma-check.py) compares finite and
limiting likelihoods on the same exponential spacings. Out of 4,096
paths the grid decisions differed on 22, 11 and 4 for $n=1{,}024$,
$16{,}384$ and $65{,}536$ respectively. The [full results](2026-12-14-trgamma-edges.md#boundary-probability-and-numerical-checks)
include the rate correction and checks against both original densities.

## Scope of completion

All 1,049 rows across 88 base families now have evidence in the
pointwise inventory. Of these, 145 have a Lean local label and 34
a written local label. The [breakdown by family](../asymptotics-coverage/README.md#what-remains-after-every-row-has-evidence)
identifies where to review global selection next. The inventory also
counts incompatibility and nonexistence verdicts. It excludes generic
modifier operators and does not claim exhaustive coverage of every
possible path to a limiting law.
