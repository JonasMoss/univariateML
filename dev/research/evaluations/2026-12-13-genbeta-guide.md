# Generalized beta with known upper endpoint

2026-12-13 · [Coverage map](../asymptotics-coverage/README.md) ·
[Generalized beta dossier](../../../univariateML-cpp/include/cppunivariate/distributions/genbeta/README.md)

There is a random exponent in this family. Suppose $X$ follows the
power law $P(X\le x)=(x/b)^{\lambda_0}$ below a known endpoint $b$.
In generalized beta notation $X=bV^{1/a}$ with $V\sim\mathrm{Beta}(p,q)$,
so every $q=1$, $pa=\lambda_0$ represents this truth. Hold $q=1$ and
only the product can be estimated. **Free all three shapes** and the
global fit chooses a finite power off that curve with probability
tending to one. Jointly,
$$
 \left(\frac{\log\hat a}{\log n},\
       \frac{\log\hat p}{\log n},\
       \frac{\log|\hat q-1|}{\log n}\right)
 \ \Rightarrow\ (U,-U,(U-1)/2),\qquad U\sim\mathrm{Uniform}(0,1).
$$
The product still has the ordinary root-$n$ exponential rate limit.
In particular, a sample with $\hat a$ of order roughly $n^{0.2}$ and
one with $\hat a$ of order roughly $n^{0.8}$ can come from the very
same law. More precisely, any fixed subinterval of $(0,1)$ captures
the log exponent with limiting probability equal to its length.

## Which result applies?

Use $Y=\log(b/X)$ and $\lambda=pa$. The dossier names $p,q,a,b$
as `shape1`, `shape2`, `shape3` and `scale`. All rows below hold
$b$ fixed. Gamma and exponential parameters are rates.

| Truth on the $Y$ scale | Shapes fitted | Global result |
|---|---|---|
| Regular finite generalized beta | $p,q,a$ or $p,a$ or $q,a$ | [Root-$n$ Gaussian](2026-12-13-genbeta-global.md#regular-interiors) with inverse free-coordinate information |
| Gamma, $q_0\ne1$ | $p,q,a$ or $p,a$ | [Gamma face](2026-12-13-genbeta-gamma.md) wins half the time asymptotically. On finite selection $a$ shrinks at $n^{-1/4}$ |
| Exponential | $p,a$ with $q=1$ held | [Every factorization](2026-12-13-genbeta-gamma.md#when-the-held-upper-shape-is-one) of $pa=1/\bar Y$ maximizes |
| Exponential | $p,q,a$ | [Random exponent](2026-12-13-genbeta-ridge.md) and Gumbel log gain |
| Exponential | $q,a$ with $p$ held | Regular finite point at $q=1$, $a=\lambda_0/p$ |
| Exponential | $p,a$ with $q\ne1$ held | [Poisson limit](2026-12-13-genbeta-held.md). For $q>1$ the ordinary fit wins asymptotically. For $q<1$ either branch can win |
| $c_0+\mathrm{Exp}(\lambda_0)$, $c_0>0$ | $p,q,a$ | [Power law with a smaller endpoint](2026-12-13-genbeta-power.md) or finite fit, decided by Poisson spacings |

The [global argument](2026-12-13-genbeta-global.md) proves consistency
against all competing fits and almost sure uniqueness of the maximizing
law for $n\ge4$ under continuous sampling with a density. At $q=1$ the
law can be unique while its representation is not. With a **free**
endpoint and all shapes free, the [unbounded likelihood](2026-11-25-genbeta-limits-math-report.md)
prevents using this analysis.

This closes four previously open rows in the written inventory. The two
gamma rows distinguish free and held $q$, with different treatments of
the intersection at one. The other rows cover that intersection with
all shapes free and a power law with a smaller endpoint. The fixed
$q\ne1$ exponential case is additional. As of 15 December, the
[three regular interiors](../asymptotics-coverage/pointwise-tools.md#regular-coordinate-fits)
have global Lean proofs. The [gamma face in Lean](../asymptotics-coverage/written.md#generalized-beta-at-gamma-truth)
covers both masks for $q_0\ne1$ and the product at held $q=1$. The [smaller-endpoint law](../asymptotics-coverage/written.md#smaller-endpoint)
also has a global Lean proof, including both branches and the conditional finite shapes.
The [joint law at the free ridge](../asymptotics-coverage/marks.md) also has a Lean proof.

## Three different selection mechanisms

**Gamma.** The first-order change in power is absorbed into the rate
$r=pa+(q-1)a/2$. The remaining coordinate $a^2$ has a one-sided
Gaussian limit on the root-$n$ scale. Let $\tilde q$ be the fitted
gamma shape, or the held shape, and use the empirical squared coefficient
of variation $C_n^2$ of $Y$ with divisor $n$. The finite fit wins
precisely when
$$
             (\tilde q-1)(C_n^2-1/\tilde q)>0
$$
on events of probability tending to one. This reverses the dispersion
comparison when the shape crosses one.

**Exponential with three shapes free.** Let $D_n$ be the **log**
likelihood gain over the best exponential. Then
$$
 D_n-\log\!\left(\frac{\kappa\log n}{\pi}\right)
 \Rightarrow G,\qquad
 \kappa^2=\frac{\zeta(2)}{\zeta(3)}-\frac54,\qquad
 P(G\le x)=\exp(-e^{-x}).
$$
The Gumbel variable, log exponent $U$, sign of $\hat q-1$ and limiting
Gaussian fluctuation of the product are independent. The sign is fair.
The [likelihood proof](2026-12-13-genbeta-ridge.md) reduces estimation
to maximizing a squared score over log powers. A [stationary Gaussian
process](2026-12-13-genbeta-scan.md) describes the center of that search.
The [large-power bound](2026-12-13-genbeta-sparse.md) excludes the region
where only a few observations determine the shape score.

**Power law ending below $b$.** At $x_0=be^{-c_0}<b$, shifting the
endpoint to the sample maximum competes with retaining full support and
fitting an abrupt transition. Conditional on a finite win, $a$ and
$\log q$ grow on the $n$ scale and $p$ shrinks on the $1/n$ scale.
The transition location is estimated at rate $n$ on both branches.
The limiting probability of choosing the smaller-support model depends
on neither the shift nor the rate. The [exact expression and bounds](2026-12-13-genbeta-power.md#5-how-often-is-the-fit-a-boundary-law)
use the first Poisson gap, a branching process and a Laplace transform.

## Reproducible checks

Run from the repository root with Python, NumPy, SciPy and mpmath.
All scripts use one thread. The first two use seed 20261213 and the
probability calculation uses 20261214.

```sh
nice -n 10 python3 dev/research/evaluations/2026-12-13-genbeta-check.py
nice -n 10 python3 dev/research/evaluations/2026-12-13-genbeta-scan-check.py
nice -n 10 python3 dev/research/evaluations/2026-12-13-genbeta-probability.py
```

### Likelihood contrasts

The [paired check](2026-12-13-genbeta-check.py) uses 2,048 draws
per experiment. The gamma checks use unit rate and a specified local
direction $(0.3,-0.2,1)$ in $(r,q,a^2)$ after root-$n$ scaling.
The sign comparison uses the fitted gamma decision and the limiting
efficient score evaluated on that sample. The shifted exponential uses
unit rate and shift, comparing gains on 33 widths from 1.6 to 16
against a common sequence of 1,024 marks. The finite calculation
drops exponentially small terms, with high-precision spot checks.

| Diagnostic | $n=1{,}024$ | $n=16{,}384$ |
|---|---:|---:|
| Gamma $q=0.5$ median absolute log gain error | 0.000280 | 0.000068 |
| Gamma $q=2$ median absolute log gain error | 0.005572 | 0.001390 |
| Gamma $q=0.5$ sign disagreements | 38 | 8 |
| Gamma $q=2$ sign disagreements | 24 | 9 |
| Shifted exponential median absolute peak error on the grid | 0.007160 | 0.001724 |
| Shifted exponential selection disagreements on the grid | 12 | 0 |

The coarse and fine grids both gave 67 positive limiting gains.
A fixed grid can miss other gains. The next checks distinguish the
score process and the boundary probability from a global numerical fit.

### The slow approach to the Gumbel law

The [scan check](2026-12-13-genbeta-scan-check.py) compares the maximum
squared score divided by two, centered by $\log(L\kappa/\pi)$, with
the Gumbel law. Here $L$ is log sample size for the empirical process
and interval length for the stationary process. The location is divided
by $L$. Mesh spacing is at most $1/8$.

| Process | Draws | CDF at zero | Median | Mean location | Positive sign |
|---|---:|---:|---:|---:|---:|
| Empirical, $n=1{,}024$ | 2,048 | 0.0000 | 0.8621 | 0.5940 | 0.5356 |
| Empirical, $n=65{,}536$ | 512 | 0.0352 | 0.7002 | 0.5562 | 0.5273 |
| Stationary, $L=64$ | 8,192 | 0.3237 | 0.4396 | 0.4938 | 0.5024 |
| Stationary, $L=1{,}024$ | 4,096 | 0.3774 | 0.3312 | 0.5053 | 0.5076 |
| Stationary, $L=16{,}384$ | 1,024 | 0.3682 | 0.3881 | 0.5040 | 0.4785 |
| Limit | | 0.3679 | 0.3665 | 0.5000 | 0.5000 |

The empirical rows use raw scores on the full log interval $[0,L]$.
The proof's trimmed interval is empty at these sizes. The script also
projects out the rate and corrects the variance. Even with that change,
at $n=65{,}536$ the empirical CDF at zero is only 0.0371.
For the longest stationary path the 95th percentile of the decrease
in height when doubling mesh spacing was 0.0191. These results caution
against using the limiting Gumbel law as a finite-sample calibration.

### Probability of choosing the smaller-support law

The [conditional simulation](2026-12-13-genbeta-probability.py)
estimates $p_H$ in (8) of the power proof as **0.9630**. It integrates
out the first gap and uses 196,608 independent Poisson samples.
The midpoint estimate is 0.962985 with Monte Carlo standard error
0.000109. The lower and upper estimators averaged 0.962959 and
0.963011. Their expectations bracket the target in exact arithmetic.
The estimated width 0.000052 measures numerical approximation, and
sampling uncertainty remains. The calculations use floating point.

Here are details for reproducing and interpreting the bounds.
With $K=e^{1-\gamma}$ and $R(t)$ as in the power proof, minimize
$t\log R(t)-t\log(t/K-1)$ for $t>K$ and apply
$x\mapsto\exp(-\max(0,x))$ to obtain the conditional finite-win
probability. Use twice the centered single-trial probability at
$t=3$ as a control variate, with exact mean from (9). The coefficient
was chosen in a separate pilot.

* Simulate the point process through 3,200, interpolating each mark's
  exponential contribution on 768 cells in $\log(1+x)$. Convexity
  and the second derivative bound yield upper and lower approximations.
  Through $T=128$, omitting later marks changes the mean by at most
  $T^2e^{-3200/T}$, by the Poisson tail integral and the Lipschitz
  bounds for the log on $[1,\infty)$ and the final map.
* Use 800 geometric cells in $t-K$ starting at $10^{-4}$ and add
  $t=3$. The first term $t\log R(t)$ is increasing and convex by
  the perspective of log-sum-exp. Extend a preceding secant to
  obtain a lower bound, also using monotonicity. Bound the second
  term below by its chord minus the positive second derivative bound
  times squared mesh width divided by eight. The omitted small
  interval costs at most $(10^{-4}/K)^K$ since $R\ge1$.
* For $t\ge T$ use intervals $[s,\rho s]$ starting at $T$ with
  ratio $\rho=1.02$. A finite win there requires
  $S(s)<\rho s/K$ for the sum in (1) of the power proof.
  Markov's inequality on $e^{-vS(s)}$ for $v=0.8$ bounds its
  probability by $\exp[-v-s(\mathrm{Ein}(v)-\rho v/K)]$, where
  $\mathrm{Ein}(v)=\int_0^v(1-e^{-u})\,du/u$ by the Poisson
  Laplace functional. Sum geometrically using $\rho^j\ge1+j(\rho-1)$.
  The resulting bound is below $10^{-7}$.

These checks concern mathematical likelihoods and limiting processes.
They do not certify boundary decisions by the numerical fitter.
