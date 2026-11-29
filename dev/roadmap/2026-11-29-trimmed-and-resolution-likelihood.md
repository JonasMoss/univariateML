# Trimmed and resolution likelihood as "ML that always exists"

**Status:** parked (recorded 2026-11-29). Exploratory side discussion, outside this repository's scope (we
certify ordinary ML and its escapes); kept because it bears on
[estimation beyond ML](2026-11-01-estimation-beyond-ml.md).

The goal behind it: one ML-like estimator that exists for every finite-dimensional model, ideally with
efficiency where ordinary ML has it. Two candidates were checked: the top-$k$ trimmed likelihood (an
LLM-generated brief proposed an "MLE existence index" $k^*(\mathcal P)$) and the rounded-data likelihood, here
called the *resolution likelihood*. Neither is the answer. Scripts, raw results and printed summaries are in
[the data directory](../research/evaluations/2026-11-29-ml-surrogates-data/).

## Top-$k$ trimmed likelihood

$$\ell^{(k)}(\theta) = \sum_i \log f_\theta(x_i) - \sum_{j \le k} \bigl[\log f_\theta(x)\bigr]_{(n+1-j)},$$

the log likelihood with the $k$ largest terms removed. $k^*(\mathcal P)$ is the smallest $k$ that makes
$\sup_\theta \ell^{(k)} < \infty$ almost surely.

- **Prior art.** Normal mixtures: Seo & Kim (2012, CSDA, "Root selection in normal mixture models") and Kim & Seo
  (2014, JMVA). For threshold families $k = 1$ is Smith's (1985) estimator (fix the threshold at $x_{(1)}$, drop
  that point). Neykov–Müller TLE does the opposite: it keeps the best-fitting points.
- **The spike limit still wins.** A regular fit has to delete its best-fitting point; a component collapsing on
  $x_i$ deletes $x_i$ itself, the point that fits worst. In a 2-component normal mixture the degenerate limit
  ($w \to 0$) is the 1-component fit of $x_{-i}$. Against a 1-component fit that bonus is of order $\log n$,
  but a regular 2-component fit also overfits and recovers part of it. On $N(0,1)$ data the degenerate limit
  beat the best regular fit ($\sigma_j \ge 0.02$, 8 starts) in 7/10 samples at $n = 50$ (median gap 1.2 nats)
  and in 9/10 at $n = 200$ (median gap 2.5 nats; $\log n = 5.3$)
  ([check.py](../research/evaluations/2026-11-29-ml-surrogates-data/check.py),
  [output](../research/evaluations/2026-11-29-ml-surrogates-data/check.txt)). So the supremum is finite, but it
  is usually attained at an escape, an implicit preference for the smaller model. Escapes as such are acceptable (they
  are part of this repository's outcome set); the point is that trimming does not remove them.
- **$k^*$ is not small or bounded.** $(K-1)d$ for a $d$-dimensional $K$-component normal mixture, $p$ per
  component for mixtures of regressions. A one-parameter lattice family
  $f_h(x) \propto \varphi(x)\,\lvert\sin(\pi x/h)\rvert^{-1/2}$ has $k^* = \infty$: Dirichlet simultaneous
  approximation finds $h$ that puts arbitrarily many observations near lattice points.
- **No invariance.** The ranking of the terms changes under a data transform (the Jacobian changes it), so the
  estimator depends on the scale the data are recorded on. MPS is invariant under monotone transforms.

### 3-parameter Weibull, $k = 1$ against MPS and ML

True location 0, scale 1, 100 replicates per cell, $n \in \{50, 200\}$
([script](../research/evaluations/2026-11-29-ml-surrogates-data/weibull3.py),
[summary](../research/evaluations/2026-11-29-ml-surrogates-data/weibull3-summary.txt)). The global ML
supremum is $+\infty$ on every sample, so "ML" is the local maximum restricted to $c \ge 1$.

- $c < 1$ (0.5, 0.8): the trimmed fit sits on the boundary location $= x_{(1)}$ in 95–100% of samples, so it
  is Smith's estimator. Median $\hat c$ is 0.52 / 0.50 for $c = 0.5$ ($n = 50$ / 200), and MPS gives
  0.46 / 0.48.
- $c > 1$ (1.5, 3): the trimmed fit never hits the boundary and agrees with local ML to within 0.02 in median
  $\hat c$. MPS is comparable (median $\hat c$ 1.49 / 1.49 for $c = 1.5$; 2.89 / 3.06 for $c = 3$).

So, for threshold families, $k = 1$ is a tidy way of choosing between Smith and local ML. It is not new, and
it does not extend to mixtures without escapes.

## MPS

The objective $\sum \log\bigl(F(x_{(i+1)}) - F(x_{(i)})\bigr) \le 0$ is bounded for every continuous
univariate family, which is the cleanest existence story available. But it does not generalise well. It has
no canonical form for multivariate data, regression or dependent data, and ties set it to $-\infty$. Details
are in [the beyond-ML note](2026-11-01-estimation-beyond-ml.md#maximum-product-of-spacings-mps).

## Resolution likelihood

Each observation stands for the cell $C(x_i)$ of values that round to it:

$$\ell_\delta(\theta) = \sum_i \log P_\theta\{X \in C(x_i)\}
= \sum_{\text{cells } c} n_c \log\bigl(F_\theta(c^+) - F_\theta(c^-)\bigr).$$

Literature names: grouped-data, interval-censored, coarse-data or rounded-data likelihood; Cheng & Iles
(1987) "corrected likelihood"; Lindsey's "exact likelihood". Under deterministic rounding to a known grid it is
the exact likelihood of what was recorded: rounding is coarsening at random (Heitjan & Rubin 1991). It is
bounded above by 0, so a maximum (possibly at an escape) always exists.

When $f_\theta$ is smooth on the cell scale, $\log P_\theta\{X \in C\} = \log f_\theta(x) + \log\lvert C\rvert
+ O(\lvert C\rvert^2)$, so it equals ordinary ML plus a constant that does not depend on $\theta$. It differs only
where $f_\theta$ varies within a cell, i.e. at spikes. A component that collapses onto one cell holding one
observation gains about

$$-\log n - 1 - \log\bigl(f(x)\,\lvert C\rvert\bigr),$$

so the spike beats the smooth fit iff $\lvert C\rvert < 1/(e\,n\,f(x))$, about a third of the typical gap
between observations.

### Float storage as the grid

A format with $p$ significand bits has cells $[y - (y - y^-)/2,\ y + (y^+ - y)/2]$. Their relative width
$\lvert C\rvert/\lvert y\rvert$ lies in $[2^{-p}, 2^{1-p}]$. Cells are constant within a binade, constant in
the subnormals, and the top cell is censored (saturation or overflow). Scaling by $2^k$ maps cells onto cells;
translation does not
([formats.py](../research/evaluations/2026-11-29-ml-surrogates-data/formats.py),
[output](../research/evaluations/2026-11-29-ml-surrogates-data/formats.txt)). "Spike gain" is the formula above
at $x \approx 1$, for $N(0,1)$ data with $n = 200$; positive means the spike wins.

| format | $p$ | cell at 1 | smallest cell | spike gain at 1 | distinct values among 200 $N(0,1)$ draws |
|---|---|---|---|---|---|
| FP4 E2M1 | 2 | 0.5 | 0.5 | −4.2 | 11 |
| FP6 E3M2 | 3 | 0.25 | 0.0625 | −3.5 | 36 |
| FP8 E5M2 | 3 | 0.25 | $1.5\times10^{-5}$ | −3.5 | 53 |
| FP8 E4M3 | 4 | 0.125 | 0.002 | −2.8 | 84 |
| BF16 | 8 | 0.0078 | $9\times10^{-41}$ | −0.03 | 183 |
| FP16 | 11 | 0.00098 | $6\times10^{-8}$ | +2.1 | 198 |
| FP32 | 24 | $1.2\times10^{-7}$ | $1.4\times10^{-45}$ | +11.1 | 200 |
| FP64 | 53 | $2.2\times10^{-16}$ | $4.9\times10^{-324}$ | +31.2 | 200 |

FP4 E2M1 has 15 values, $\{0, \pm0.5, \pm1, \pm1.5, \pm2, \pm3, \pm4, \pm6\}$, with positive cells $[0.25,
0.75)$, $[0.75, 1.25)$, $[1.25, 1.75)$, $[1.75, 2.5)$, $[2.5, 3.5)$, $[3.5, 5)$, $[5, \infty)$. FP4 data are a
15-bin histogram, and the estimator is multinomial ML on fixed bins.

### Experiments ($n = 200$, 20 replicates per cell)

([script](../research/evaluations/2026-11-29-ml-surrogates-data/resolution.py),
[summary](../research/evaluations/2026-11-29-ml-surrogates-data/resolution-summary.txt)). The grids are
float64 ("f8"), float32 ("f4", 4 bytes, not FP4) and decimal rounding to $10^{-3}, 10^{-2}, 10^{-1}$.

- **2-component normal mixture on one-normal data.** On float storage the spike always wins: median gain 35
  nats (float64) and 15 (float32). It lands in the finest binade, the one nearest 0. After shifting the data
  by 10, it sits on the extreme observation in 90% of replicates. The answer therefore depends on units and
  origin. On decimal grids the gain falls to 3.8 / 2.0 / 0.6 nats; at 0.1 that is ordinary mixture
  overfitting, not degeneracy.
- **3-parameter Weibull.** For $c = 0.5$ the boundary solution (location at the lower edge of $x_{(1)}$'s cell,
  $c \le 1$) always wins, and the cell pulls $\hat c$ 0.01–0.04 below Smith's estimator. For $c = 1.5$ there is
  no spurious boundary solution.
- **Coarse grids create a new degeneracy** (analytic, not run). For a grouped normal with all observations in
  one cell, or in two adjacent cells, $\sigma \to 0$ with $\mu$ at the shared edge reproduces any split
  exactly, so $\hat\sigma = 0$. Existence needs at least 3 occupied cells, or 2 non-adjacent ones (example:
  FP4 data from $N(1, 0.1^2)$).

**Conclusion.** The resolution likelihood always has a maximum, but which maximum depends on the cell size
$\delta$ relative to $1/(n f)$. Too fine and the spikes come back (all float formats at FP16 and finer, for
unit-scale data with $n$ in the hundreds). Too coarse and point masses fit the counts exactly. Storage precision
is the wrong $\delta$: it is relative, depends on the origin, and has nothing to do with the model. Used this
way, $\delta$ is a declared modelling scale, a regulariser with a story, not a way to get ML for free.

## Trigger to revisit

- A request for fits on rounded or binned data (declared measurement resolution, heavy ties), where the
  resolution likelihood is the exact likelihood and fits this repository's scope.
- Work on [estimation beyond ML](2026-11-01-estimation-beyond-ml.md) reaching threshold families, where Smith's
  estimator, $k = 1$ trimming, MPS and the resolution likelihood compete directly.

## Verification

Rerun from the data directory (each uses at most 4 workers):

    OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 nice -n 10 python3 weibull3.py 100 weibull3.json && python3 summarise.py weibull3.json
    OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 nice -n 10 python3 resolution.py 20 res.json && python3 sum_res.py res.json
    python3 formats.py
    python3 check.py

The Weibull run took about 9 minutes on 4 cores. Before building on any of it, check the spike-gain formula
against exact cell probabilities over a range of $n$, and test the coarse-grid degeneracy numerically.
