# Which fitted boundaries stay sharp?

13 December 2026 · Summary and reproducible checks for seven written
global estimator limits. The underlying rate theorems are in Lean.
The [two skew-normal estimator laws](../../lean/Asymptotics/Families/SkewNormalGlobal.lean)
are now in Lean as well. The five GED and SGED estimator laws remain written.

A hard fit has zero transition width at a support boundary. A soft fit
allows observations past that boundary at a likelihood cost. With a
positive density at the edge, moving a boundary by order $1/n$ changes
the bulk log likelihood by order one. Only order one observations
fall within that distance. Their scaled depths form a Poisson process,
so improving on the hard fit remains a random decision as $n$ grows.

Use exact maxima over the stated closure in each proof, with contact
allowed. On a boundary the ordinary open parameter space can have
only a supremum. No numerical comparison tolerance enters these results.

| Truth and model | Held parameters | What selects the winner |
|---|---|---|
| Uniform, [GED](2026-12-13-ged-uniform.md) | none | One common smoothing width for the two edges |
| Uniform, [SGED](2026-12-13-ged-uniform.md) | skew | Widths in a fixed ratio |
| Uniform, [SGED](2026-12-13-ged-uniform.md) | mean and skew | Common midpoint constraint and fixed ratio |
| Uniform, [SGED](2026-12-13-ged-uniform.md#refinement-for-held-mean-and-free-skew) | mean | Common midpoint, with a further comparison at zero width |
| Uniform, [SGED](2026-12-13-sged-uniform.md) | none | Two independent choices, giving four possible components |
| Right or reflected translated half-normal, [skew-normal](2026-12-13-sn-half.md) | none | One Gaussian transition competes with exact contact |

## Comparing the experiments

For each uniform edge let $U_0=0$ and $U_i$ for $i\ge1$ be the
successive arrivals of a rate-one Poisson process. These are depths
measured from the first observation, so they are independent of the
initial gap $E$ to that observation. Use independent copies on the
two sides. For a free mean the gain at scaled width $p>0$, optimized
over that endpoint, is
$$
 C(p)=p\left(\gamma-1+\log p-\log\sum_{i\ge0}e^{-U_i/p}\right),
 \qquad C(0)=0 ,
$$
where $\gamma$ is Euler's constant. With $\nu$ the shape parameter,
the sample widths sum to $n/\nu$. GED maximizes $C_L(p)+C_R(p)$.
All-free SGED maximizes each side separately. Thus every strict GED
improvement is also a strict SGED improvement on the same marks.
A positive gain requires some $p>e^{1-\gamma}$ by the first term of
the sum. A single soft side in all-free SGED selects a translated
half-GED. Two hard sides select the uniform, where skew is unidentified.

A useful consequence for a free mean follows by addition. The limiting
twice log likelihood gain over a **fully specified uniform truth**
is the sum of an independent $\chi^2_4$ and twice the maximized
gain over the fitted uniform. Indeed the hard value over truth
converges to $E_L+E_R$, and the remaining gain depends only on
the centered marks. This holds also at fixed positive skew. With
the mean held, the hard value becomes $2\min(E_L,E_R)$ and the
relative offset of the two processes enters the soft comparison.

With the SGED mean held and skew free, **a zero limit of $n/\hat\nu$
does not imply exact uniform selection**. One edge can be sharp while
the opposite edge has slack. Softening the slack side gives a positive
normalization gain of order $(n/\nu)^2/n$ against an exponentially
small penalty. Almost surely a half-GED beats the uniform for each
$n\ge2$. On the zero-limit event the finer scale is
$(\log n)n/\hat\nu\to |E_L-E_R|$ in the proof's coupling.

At a half-normal truth the skew-normal gain is
$$
 \sup_{d\ge0,\ a>0}\left(d+\sum_{i\ge0}\log\Phi((U_i-d)/a)\right)
$$
compared with zero, where $a$ is scaled transition width and $d$
is the scaled displacement past the first observation. A smooth
win requires $d>\log 2$ and positive width separated from zero.
The [spacing formula](2026-12-13-sn-half.md#5-the-exact-limiting-face-probability)
bounds the hard probability between approximately 0.577 and 0.9944.
Here twice the gain over the fully specified truth adds an independent
$\chi^2_3$ to twice the gain over the fitted half-normal. The extra
term comprises the first spacing and the Gaussian scale fit.

## Numerical illustration

Run `python3 dev/research/evaluations/2026-12-13-soft-face-check.py`
from the repository root with NumPy and SciPy. The [script](2026-12-13-soft-face-check.py)
uses 4096 paired draws, seed 20261213, and two nested logarithmic
grids on $[1.6,20]$. For SN it optimizes $d$ at each width by the
decreasing score in $d/a$. The other objectives already profile the
endpoints. Counts are strict improvements over the fitted hard law in
the **limiting** experiment, with all parameters free.

| Model | 17 widths | 33 widths | Fine fraction | Monte Carlo SE |
|---|---:|---:|---:|---:|
| GED | 16 | 16 | .003906 | .000975 |
| SGED, including either half-GED | 285 | 286 | .069824 | .003982 |
| Skew-normal | 120 | 121 | .029541 | .002646 |

Grid refinement added one win in each of the last two rows. The search
can miss narrow improvements or winners outside the grid. Keeping only
1024 centered marks per uniform side and 384 for SN biases the gains
upward. The standard errors describe sampling noise alone. The table
provides neither certified probability bounds nor predictions of
finite-sample software output. In particular a log likelihood tolerance
proportional to $n$ can eventually exceed an order-one gain.
