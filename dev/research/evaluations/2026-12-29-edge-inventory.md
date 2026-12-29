# Which likelihoods select a boundary with nontrivial probability?

[Issue #87](https://github.com/JonasMoss/univariateML/issues/87) ·
[Pointwise coverage map](../asymptotics-coverage/README.md) ·
[Gaussian calculation and reproducible checks](2026-12-29-hard-edge.md)

The probability belongs to a **truth, fitting domain and set of held
parameters**. A selected face may itself be an allowed parameter value.
The events here concern exact global likelihood, with the closure and
contact convention of the linked results. The limiting chance of a
nearby local maximum in an unbounded problem is a different quantity.

## Gaussian smoothing

Let $U_0=0$ followed by unit-rate Poisson arrivals. For a transition
CDF $F$, define the gain over an individually fitted sharp endpoint by

$$
 B_F(d,a)=d+\sum_{j\ge0}\log F((U_j-d)/a),\qquad
 P_F=\Pr\{\sup_{d\in\mathbb R,\,a>0} B_F(d,a)\le0\}.
$$

Put $p_H=P_\Phi\simeq0.966782$ and let $p_2\simeq0.995682$ denote
the probability that $\sup_{a>0}[\sup_d B_{\Phi,L}(d,a)+
\sup_d B_{\Phi,R}(d,a)]\le0$ for independent streams. Both numbers
are [direct estimates with uncertainty](2026-12-29-hard-edge.md).

| Truth and fit | Sharp decision | Probability and consequence |
| --- | --- | --- |
| [Translated exponential, all-free EMG](2026-12-13-smoothing.md) | Zero Gaussian noise | $p_H$. Positive noise attains the ordinary fit with probability $1-p_H$. |
| [Translated half-normal, all-free skew-normal](2026-12-13-sn-half.md), either orientation | Matching infinite slant | $p_H$. Finite slant has probability $1-p_H$. |
| [Uniform, Bhattacharjee](2026-12-13-smoothing.md#bhattacharjee-at-a-uniform-law), half-width free | Zero noise | Centre held at truth gives $p_H$ by superposition. Centre free gives $p_2$ because the two displacements can vary separately at a common width. Positive noise has the complementary probability. |
| Uniform, Bhattacharjee with [half-width held](../asymptotics-coverage/README.md#what-happens-to-the-global-fit) | Uniform supremum | Probability one for either centre choice. No positive-noise maximizer. |
| [Half-normal, all-free skew-t](2026-12-13-st-half.md#joint-limit-and-face-probabilities) | Matching infinite slant | $p_H$. Independently, infinite df wins with probability $1/2$. The half-normal and half-t each have probability $p_H/2$. The skew-normal and ordinary skew-t each have probability $(1-p_H)/2\simeq0.016609$. |

## Student smoothing

At half-t truth with $\nu$ degrees of freedom and free location the
[skew-t experiment](2026-12-13-st-half.md) has infinite-slant
probability **$P_{F_{\nu+1}}$**, where $F_m$ denotes the Student CDF
with $m$ degrees of freedom. The transition uses one more degree of
freedom than the generating law. Reflection and the fitted or held
positive scale disappear after rescaling. Holding location at the
true endpoint forces infinite slant almost surely by monotonicity.

At finite $\nu$, the ordinary attainment probability is
$1-P_{F_{\nu+1}}$. At $\nu=1$ with df free, projection selects the
df restriction with probability $1/2$ independently. This restriction
is an allowed value. At $\nu=\infty$ the corresponding df decision
is escape. The [conditional calculations](2026-12-29-hard-edge.md#independent-gap-calculation)
give one-sided results at $\nu=1,3,10$. The Gaussian tangent proof
does not apply globally to a Student CDF, whose far negative log CDF
grows only logarithmically in the magnitude of the argument.

**Gaussian limit.** Under the same Poisson coupling,
$P_{F_{\nu+1}}\to p_H$. To see this, write $m=\nu+1\ge2$. On positive
arguments the survival functions are bounded by the $t_2$ survival.
Indeed the density ratio $f_m/f_2$ starts above one for $m>2$.
For independent $X\sim\chi^2_2$ and $Y\sim\chi^2_{m-2}$,
$E[X/2\mid X+Y]=(X+Y)/m$. Applying strict conditional Jensen to
the square root and using $f_m(0)=\phi(0)E\sqrt{(X+Y)/m}$
proves the mode comparison.
Its log derivative has the sign of $(m-2)x(1-x^2)$, so there is one
crossing on the positive half-line. The survival bound is $O(x^{-2})$.
By symmetry it also bounds $F_m(-x)$. Thus the losses converge
uniformly on compact location-width sets with width bounded away
from zero, by the spacing strong law and summable domination.

A competing smooth point has $d>\log 2$. No sequence of such points
can have $a\to0$, by the loss at zero. If $h=d+a\to\infty$ and
$d/h\to q$, use $U_{\lfloor hv\rfloor}/h\to v$. Fatou applied to
the losses divided in total by $h$ gives a lower limit at least
$(1-q)I(q/(1-q))>q$ for $q<1$, with $I$ from the
[Gaussian bounds](2026-12-29-hard-edge.md#deterministic-bounds).
For $q=1$ the loss diverges pointwise on $0<v<1$. Both contradict
a nonnegative gain. Therefore any sequence of smooth winners along
$m\to\infty$ has a subsequence approaching a competitive Gaussian
trial. A strict Gaussian win persists by pointwise convergence.
Gaussian ties with a smooth trial have probability zero, so the
indicators eventually agree almost surely. This gives convergence
without a monotonicity claim. The ordinary attainment probability
consequently tends to $1-p_H$ along finite truths, then drops to
$(1-p_H)/2$ at half-normal truth when df is free.

## Other Poisson comparisons

Three different penalties have been assigned the notation $p_H$ in
individual notes. The transition or gain identifies the constant.

* **Logistic.** For [Pareto IV at shifted Pareto truth](2026-12-13-pareto4-fit.md)
  with threshold held and scale free, take $F(z)=1/(1+e^{-z})$.
  The [numerical study](2026-12-13-ht-pareto4-guide.md#pareto-iv-profiles-and-selection-probability)
  gives sharp probability about 0.971712, finite probability 0.028288
  (Monte Carlo SE 0.0001145). Holding scale as well forces the sharp
  choice at every sample size almost surely.
* **Exponential penalty.** For $F(z)=\exp[-\exp(-\gamma-z)]$ with
  Euler's constant $\gamma$, profiling displacement gives
  $C(t)=t\log[t/(e^{1-\gamma}\sum_{j\ge0}\exp(-U_j/t))]$.
  Write $\pi=\Pr\{\sup_{t>0} C(t)\le0\}$. The
  [conditional calculation](2026-12-13-genbeta-guide.md#probability-of-choosing-the-smaller-support-law)
  gives 0.962985 (Monte Carlo SE 0.000109, mean bracket 0.962959 to
  0.963011). It applies to [generalized beta at a power law ending below the held scale](2026-12-13-genbeta-power.md),
  [transformed gamma at a power law and inverse transformed gamma at a Pareto law](2026-12-14-trgamma-edges.md).
  The ordinary finite fit has probability $1-\pi$ in these experiments.
* **Uniform truth and free-skew SGED.** With all parameters free,
  [the two scalar optimizations separate](../asymptotics-coverage/written.md#free-skew-sged-at-uniform-truth).
  Uniform has probability $\pi^2$, each translated half-GED
  $\pi(1-\pi)$ and an ordinary fit $(1-\pi)^2$.
  [Fixed-skew SGED and GED](2026-12-13-ged-uniform.md#limit-law) with
  free mean instead compare zero against
  $\sup_{t>0}[C_L(wt)+C_R((1-w)t)]$ with independent copies,
  $w=1/(1+\xi^2)$ and $w=1/2$ for GED. With mean held and equal
  weights, superposition again gives $\pi$. For other fixed weights
  impose the common displacement before profiling. With only mean
  held, [the zero-temperature event](2026-12-13-ged-uniform.md#refinement-for-held-mean-and-free-skew)
  needs a finer comparison to identify the exact fitted component.
* **Two widths at one endpoint.** For [GB2 and Feller–Pareto with minimum held](2026-12-13-gb2-edges.md#pareto-truth-and-its-reflection)
  at Pareto or reflected power truth, equation (8) gives a single
  Poisson objective in displacement and widths $(u,k)$. The origin,
  each open axis and the positive quadrant give four component
  probabilities. The hard probability is positive and at most $1-e^{-4}$.
  The exponential penalty on one axis alone cannot determine the
  winner over the quadrant.

## Gaussian score decisions

The [coverage map](../asymptotics-coverage/README.md) also contains
many exact sign laws. These need no Poisson simulation.

| Truth and fit | Defining decision | Limit |
| --- | --- | --- |
| [Normal, EMG or Bhattacharjee](2026-12-13-normal-convolutions.md) | Negative skewness selects normal for EMG. Positive excess kurtosis selects normal for Bhattacharjee, about the held centre if appropriate. | $1/2$ each and $1/4$ per joint sign pair on a common sample. Normal is attained by Bhattacharjee and a limit for EMG. |
| [Normal, all-free skew-t](2026-12-14-st-normal.md) | Positive excess kurtosis selects finite df. | $1/2$. The other sign gives a skew-normal limit. |
| [Lognormal, GB2 or minimum-held Feller–Pareto](2026-12-13-gb2-normal.md) | Positive fourth score selects the interior. Otherwise the third score picks the gamma orientation. | $1/2$ finite, $1/4$ per orientation, zero lognormal. |
| [Positive-rate IG or Lévy, NIG](../asymptotics-coverage/written.md#nig-boundaries) | Positive unconstrained Gaussian projection coordinate into the NIG interior. | $1/2$ finite and $1/2$ IG. At normal truth [holding location changes the competing law](2026-12-13-nig-normal.md). |
| [Half-t, free df at a bound](2026-12-13-ht-pareto4-guide.md) | Outward efficient score selects the bound. | $1/2$ at the allowed df floor or $1/2$ nonattainment at infinite df, according to truth. |
| [GPD at uniform truth, threshold held](../asymptotics-coverage/pointwise-tools.md#joint-gpd-at-uniform-truth) | Gaussian projection selects endpoint contact. | $1/2$ contact. This counts contact even when the fit exists on both branches. |
