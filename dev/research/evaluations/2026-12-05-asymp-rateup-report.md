# TASK-680 — Rate and limit upgrades

2026-12-05 · `codex/asymp-rateup` · working tree, no commit

## Scope and status

The target is the conditional asymptotic law of a measurable sequence of
global MLEs (success probability tending to one), in the existing fitted
domains. No existence guarantee is inferred from an asymptotic argmax
theorem. No original Lean source, coverage CSV, board, or existence-family
file is changed.

All eighteen target rows now meet the requested closure criteria: eight
complete limit laws and ten anisotropic rate results. The critical GED
and SGED joint laws, the folded-normal physical-coordinate joint law,
and the skew-normal signed joint location–shape law are proved. The ten
previously consistency-only SGED held slices have a rate theorem on
their exact reported chart (and the symmetric scale-only subcase has
an ordinary Gaussian limit). All four subcritical GED/SGED rows have
actual globally attained, almost surely unique fractional-Brownian
argmax laws; for the two joint-width rows the ordinary width Gaussian
is independent of that argmax. No target is left open at the closure
threshold specified in the card.

This report incorporates the initial 24 modules and the eight continuation
modules (32 TASK-680 modules in total). The original 24 were already
integrated by the coordinator before the continuation began; its new
files do not change those sources. The coverage ledger below is evidence
for the coordinator, not an edit to the coverage CSV.

## Critical GED and SGED

The fixed-shape location order is independent of a common positive width
multiplier (existing profile lemmas). The compact confinement and Wald
arguments from TASK-673 therefore remain applicable: the translation escape
is excluded by a fixed positive-mass interval with loss growing without
bound, the joint scale-to-zero escape by separated intervals of positive
mass, and width-to-infinity by the logarithmic normalizer. For fixed skew
the two side widths are positive fixed fractions of one common width.
These are the positive held-shape kernels already tied to the existence
library, not the all-free shape ≥1 charts.

The local cusp contrast at the unit index has limiting second moment
$J=\mathrm{locationCriticalI}(p,1)$ or
$J=\mathrm{joinCriticalI}(p,1)$. The cross-moment with the ordinary
width score tends to zero by the existing weak-L² orthogonality theorem.
The new triangular-array Lindeberg proof bounds each linear projection
by a small uniformly bounded contrast plus the square-integrable fixed
width score. The vector Cramér–Wold CLT has covariance
$\operatorname{diag}(J,\nu)$, with the width score normalized in the
power-width coordinate. The critical argmax expansion and exact width
profile yield the two estimator linearizations on the same sample, so
joint Slutsky is applicable. No assertion of independence was inferred
from separate marginal limits.

The reported information in the mixed coordinates is
$\operatorname{diag}(J,\nu/\sigma^2)$, at normalizations
$\sqrt{n\log n}$ and $\sqrt n$. The limiting covariance is its
inverse; for SGED the first coordinate is
$\mu-k(\nu,\xi)\sigma$, with $k=\mathrm{joinOffset}$, not the
reported mean alone. The joint theorem explicitly subtracts the width
contribution in the reported chart. For GED the reported location is
the kernel location and the width is multiplied by its standard
deviation factor.

## Held-shape SGED: anisotropic rates

The existing positive-shape consistency theorem covers arbitrary subsets
of the fixed-shape parameter domain containing truth, including held-mean
slices. It excludes collapse of both widths on separated positive-mass
intervals, total-width divergence by the normalizer, join-to-infinity with
bounded widths by a fixed mass interval, and either one-sided-width
collapse by a mass interval on that side of the join. The compact envelope
is the bounded positive-shape kernel loss plus its normalizer;
`SgedSubunitConfine`, `SgedFixedShapeConsistency`, and
`SgedFixedShapeJoint.fixed_rate_consistent` are reused. In particular,
half-family escape at skew zero/infinity is not overlooked. No new escape
hypotheses are introduced.

Let $u$ be `fixedRateReport` of the fitted physical parameters in the
kernel chart, relative to the true parameter. Its coordinates are the
join, and the true-to-fitted left and right width ratios raised to $\nu$.
The true chart coordinate is $(j_0,1,1)$. With $h=u-u_0$, the
proved gauge is
$$
G(u)=\phi(|h_0|)+h_1^2+h_2^2,qquad
\phi(r)=\begin{cases}
r^{2\nu+1},&0<\nu<1/2,\\
r^2(1-\log r),&\nu=1/2.
\end{cases}
$$
The logarithmic gauge is used locally and extended continuously at zero.
The centered criterion decomposes exactly into the two side contrasts
with coefficients $1+h_i$, and the two centered width scores with
coefficients $h_i$. The population normalizer has negative definite
width curvature, the side contrast means are locally Lipschitz, and the
join KL drift dominates the cusp gauge. Absorbing the mixed
$O(|h_0|(|h_1|+|h_2|))$ mean term proves a uniform negative
$-cG(u)$ drift on a small full chart ball.

Each side has its own second-moment modulus, the subcritical power
or critical logarithmic gauge. The dyadic shell bound uses only two
scalar continuous-process suprema and two ordinary width-score tails:
on a level $G\le\rho$ the join ranges over the inverse-gauge radius
and width errors are at most $\sqrt\rho$. Four union bounds give
$P\{\sup \, \mathrm{centered\ raw\ contrast}\ge a\}\le Bn\rho/a^2$. Gauge peeling plus consistency yields $nG(\hat u)=O_P(1)$
for arbitrary held-coordinate subsets, not merely rectangles.

The exact nonlinear `reportedToRate` is applied to the actual held
coordinate MLE. Thus in reported parameters the fast combination is
$j=\mu-k(\nu,\xi)\sigma$; the other two gauge components are
relative side-width powers of the actual $(\sigma,\xi)$. This handles
the moving-cusp scale direction when mean and skew are held and nonsymmetric;
at symmetry $k=0$, both widths vary regularly and
`held_mean_symmetric_scale_limit` additionally proves the ordinary
scale CLT with variance $\sigma^2/\nu$. For general held slices the
gauge theorem is a rate claim, not a constrained critical Gaussian limit
or an information-inverse claim. The normalizer width Hessian and
the exact chart are available; the constrained joint critical LAN
maximization remains separate.

## Subcritical GED and SGED

Reuse the fixed-width translation confinement and the common-scale
ordering from TASK-673. The fixed-join scale score is still regular;
the reported width marginal variance is $\sigma^2/\nu$; the fast
translation has infinite Fisher information in the usual quadratic
root-n experiment. Its local covariance is instead
$$
 C(s,t)=J\frac{|s|^{2\nu+1}+|t|^{2\nu+1}-|s-t|^{2\nu+1}}2,
$$
where $J$ is the true density at the join times the Lebesgue unit
increment squared integral of the two-piece power kernel (positive and
finite). Exact scaling of the integral and bounded density yield the
uniform L² modulus with exponent $2\nu+1>1$.

New work: positive semidefiniteness of covariance matrices follows from
the finite-array second moments. `RateupGaussianProcess` constructs
the projective Gaussian product law using Kolmogorov extension.
`RateupFiniteVector` proves vector finite-dimensional limits using scalar
projections, including the zero-variance case. `RateupFunctionalLimit`
uses anchored Hölder balls, Arzelà–Ascoli, the uniform Kolmogorov bound,
and Prokhorov to obtain tight continuous-path laws on each compact
window and identify them by finite evaluations. `RateupCompactCusp`
discharges the actual GED and SGED array hypotheses and proves uniform
drift convergence by normalization and the L² modulus. The limiting
criterion on each window is a continuous Gaussian path minus one half
the diagonal covariance.

`RateupArgmaxUnique` establishes a.s. uniqueness on each compact window:
regress on the Gaussian endpoint increment, leaving an independent
continuous residual. The regression direction is strictly increasing
on the interval; for a deterministic residual only countably many
slopes cause ties (choose a rational strictly between the tilt values
at distinct maximizers, and use monotone ordering of maximizers at
different slopes). The slope has a non-atomic Gaussian law, and the
nonunique-maximizer event is Borel by projecting a compact graph with a
positive distance separation. `RateupWindowArgmax` gives the compact
continuous-mapping theorem and controls expanding windows by the
already-proved tightness of the global MLE. The limit is characterized
as the weak limit of the argmax laws on expanding compact windows,
with explicit Gaussian finite-dimensional distributions. This avoids
a hypothesis of convergence on the whole noncompact line.

The mean-only GED and SGED estimators have a complete univariate weak
limit theorem; for held sd, ν and skew, a change in reported mean is
a pure translation of the kernel join.

The continuation closes the joint-width obligation, rather than inferring
independence from the separate marginal laws. In
`RateupSubcriticalJointPath.rootN_shift_pointwise`, differentiability
away from the join gives pointwise root-n vanishing for every fixed
local index, of either sign (including zero). The weak-L² envelope
then gives vanishing absolute cross moments with the ordinary width
score. `RateupJointContrast.weighted_projection` forms each finite
linear projection of the raw contrast, proves its row mean, second
moment and uniform envelope, applies the mixed Lindeberg CLT, and
restores its deterministic drift. The bivariate zero-cross-block
Gaussian law is proved to factor, even for a degenerate contrast.
`RateupJointFunctional.joint_functional_limit` uses tightness of both
marginals, Prokhorov, characteristic functions of finite projections
and path-evaluation uniqueness to identify every joint cluster law
as the product of the continuous-path law and the score Gaussian.

`RateupMarkedArgmax.marked_compact_argmax_limit` applies Portmanteau
to the closed argmax graph while carrying the ordinary score as a
mark. Increasing-window approximation preserves the product law.
The exact width profile linearizations already established for the
critical and subcritical cases then transfer the **joint** law to the
power-width estimator. The ordinary delta remainder transfers that
coordinate to reported standard deviation. With $q=2\nu+1$,
$Z\sim N(0,\sigma^2/\nu)$ and $A$ the global argmax of the
fractional-Brownian criterion below, the reported laws are

$$
\begin{aligned}
\text{GED: }&
(n^{1/q}(\hat\mu-\mu),\sqrt n(\hat\sigma-\sigma))
\Rightarrow (A,Z),\\
\text{SGED: }&
\bigl(n^{1/q}(\hat\mu-\mu-k(\hat\sigma-\sigma)),
\sqrt n(\hat\sigma-\sigma)\bigr)
\Rightarrow (A,Z),
\end{aligned}
$$

with $A$ and $Z$ independent, and $k=\mathrm{joinOffset}(\nu,\xi)$
for the held-skew SGED. The Gaussian variance agrees with the width
information $\nu/\sigma^2$ in the reported coordinate; no finite
root-n translation information is claimed.

Finally, `RateupGlobalWindows` constructs the actual global process,
not merely an increasing-window distribution. Exact restriction of
the finite-sample likelihood contrasts yields compatible limiting
compact laws; their Gaussian finite marginals determine the laws
uniquely. Kolmogorov extension couples the laws of nested integer
radius windows, and the coupling is almost surely coherent. Patching
them gives a continuous criterion on the whole real line. On the
event of compact uniqueness, a larger-window maximizer lying in a
smaller window must be its maximizer. Thus their absolute physical
coordinates are nondecreasing. Their already-proved tight laws force
these coordinates to be bounded almost surely, so the maximizing
points eventually stabilize, giving an attained unique global maximum.
The law of that random variable equals the weak limit of the compact
argmax laws. Subtracting the deterministic drift yields a centered
Gaussian process $B$ with exactly the displayed covariance $C(s,t)$,
verified via its finite-dimensional Gaussian laws and first and
second moments. In particular,
$$ A=\operatorname*{argmax}_{t\in\mathbb R}
\{B(t)-J|t|^{2\nu+1}/2\} $$
is well-defined almost surely. The four `RateupGlobalMLE` endpoints
instantiate this argument and have no unproved compatibility, tightness,
Gaussian-process or argmax hypotheses.

## Folded normal at the half-normal truth

The physical parameter domain is $\mu\ge0,\sigma>0$. The density
is even in unrestricted signed $\mu$; there cannot be a universal
signed limit for an arbitrary unconstrained sign convention. The actual
reported nonnegative estimator does have a limit, including its scale
error. The existing folded-normal consistency/rate machinery excludes
collapse by separated intervals and escape to large location or scale
using Gaussian quadratic/normalizer envelopes; scale is constrained
positive. No new confinement is assumed. The exact joint profile has
$\hat\sigma^2+\hat\mu^2=\overline{X^2}$ (also at $\mu=0$).
Along the variance-preserving path the first nontrivial unidentified
direction is fourth order, and the derivative is controlled by the
sample even moments through degree ten. The boundary fourth-moment
inequality, polynomial bound and profile score give a positive-part
quartic oracle. At scale 1 the centered contrast score is
$3x^2-x^4/2-3/2$, with variance 6. Combining its i.i.d. CLT with
the oracle and the exact profile yields, for true scale $\sigma$,
$$
 (n^{1/8}\hat\mu, n^{1/4}(\hat\sigma-\sigma))
 \Rightarrow
 (\sigma(\max(0,Z))^{1/4},-\sigma\sqrt{\max(0,Z)}/2),
 \quad Z\sim N(0,6).
$$
This is the actual joint physical-coordinate law, with an atom at
zero. It does not assert a sign law on an artificially doubled domain
or an independent joint root-n law for the second-moment coordinate.

## Skew normal, held omega at alpha=0

The actual direct-chart constraint $\omega=\omega_0$ gives
$s^2(1+\alpha^2)=1+c\alpha^2$ after standardization, where
$c=1-b^2$, $b=\sqrt{2/\pi}$. Thus the first identifiable
shape coordinate is squared, and the existing held-scale rate theorem
proves quarter-root tightness by the exact constraint and the centered
root-n shell result. The previous confinement excludes location/scale
escapes by quadratic bounds and half-normal shape escapes by positive
left/right tail mass. At the normal truth centered information is
$\operatorname{diag}(1,2,1/6)$, but restricting omega gives
only a half-line at leading quadratic order, not the three-dimensional
regular experiment.

The new RateupSnHeldMagnitude module proves a feasible half-space
projection in the centered chart: with $Z$ distributed according to
$N(0,\operatorname{diag}(1,1/2,6))$, the root-n centered errors
converge to $(Z_0,\min(0,Z_1),0)$. The projected score trial is feasible
for all sufficiently large sample sizes on bounded-score events; its
signed-cubic coordinate is $o(n^{-1/2})$. A deterministic quadratic gap
and the existing shell expansion give the projection theorem. The
exact held-scale identity then gives the magnitude limit
$$
 n^{1/4}|\hat\alpha|\Rightarrow
 \sqrt{-\min(0,Z_1)\,2/b^2}.
$$
This establishes the atom and the positive magnitude law without a
sign convention.

The new RateupSnOddExpansion module addresses the higher-order signed
obligation. Its sixth-order global log-CDF Taylor envelope yields an
odd-branch contrast polynomial in the standardized observation, with
remainder bounded by a constant times the cube of the absolute chart
shape times the sixth power of one plus the absolute observation.
A Gaussian sixth-moment LLN, root-n nuisance tightness and quarter-root
shape tightness control the accumulated remainder. The normalized
odd-branch contrast (divided by the signed cube and root sample size)
equals twice the chart constant times the ordinary standardized skew
score, up to an error tending to zero in probability. Reflection in
the signed cubic coordinate preserves the exact held-scale slice and
global maximality implies that this contrast has the same weak sign
as the fitted chart shape. These are checked comparison theorems, not assumptions.
`RateupSnSigned` combines the centered half-space projection with
the odd-score linearization, thus proving the joint limit
$(\min(0,Z_1),kZ_2/3)$ for the root-n centered-scale error and the
normalized odd-branch contrast. The exact held-scale identity and
Slutsky give its joint magnitude/odd-score limit. The skew score has
no atom at zero. The signed transfer uses Portmanteau with the union of
the two closed branch graphs, so it does not require continuity of
a sign function at zero or a finite-sample uniqueness assumption.

Writing
$$
S=\begin{cases}
-\sqrt{-\min(0,Z_1)\,2/b^2}, & Z_2<0,\\
\phantom{-}\sqrt{-\min(0,Z_1)\,2/b^2}, & Z_2\ge0,
\end{cases}
\qquad
Z\sim N(0,\operatorname{diag}(1,1/2,6)),
$$
the signed shape limit is $n^{1/4}\hat\alpha\Rightarrow S$.
The centered mean still has its faster root-n error. The exact chart
gives the reported location–shape limit, first at standardized truth
and then by affine equivariance at every $\xi_0$ and held $\omega>0$:
$$
(n^{1/4}(\hat\xi-\xi_0),\,n^{1/4}\hat\alpha)
\Rightarrow (-\omega b S,S).
$$
This is a signed two-coordinate limit (with the atom at zero), not a
magnitude-only claim. It does not use a deterministic sign convention.

## Copied endpoint statements

### `Asymptotics.RateupReportedJoint.ged_critical_joint_reported`

~~~lean
theorem ged_critical_joint_reported {p : Parameter} (hp : p∈domain) (hv : p.2.2=1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (fun x q ↦ logDensity x (q.1,q.2,p.2.2))
      {q | 0<q.2} m) :
    let σ := p.2.1*UnivariateML.Ged.sdFactor p.2.2
    TendstoInDistribution
      (fun n w ↦ WithLp.toLp 2 ![Endpoint.criticalRate n*((m.estimate n w).1-p.1),
        sqrt (n:ℝ)*((m.estimate n w).2*UnivariateML.Ged.sdFactor p.2.2-σ)])
      atTop (fun z : V2 ↦ WithLp.toLp 2 ![z 0/locationCriticalI p 1,2*σ*z 1])
      (fun _ ↦ P) (multivariateGaussian 0 (Matrix.diagonal ![locationCriticalI p 1,p.2.2]))
~~~

### `Asymptotics.RateupReportedJoint.sged_critical_joint_reported`

~~~lean
theorem sged_critical_joint_reported {p : V} (hσ : 0<p 1) (hv : p 2=1/2)
    (hξ : 0<p 3) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample
      (fun x q ↦ logDensity x (WithLp.toLp 2 ![q.1,q.2,p 2,p 3])) {q | 0<q.2} m) :
    TendstoInDistribution (fun n w ↦ WithLp.toLp 2 ![
      Endpoint.criticalRate n*((m.estimate n w).1-p 0-joinOffset (p 2) (p 3)*((m.estimate n w).2-p 1)),
      sqrt (n:ℝ)*((m.estimate n w).2-p 1)])
      atTop (fun z : V2 ↦ WithLp.toLp 2 ![z 0/SgedSubunit.joinCriticalI (chart p) 1,2*p 1*z 1])
      (fun _ ↦ P) (multivariateGaussian 0 (Matrix.diagonal ![SgedSubunit.joinCriticalI (chart p) 1,p 2]))
~~~

### `Asymptotics.RateupSgedShell.fixed_subcritical_gauge_rate`

~~~lean
theorem fixed_subcritical_gauge_rate {p : Parameter} (hp : p∈domain) (hv : p.1<1/2)
    (sample : IIDSample P (law p)) {D : Set V} (hD : D⊆fixedRateDomain)
    (htruth : fixedTruth p∈D) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample (fixedCriterion p) D m) :
    ∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {w | M<(n:ℝ)*gauge p (fun t ↦ t^(2*p.1+1)) (m.estimate n w)}<η
~~~

### `Asymptotics.RateupSgedShell.fixed_critical_gauge_rate`

~~~lean
theorem fixed_critical_gauge_rate {p : Parameter} (hp : p∈domain) (hv : p.1=1/2)
    (sample : IIDSample P (law p)) {D : Set V} (hD : D⊆fixedRateDomain)
    (htruth : fixedTruth p∈D) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample (fixedCriterion p) D m) :
    ∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {w | M<(n:ℝ)*gauge p Cusp.criticalGauge (m.estimate n w)}<η
~~~

### `Asymptotics.RateupSgedShell.held_reported_gauge_rate`

~~~lean
theorem held_reported_gauge_rate {p : U} (hp : p∈reportedDomain) (hv : p 2≤1/2)
    (e : Fin k ↪ Fin 4) (hν : (2:Fin 4)∉range e) (t : F)
    (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability sample
      (fun x z ↦ SgedRegular.logDensity x (Held.chart (Held.includeCoordinates e) p t z))
      (reportedSlice p hp e t).domain m) :
    ∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {w | M<(n:ℝ)*gauge (SgedRegular.chart p)
        (if p 2=1/2 then Cusp.criticalGauge else fun r ↦ r^(2*p 2+1))
        (reportedToRate p e t (m.estimate n w))}<η
~~~

### `Asymptotics.RateupSgedSymmetricScale.held_mean_symmetric_scale_limit`

~~~lean
theorem held_mean_symmetric_scale_limit {p : V}
    (hσ : 0<p 1) (hv : 0<p 2) (hξ : p 3=1)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample
      (fun x s ↦ logDensity x (WithLp.toLp 2 ![p 0,s,p 2,p 3])) (Ioi 0) m) :
    TendstoInDistribution (fun (n:ℕ) w ↦ sqrt (n:ℝ)*(m.estimate n w-p 1))
      atTop (fun z : ℝ ↦ p 1*z) (fun _ ↦ P) (gaussianReal 0 (1/p 2).toNNReal)
~~~

### `Asymptotics.RateupCompactCusp.ged_compact_location_limit`

~~~lean
theorem ged_compact_location_limit {p : Parameter} (hp : p∈domain) (hv : p.2.2<1/2)
    {R : ℝ} (hR : 0<R) (sample : IIDSample P (law p)) :
    ∃ (G : ℕ→Ω→C(K,ℝ)) (Q : ProbabilityMeasure C(K,ℝ)),
      (∀ n w t, G n w t=∑ i ∈ Finset.range n,
        (logDensity (sample.obs i w) (p.1+subcriticalStep p.2.2 n*(R*t),p.2.1,p.2.2)-logDensity (sample.obs i w) p)) ∧
      TendstoInDistribution G atTop
        (fun f : C(K,ℝ) ↦ f+⟨fun t ↦ -locationSubcriticalCov p (R*t) (R*t)/2,by
          unfold locationSubcriticalCov
          have hq : 0≤2*p.2.2+1 := by linarith [hp.2]
          have _h : Continuous (fun t : K ↦ |R*(t:ℝ)|^(2*p.2.2+1))
~~~

### `Asymptotics.RateupCompactCusp.sged_compact_join_limit`

~~~lean
theorem sged_compact_join_limit {p : Parameter} (hp : p∈domain) (hv : p.1<1/2)
    {R : ℝ} (hR : 0<R) (sample : IIDSample P (law p)) :
    ∃ (G : ℕ→Ω→C(K,ℝ)) (Q : ProbabilityMeasure C(K,ℝ)),
      (∀ n w t, G n w t=∑ i ∈ Finset.range n,
        (logDensity (sample.obs i w) (p.1,p.2.1+subcriticalStep p.1 n*(R*t),p.2.2.1,p.2.2.2)-logDensity (sample.obs i w) p)) ∧
      TendstoInDistribution G atTop
        (fun f : C(K,ℝ) ↦ f+⟨fun t ↦ -joinSubcriticalCov p (R*t) (R*t)/2,by
          unfold joinSubcriticalCov
          have hq : 0≤2*p.1+1 := by linarith [hp.1]
          have _h : Continuous (fun t : K ↦ |R*(t:ℝ)|^(2*p.1+1))
~~~

### `Asymptotics.RateupArgmaxUnique.fractional_argmax_unique`

~~~lean
theorem fractional_argmax_unique (Q : Measure C(K,ℝ)) [IsProbabilityMeasure Q]
    {q J : ℝ} (hq : 0<q) (hJ : 0<J)
    (hG : IsGaussianProcess (fun t (f : C(K,ℝ)) ↦ f t) Q)
    (hCov : ∀ s t : K, cov[fun f : C(K,ℝ) ↦ f s,fun f ↦ f t;Q]=
      J*(|(s:ℝ)|^q+|(t:ℝ)|^q-|(s:ℝ)-(t:ℝ)|^q)/2)
    (drift : C(K,ℝ)) :
    ∀ᵐ f ∂Q, ∀ s t : K, IsMaxOn ((f+drift : C(K,ℝ)) : K→ℝ) univ s →
      IsMaxOn ((f+drift : C(K,ℝ)) : K→ℝ) univ t → s=t
~~~

### `Asymptotics.RateupSubcriticalArgmax.ged_location_argmax_limit`

~~~lean
theorem ged_location_argmax_limit {p : Parameter} (hp : p∈domain) (hv : p.2.2<1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) univ m) :
    ∃ (Q : ℝ→ProbabilityMeasure C(K,ℝ)) (a : C(K,ℝ)→K) (L : ProbabilityMeasure ℝ),
      Measurable a ∧ (∀ f : C(K,ℝ),IsMaxOn (f:K→ℝ) univ (a f)) ∧
      (∀ R>0,∀ I : Finset K,(Q R : Measure C(K,ℝ)).map (fun f : C(K,ℝ) ↦ I.restrict (f:K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (kernel (2*p.2.2+1) (gedAmplitude p) R) I) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)^((2*p.2.2+1)⁻¹)*(m.estimate n w-p.1))
        atTop id (fun _ ↦ P) (L : Measure ℝ) ∧
      Tendsto (fun R ↦ (windowCriterionLaw (2*p.2.2+1) (gedAmplitude p) R (by linarith [hp.2]) (Q R)).map
        (fun f ↦ R*(a f:ℝ))) atTop (𝓝 L)
~~~

### `Asymptotics.RateupSubcriticalArgmax.ged_joint_location_argmax_limit`

~~~lean
theorem ged_joint_location_argmax_limit {p : Parameter} (hp : p∈domain) (hv : p.2.2<1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability sample (fun x q ↦ logDensity x (q.1,q.2,p.2.2)) {q | 0<q.2} m) :
    ∃ (Q : ℝ→ProbabilityMeasure C(K,ℝ)) (a : C(K,ℝ)→K) (L : ProbabilityMeasure ℝ),
      Measurable a ∧ (∀ f : C(K,ℝ),IsMaxOn (f:K→ℝ) univ (a f)) ∧
      (∀ R>0,∀ I : Finset K,(Q R : Measure C(K,ℝ)).map (fun f : C(K,ℝ) ↦ I.restrict (f:K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (kernel (2*p.2.2+1) (gedAmplitude p) R) I) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)^((2*p.2.2+1)⁻¹)*((m.estimate n w).1-p.1))
        atTop id (fun _ ↦ P) (L : Measure ℝ) ∧
      Tendsto (fun R ↦ (windowCriterionLaw (2*p.2.2+1) (gedAmplitude p) R (by linarith [hp.2]) (Q R)).map
        (fun f ↦ R*(a f:ℝ))) atTop (𝓝 L)
~~~

### `Asymptotics.RateupSubcriticalArgmax.sged_join_argmax_limit`

~~~lean
theorem sged_join_argmax_limit {p : Parameter} (hp : p∈domain) (hv : p.1<1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) univ m) :
    ∃ (Q : ℝ→ProbabilityMeasure C(K,ℝ)) (a : C(K,ℝ)→K) (L : ProbabilityMeasure ℝ),
      Measurable a ∧ (∀ f : C(K,ℝ),IsMaxOn (f:K→ℝ) univ (a f)) ∧
      (∀ R>0,∀ I : Finset K,(Q R : Measure C(K,ℝ)).map (fun f : C(K,ℝ) ↦ I.restrict (f:K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (kernel (2*p.1+1) (sgedAmplitude p) R) I) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)^((2*p.1+1)⁻¹)*(m.estimate n w-p.2.1))
        atTop id (fun _ ↦ P) (L : Measure ℝ) ∧
      Tendsto (fun R ↦ (windowCriterionLaw (2*p.1+1) (sgedAmplitude p) R (by linarith [hp.1]) (Q R)).map
        (fun f ↦ R*(a f:ℝ))) atTop (𝓝 L)
~~~

### `Asymptotics.RateupSubcriticalArgmax.sged_joint_join_argmax_limit`

~~~lean
theorem sged_joint_join_argmax_limit {p : Parameter} (hp : p∈domain) (hv : p.1<1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability sample (scaledCriterion p) {q | 0<q.2} m) :
    ∃ (Q : ℝ→ProbabilityMeasure C(K,ℝ)) (a : C(K,ℝ)→K) (L : ProbabilityMeasure ℝ),
      Measurable a ∧ (∀ f : C(K,ℝ),IsMaxOn (f:K→ℝ) univ (a f)) ∧
      (∀ R>0,∀ I : Finset K,(Q R : Measure C(K,ℝ)).map (fun f : C(K,ℝ) ↦ I.restrict (f:K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (kernel (2*p.1+1) (sgedAmplitude p) R) I) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)^((2*p.1+1)⁻¹)*((m.estimate n w).1-p.2.1))
        atTop id (fun _ ↦ P) (L : Measure ℝ) ∧
      Tendsto (fun R ↦ (windowCriterionLaw (2*p.1+1) (sgedAmplitude p) R (by linarith [hp.1]) (Q R)).map
        (fun f ↦ R*(a f:ℝ))) atTop (𝓝 L)
~~~

### `Asymptotics.RateupSubcriticalArgmax.sged_held_mean_subcritical_limit`

~~~lean
theorem sged_held_mean_subcritical_limit {p : V}
    (hσ : 0<p 1) (hv : 0<p 2) (hv2 : p 2<1/2) (hξ : 0<p 3)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample
      (fun x t ↦ logDensity x (WithLp.toLp 2 ![t,p 1,p 2,p 3])) univ m) :
    ∃ (Q : ℝ→ProbabilityMeasure C(K,ℝ)) (a : C(K,ℝ)→K) (L : ProbabilityMeasure ℝ),
      Measurable a ∧ (∀ f : C(K,ℝ),IsMaxOn (f:K→ℝ) univ (a f)) ∧
      (∀ R>0,∀ I : Finset K,(Q R : Measure C(K,ℝ)).map (fun f : C(K,ℝ) ↦ I.restrict (f:K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (kernel (2*p 2+1) (sgedAmplitude (chart p)) R) I) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)^((2*p 2+1)⁻¹)*(m.estimate n w-p 0))
        atTop id (fun _ ↦ P) (L : Measure ℝ) ∧
      Tendsto (fun R ↦ (windowCriterionLaw (2*p 2+1) (sgedAmplitude (chart p)) R (by linarith) (Q R)).map
        (fun f ↦ R*(a f:ℝ))) atTop (𝓝 L)
~~~

### `Asymptotics.RateupFoldnormProfile.allFree_joint_limit_scaled`

~~~lean
theorem allFree_joint_limit_scaled {σ : ℝ} (hs : 0<σ)
    (sample : IIDSample P (law (pointAt σ 0))) (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity domain m) :
    TendstoInDistribution (fun (n:ℕ) w ↦ WithLp.toLp 2 ![
      sqrt (sqrt (sqrt (n:ℝ)))*m.estimate n w 0,
      sqrt (sqrt (n:ℝ))*(m.estimate n w 1-σ)])
      atTop (fun z : ℝ ↦ WithLp.toLp 2 ![σ*sqrt (sqrt (max 0 z)),-σ*sqrt (max 0 z)/2])
      (fun _ ↦ P) (gaussianReal 0 6)
~~~


### `Asymptotics.RateupSnHeldMagnitude.held_projected_limit`

~~~lean
theorem held_projected_limit (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity (heldDomain 1) m) :
    TendstoInDistribution (rootNError m.estimate truth) atTop
      (fun z : V ↦ WithLp.toLp 2 ![z 0,min 0 (z 1),0]) (fun _ ↦ P)
      (multivariateGaussian 0 (information 1)⁻¹)
~~~

### `Asymptotics.RateupSnHeldMagnitude.held_shape_magnitude_limit`

~~~lean
theorem held_shape_magnitude_limit (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity (heldDomain 1) m) :
    TendstoInDistribution (fun (n : ℕ) w ↦ sqrt (sqrt (n:ℝ))*|toDirect (m.estimate n w) 2|)
      atTop (fun z : V ↦ sqrt (-(min 0 (z 1))*(2/b^2))) (fun _ ↦ P)
      (multivariateGaussian 0 (information 1)⁻¹)
~~~

### `Asymptotics.RateupSnOddExpansion.odd_score_linearization`

~~~lean
theorem odd_score_linearization (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity (SkewNormalHeldScaleRate.heldDomain 1) m) :
    TendstoInMeasure P (fun n w ↦ oddScore sample m n w-2*k*(normalizedScore sample score n w) 2)
      atTop (fun _ ↦ 0)
~~~

### `Asymptotics.RateupSnOddExpansion.reflected_maximum_sign`

~~~lean
theorem reflected_maximum_sign (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (n : ℕ) (w : Ω) (hn : 0<n)
    (hp : m.estimate n w∈SkewNormalHeldScaleRate.heldDomain 1)
    (hm : IsMaxOn (sampleLogLikelihood sample logDensity n w)
      (SkewNormalHeldScaleRate.heldDomain 1) (m.estimate n w)) :
    tOfGamma (m.estimate n w 2) * oddScore sample m n w ≥ 0
~~~

### `Asymptotics.RateupGlobalMLE.ged_fixed_width_global_limit`

~~~lean
theorem ged_fixed_width_global_limit {p : Parameter} (hp : p∈domain) (hv : p.2.2<1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) univ m) :
    ∃ L : ProbabilityMeasure ℝ,
      FractionalArgmaxLaw (2*p.2.2+1) (gedAmplitude p) L ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)^((2*p.2.2+1)⁻¹)*(m.estimate n w-p.1))
        atTop id (fun _ ↦ P) (L : Measure ℝ)
~~~

### `Asymptotics.RateupGlobalMLE.ged_joint_global_limit`

~~~lean
theorem ged_joint_global_limit {p : Parameter} (hp : p∈domain) (hv : p.2.2<1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability sample (fun x q ↦ logDensity x (q.1,q.2,p.2.2)) {q | 0<q.2} m) :
    let σ := p.2.1*UnivariateML.Ged.sdFactor p.2.2
    ∃ L : ProbabilityMeasure ℝ,
      FractionalArgmaxLaw (2*p.2.2+1) (gedAmplitude p) L ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)^((2*p.2.2+1)⁻¹)*((m.estimate n w).1-p.1),
        sqrt (n:ℝ)*((m.estimate n w).2*UnivariateML.Ged.sdFactor p.2.2-σ))) atTop id (fun _ ↦ P)
        ((L : Measure ℝ).prod (gaussianReal 0 (σ^2/p.2.2).toNNReal))
~~~

### `Asymptotics.RateupGlobalMLE.sged_fixed_width_global_limit`

~~~lean
theorem sged_fixed_width_global_limit {p : V} (hσ : 0<p 1) (hv : 0<p 2) (hv2 : p 2<1/2) (hξ : 0<p 3)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample
      (fun x t ↦ logDensity x (WithLp.toLp 2 ![t,p 1,p 2,p 3])) univ m) :
    ∃ L : ProbabilityMeasure ℝ,
      FractionalArgmaxLaw (2*p 2+1) (sgedAmplitude (chart p)) L ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)^((2*p 2+1)⁻¹)*(m.estimate n w-p 0))
        atTop id (fun _ ↦ P) (L : Measure ℝ)
~~~

### `Asymptotics.RateupGlobalMLE.sged_joint_global_limit`

~~~lean
theorem sged_joint_global_limit {p : V} (hσ : 0<p 1) (hv0 : 0<p 2) (hv : p 2<1/2)
    (hξ : 0<p 3) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability sample
      (fun x q ↦ logDensity x (WithLp.toLp 2 ![q.1,q.2,p 2,p 3])) {q | 0<q.2} m) :
    ∃ L : ProbabilityMeasure ℝ,
      FractionalArgmaxLaw (2*p 2+1) (sgedAmplitude (chart p)) L ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)^((2*p 2+1)⁻¹)*
        ((m.estimate n w).1-p 0-joinOffset (p 2) (p 3)*((m.estimate n w).2-p 1)),
        sqrt (n:ℝ)*((m.estimate n w).2-p 1))) atTop id (fun _ ↦ P)
        ((L : Measure ℝ).prod (gaussianReal 0 ((p 1)^2/(p 2)).toNNReal))
~~~

### `Asymptotics.RateupGlobalWindows.fractional_global_argmax`

~~~lean
theorem fractional_global_argmax {q J : ℝ} (hq : 0<q) (hJ : 0<J)
    (Q : ℝ→ProbabilityMeasure F)
    (hF : ∀ R>0,∀ I : Finset K,(Q R : Measure F).map (fun f : F ↦ I.restrict (f:K→ℝ)) =
      RateupGaussianProcess.gaussianMarginal (RateupSubcriticalArgmax.kernel q J R) I)
    (hPSD : ∀ R>0,∀ I : Finset K,(Matrix.of (fun s t : I ↦ RateupSubcriticalArgmax.kernel q J R s t)).PosSemidef)
    (hcompat : ∀ r s (hr : 0<r) (hrs : r≤s),
      (RateupSubcriticalArgmax.windowCriterionLaw q J s hq (Q s) : Measure F).map (shrink r s hr hrs)=
      RateupSubcriticalArgmax.windowCriterionLaw q J r hq (Q r))
    (a : F→K) (ha : Measurable a) (hA : ∀ g : F,IsMaxOn (g:K→ℝ) univ (a g))
    (L : ProbabilityMeasure ℝ)
    (hL : Tendsto (fun R ↦ (RateupSubcriticalArgmax.windowCriterionLaw q J R hq (Q R)).map (fun f ↦ R*(a f:ℝ))) atTop (𝓝 L)) :
    ∃ (P : Measure (ℕ→F)) (X : ℝ→(ℕ→F)→ℝ) (A : (ℕ→F)→ℝ),
      IsProbabilityMeasure P ∧ IsGaussianProcess X P ∧
      (∀ t, (∫ w,X t w ∂P)=0) ∧
      (∀ s t, cov[X s,X t;P]=J*(|s|^q+|t|^q-|s-t|^q)/2) ∧
      AEMeasurable A P ∧ P.map A=L ∧
      (∀ᵐ w ∂P, Continuous (fun t ↦ X t w) ∧
        IsMaxOn (fun t ↦ X t w-J*|t|^q/2) univ (A w) ∧
        ∀ t : ℝ,IsMaxOn (fun t ↦ X t w-J*|t|^q/2) univ t → t=A w)
~~~

### `Asymptotics.RateupSnSigned.joint_scale_odd`

~~~lean
theorem joint_scale_odd (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity (heldDomain 1) m) :
    TendstoInDistribution (fun n w ↦ (WithLp.toLp 2 ![(rootNError m.estimate truth n w) 1,
      oddScore sample m n w] : W)) atTop
      (fun z : V ↦ (WithLp.toLp 2 ![min 0 (z 1), k*z 2/3] : W)) (fun _ ↦ P) Q
~~~

### `Asymptotics.RateupSnSigned.held_signed_limit_reported`

~~~lean
theorem held_signed_limit_reported {ξ ω : ℝ} (hω : 0 < ω)
    (sample : IIDSample P (normalTruthLaw ξ ω)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample directLogDensity {q : V | q 1=ω} m) :
    TendstoInDistribution (fun (n : ℕ) w ↦ sqrt (sqrt (n:ℝ))*m.estimate n w 2) atTop
      (fun z : V ↦ if z 2<0 then -sqrt (-(min 0 (z 1))*(2/b^2)) else sqrt (-(min 0 (z 1))*(2/b^2)))
      (fun _ ↦ P) Q
~~~

### `Asymptotics.RateupSnSigned.held_joint_signed_reported`

~~~lean
theorem held_joint_signed_reported {ξ ω : ℝ} (hω : 0<ω)
    (sample : IIDSample P (normalTruthLaw ξ ω)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample directLogDensity {q : V | q 1=ω} m) :
    TendstoInDistribution (fun (n : ℕ) w ↦ (sqrt (sqrt (n:ℝ))*(m.estimate n w 0-ξ),
      sqrt (sqrt (n:ℝ))*m.estimate n w 2)) atTop
      (fun z : V ↦ (-ω*b*signedOracle z,signedOracle z)) (fun _ ↦ P) Q
~~~

### `Asymptotics.RateupGlobalWindows.FractionalArgmaxLaw`

~~~lean
def FractionalArgmaxLaw (q J : ℝ) (L : ProbabilityMeasure ℝ) : Prop :=
  ∃ (P : Measure (ℕ→F)) (X : ℝ→(ℕ→F)→ℝ) (A : (ℕ→F)→ℝ),
      IsProbabilityMeasure P ∧ IsGaussianProcess X P ∧
      (∀ t, (∫ w,X t w ∂P)=0) ∧
      (∀ s t, cov[X s,X t;P]=J*(|s|^q+|t|^q-|s-t|^q)/2) ∧
      AEMeasurable A P ∧ P.map A=L ∧
      (∀ᵐ w ∂P, Continuous (fun t ↦ X t w) ∧
        IsMaxOn (fun t ↦ X t w-J*|t|^q/2) univ (A w) ∧
        ∀ t : ℝ,IsMaxOn (fun t ↦ X t w-J*|t|^q/2) univ t → t=A w)
~~~

### `Asymptotics.RateupSnSigned.signedOracle`

~~~lean
noncomputable def signedOracle (z : V) : ℝ :=
  if z 2<0 then -sqrt (-(min 0 (z 1))*(2/b^2)) else sqrt (-(min 0 (z 1))*(2/b^2))
~~~

## Validation

All iterations were run from `dev/lean/`, one Lean process at a time,
under `/tmp/umvl-cpu/run4 nice -n 10 env LEAN_NUM_THREADS=1`, using
`/home/jonas/.elan/bin/lake env lean` and a 1200 s timeout. The following
are representative successful elapsed times and peak RSS (GNU time,
KiB; shared library mmap included). The umbrella build checks the
remaining modules as well.

| Module | Seconds | Peak RSS KiB |
|---|---:|---:|
| RateupMixedCLT | 4.43 | 1850044 |
| RateupCriticalLinearization | 4.07 | 1914164 |
| RateupGedJoint | 3.33 | 1905316 |
| RateupSgedJoint | 2.85 | 1908172 |
| RateupReportedJoint | 2.79 | 1911688 |
| RateupAnisotropicPeeling | 2.87 | 1818316 |
| RateupSgedSymmetricScale | 3.29 | 1863268 |
| RateupSgedSideMean | 7.65 | 1964692 |
| RateupSgedSideModulus | 4.51 | 1875796 |
| RateupSgedShell | 12.14 | 1937236 |
| RateupArgmax | 3.09 | 1790260 |
| RateupGaussianProcess | 3.15 | 1897132 |
| RateupDegenerateProjection | 4.93 | 1838752 |
| RateupFiniteVector | 4.06 | 1888972 |
| RateupFunctionalLimit | 4.76 | 1817856 |
| RateupCompactCusp | 11.34 | 1926640 |
| RateupArgmaxUnique | 6.89 | 1920536 |
| RateupWindowArgmax | 3.93 | 1818668 |
| RateupSubcriticalArgmax | 3.82 | 1920208 |
| RateupFoldnormProfile | 16.12 | 2091648 |
| RateupSnHeldMagnitude | 18.31 | 1981296 |
| RateupSnOddExpansion | 10.42 | 2060560 |
| Baseline umbrella build | 387.06 | 2000980 |
| Initial integrated umbrella build (24 modules) | 21.29 | 1765316 |
| RateupJointFunctional | 3.21 | 1832180 |
| RateupJointContrast | 4.27 | 1917388 |
| RateupSubcriticalJointPath | 5.16 | 1932696 |
| RateupMarkedArgmax | 3.85 | 1847608 |
| RateupSubcriticalJoint | 4.16 | 1936424 |
| RateupGlobalWindows | 3.84 | 1945716 |
| RateupGlobalMLE | 4.24 | 1910020 |
| RateupSnSigned | 7.49 | 1934908 |
| Final integrated umbrella build (32 TASK-680 modules) | 13.78 | 1623476 |

Final integrated build: **Build completed successfully (10714 jobs).**
Temporary imports were removed and `git diff --exit-code dev/lean/Asymptotics.lean`
was clean. The new source files contained no `sorry`, `admit`, `axiom`
or `native_decide`. Existing long-line and style lint warnings are
replayed by the umbrella; no errors. No Mathlib rebuild, package update, non-Lean build, or commit was made by this job.

## Coverage ledger

Here **lean** denotes a proved limit law for the row, including the
global argmax characterization in every subcritical row. **rate**
denotes a proved anisotropic rate without a full Gaussian or argmax
limit, which is the closure criterion allowed for the ten held SGED
slices. No row is marked open.

| family | regime (held) | point | status | theorem |
|---|---|---|---|---|
| ged | nu | nu=1/2 | lean | RateupReportedJoint.ged_critical_joint_reported |
| sged | nu+xi | nu=1/2 | lean | RateupReportedJoint.sged_critical_joint_reported |
| sged | mean+nu | nu=1/2 | rate | RateupSgedShell.held_reported_gauge_rate |
| sged | mean+nu | 0<nu<1/2 | rate | RateupSgedShell.held_reported_gauge_rate |
| sged | mean+nu+sd | nu=1/2 | rate | RateupSgedShell.held_reported_gauge_rate |
| sged | mean+nu+sd | 0<nu<1/2 | rate | RateupSgedShell.held_reported_gauge_rate |
| sged | mean+nu+xi | nu=1/2 | rate | RateupSgedShell.held_reported_gauge_rate; symmetric subcase: RateupSgedSymmetricScale.held_mean_symmetric_scale_limit |
| sged | mean+nu+xi | 0<nu<1/2 | rate | RateupSgedShell.held_reported_gauge_rate; symmetric subcase: RateupSgedSymmetricScale.held_mean_symmetric_scale_limit |
| sged | nu | nu=1/2 | rate | RateupSgedShell.held_reported_gauge_rate |
| sged | nu | 0<nu<1/2 | rate | RateupSgedShell.held_reported_gauge_rate |
| sged | nu+sd | nu=1/2 | rate | RateupSgedShell.held_reported_gauge_rate |
| sged | nu+sd | 0<nu<1/2 | rate | RateupSgedShell.held_reported_gauge_rate |
| ged | nu | 0<nu<1/2 | lean | RateupGlobalMLE.ged_joint_global_limit |
| ged | nu+sd | 0<nu<1/2 | lean | RateupGlobalMLE.ged_fixed_width_global_limit |
| sged | nu+sd+xi | 0<nu<1/2 | lean | RateupGlobalMLE.sged_fixed_width_global_limit |
| sged | nu+xi | 0<nu<1/2 | lean | RateupGlobalMLE.sged_joint_global_limit |
| foldnorm | all free | mu=0 | lean | RateupFoldnormProfile.allFree_joint_limit_scaled |
| sn | omega | alpha=0 | lean | RateupSnSigned.held_joint_signed_reported |

Eight complete limit laws and ten new rate results: **18/18 targets
meet their requested closure criterion**. The ten held-coordinate
SGED rows remain rate-only except for the separately proved symmetric
scale subcase; a constrained critical Gaussian limit for all ten
slices was optional in the task. The unrestricted folded-normal sign
is intrinsically unidentified, so the theorem is intentionally stated
on the library's physical nonnegative location domain. There are no
unproved claims standing in for any of these row endpoints.

## Continuation (2026-12-05): held SGED and the hypergeometric binomial face

This continuation closes the ten previously rate-only SGED slices and
the fixed-draw hypergeometric binomial-face weak limit. The earlier eight
limit-law results remain unchanged. No existing Lean source module or
coverage file is changed.

### SGED: five held-coordinate geometries, two cusp strata

Write the reported parameters as mean, standard deviation, shape and
skew, and the kernel coordinates as shape, join, left width and right
width. With fixed shape, write (H) for the first positive-side moment
and (M_2) for the second. The exact mean is (j+H(r-l)) and the
variance is (M_2lr+(M_2-H^2)(r-l)^2).
`RateupSgedHeldGeometry` proves these identities and the inverse charts.
In particular the fast coordinate is the **exact** join computed from
the reported estimate, not a first-order approximation to it. This is
important at small shape where a quadratic remainder in root-n
coordinates need not be negligible at the join scale.

The global confinement and envelopes are the ones described above:
`SgedSubunitConfine`, `SgedFixedShapeConsistency` and
`RateupSgedShell.held_reported_gauge_rate`. Simultaneous width collapse
is excluded on disjoint positive-mass intervals, total-width escape by
the normalizer, translations with bounded widths by a fixed positive
mass interval, and one-sided width collapse on an interval on the
collapsed side. The bounded-width compact envelope is the kernel loss
and its normalizer. These proofs apply to the actual held domains; no
new confinement or localization assumption is imposed.

The local route is an exact mixed contrast decomposition in
`RateupSgedMixedContrast`: uniformly on bounded fast/slow windows it
is the fast join criterion plus the width-score linear term and
negative quadratic width information, with an error tending to zero.
The centered side-contrast interactions vanish; the population
normalizer is expanded at the true widths. The existing shell rate
allows removal of the windows. `RateupApproxArgmax` extends the
compact and marked window argmax transfer to approximate maximizers
by clipping the criterion at the fitted value, which changes it by at
most its optimality gap. `RateupSgedJoinLimits` uses the critical
uniform quadratic LAN limit or the subcritical compact fractional
process limit of `RateupGlobalMLE` and `RateupGlobalWindows`.
`RateupSgedMark` proves joint convergence with a regular score mark,
using `RateupMarkedArgmax` and orthogonality in the limiting
covariance; `RateupSgedVector` obtains the full vector mark by
Cramér–Wold. Approximate nuisance maximization gives the information
inverse times the score, jointly with the join argmax. All chart
positivity, local reconstruction, inverse differential and nuisance
information rank conditions are discharged in the family endpoints.

In natural fixed-rate width coordinates ((l_0/l)^\nu,(r_0/r)^\nu),
put (a=l_0/(l_0+r_0), b=r_0/(l_0+r_0)). The width information is
the negative normalizer Hessian, with diagonal entries
(a(1/\nu+1)/\nu-(a/\nu)^2) and
(b(1/\nu+1)/\nu-(b/\nu)^2), and off-diagonal
(-ab/\nu^2). At fixed join the nuisance information in the reported
chart is its pullback (L^T I L), where (L) is the width differential
in the exact chart. This is `information u 1` for one nuisance,
`info u` for two; strict positivity is proved. The join critical
information is `joinCriticalI (chart p) 1`. At the critical point the
rate is sqrt(n log n) and the join variance is its inverse. Below
critical the rate is (n^{1/(2\nu+1)}), and the limit is the almost
surely unique global maximizer of the centered fractional Gaussian
process with covariance
(A(|s|^q+|t|^q-|s-t|^q)/2), minus (A|t|^q/2), with
(q=2\nu+1), (A=`sgedAmplitude (chart p)`).
The regular nuisance has independent centered Gaussian limit with
inverse pulled-back information in either stratum.

| Held coordinates | Fast coordinate | Ordinary coordinate(s) |
|---|---|---|
| mean+nu | exact join | sd |
| mean+nu+sd | skew (delta map of join through the inverse mean/sd curve) | none |
| mean+nu+xi, xi≠1 | sd (−join contrast divided by joinOffset) | none |
| mean+nu+xi, xi=1 | none | sd, regular root-n; variance sd²/nu |
| nu | exact join | (sd, xi) |
| nu+sd | exact join | xi |

The mixed coordinate limits together specify the reported estimators
using the exact charts and their inverses. On mean-held slices the
fast direction is in the widths, not a free location. The exceptional
symmetric mean/skew-held scale is regular in both strata, by the
previous `RateupSgedSymmetricScale.held_mean_symmetric_scale_limit`.
The mean/sd-held skew differential is nonzero by the inverse relation
(`sdSkew_deriv_ne_zero`). No additional SGED row obligation remains.

### Hypergeometric: fixed draw count, interior binomial face

For known draw count (m\ge2), the extended chart is (p=K/N,
\theta=1/N), with the `Represents` relation admitting precisely
physical integer urns and the binomial closure at theta=0. The true
binomial fraction is interior. The binary special case (m=1) is
nonidentifiable in theta and uses the earlier
`HyperBinaryFaceLimit.binary_mle_limit` for the identifiable mass.
The positive endpoint cells force every competitive model eventually
into full support in probability. The finite-support competitive
likelihood bound gives root-n cell errors; the adjacent-odds inverse
of `HyperFaceRecoveryChart` then gives joint root-n chart tightness.
Thus neither finite populations bounded away from the face nor
degenerate marked fractions can escape at the truth. This is the
global finite-support likelihood envelope, not a new unproved
consistency assumption; the draw count is fixed so no wrong-margin
or growing-count exclusion is needed.

`RateupHyperFaceScore` proves the actual falling-factorial log mass
and its uniform cubic expansion. The binomial factorial moments give
the scores
(S_p=(x-mp)/(p(1-p))) and
(S_\theta=\binom m2-x(x-1)/(2p)-(m-x)(m-x-1)/(2(1-p))).
Both means vanish; the cross moment is zero and the variances are
(I_{pp}=m/(p(1-p))), (I_{\theta\theta}=m(m-1)/2).
The expected negative Hessian has the same entries. These formulas
are checked in Lean, not hypotheses. `RateupHyperLAN.uniform_LAN`
uses a uniform finite-support remainder and three strong laws;
`score_CLT` gives independent Gaussian center coordinates with inverse
information variances. The local contrast is asymptotically the
negative weighted squared distance from this center (up to an additive
constant).

`RateupHyperMesh` proves exact outer containment and eventual inner
recovery at every target and every positive tolerance, for all
sufficiently large real scaling factors. Irrational p uses density of
the integer additive subgroup and bounded integer corrections to
recover any positive-height point, plus the exact binomial axis.
For reduced rational p=r/q, the integer identity
(qu=(qK-rN)v) restricts finite populations to a countable fan;
Bézout congruences and rounding recover each positive ray and the
axis. Both limiting sets are closed. The rational fan is not convex.

`RateupHyperProjection` proves weighted projection existence,
coercivity, and ray and half-plane formulas.
`RateupHyperFan` proves uniqueness of the fan projection almost
surely by removing the countable Gaussian-null tie lines and constructs
a measurable selector. `RateupMeshTransfer.mesh_limit` is a reusable
changing-grid argmin theorem: tight fitted points, compact-window
near-optimality, outer containment, inner recovery, and a.s. unique
limiting minimizers imply weak convergence. The actual likelihood
fits discharge these assumptions in `RateupHyperMLE`.

For irrational p, the joint limit is ((Z_1,\max(0,Z_2)));
`chernoff_atom` proves the limiting inverse-population coordinate has
exactly one-half mass at zero, corresponding to infinity in the
reciprocal extended chart. For rational p the limit is the measurable,
a.s. unique information-weighted Gaussian projection on the fan
including the axis. Both laws are unconditional on the choice of
measurable maximizing label sequence. The theorem assumes only that
the estimator represents a fit and global maximizing failure
probability tends to zero. **A distinction:** the weak limit and its
one-half atom do not in themselves establish that the probability
of selecting theta exactly zero at finite n tends to one-half.
That stronger exact face-selection assertion is not proved here;
a uniform derivative comparison with the binomial face would be
needed. No exact finite-sample selection probability is asserted.

### Endpoint statements (verbatim from the new modules)

#### `Asymptotics.RateupSgedHeldFast.held_mean_skew_critical_scale_limit`

~~~lean
theorem held_mean_skew_critical_scale_limit {p : V} (hp : p∈reportedDomain) (hv : p 2=1/2)
    (hξ : p 3≠1) (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x s ↦ SgedRegular.logDensity x (heldSkewReport p s)) (Ioi 0) m) :
    TendstoInDistribution (fun n w ↦ Endpoint.criticalRate n*(m.estimate n w-p 1)) atTop
      (fun z : ℝ ↦ -(z/SgedSubunit.joinCriticalI (chart p) 1)/joinOffset (p 2) (p 3)) (fun _ ↦ P)
      (gaussianReal 0 (SgedSubunit.joinCriticalI (chart p) 1).toNNReal)
~~~

#### `Asymptotics.RateupSgedHeldFast.held_mean_skew_subcritical_scale_limit`

~~~lean
theorem held_mean_skew_subcritical_scale_limit {p : V} (hp : p∈reportedDomain) (hv : p 2<1/2)
    (hξ : p 3≠1) (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x s ↦ SgedRegular.logDensity x (heldSkewReport p s)) (Ioi 0) m) :
    ∃ L : ProbabilityMeasure ℝ,FractionalArgmaxLaw (2*p 2+1) (RateupSubcriticalArgmax.sgedAmplitude (chart p)) L ∧
      TendstoInDistribution (fun (n:ℕ) w ↦ (n:ℝ)^((2*p 2+1)⁻¹)*(m.estimate n w-p 1)) atTop
        (fun z : ℝ ↦ -z/joinOffset (p 2) (p 3)) (fun _ ↦ P) (L:Measure ℝ)
~~~

#### `Asymptotics.RateupSgedHeldFast.held_mean_sd_critical_skew_limit`

~~~lean
theorem held_mean_sd_critical_skew_limit {p : V} (hp : p∈reportedDomain) (hv : p 2=1/2)
    (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x ξ ↦ SgedRegular.logDensity x (heldSdReport p ξ)) (Ioi 0) m) :
    TendstoInDistribution (fun n w ↦ Endpoint.criticalRate n*(m.estimate n w-p 3)) atTop
      (fun z : ℝ ↦ deriv (sdSkew p) (chart p).2.1*(z/SgedSubunit.joinCriticalI (chart p) 1)) (fun _ ↦ P)
      (gaussianReal 0 (SgedSubunit.joinCriticalI (chart p) 1).toNNReal)
~~~

#### `Asymptotics.RateupSgedHeldFast.held_mean_sd_subcritical_skew_limit`

~~~lean
theorem held_mean_sd_subcritical_skew_limit {p : V} (hp : p∈reportedDomain) (hv : p 2<1/2)
    (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x ξ ↦ SgedRegular.logDensity x (heldSdReport p ξ)) (Ioi 0) m) :
    ∃ L : ProbabilityMeasure ℝ,FractionalArgmaxLaw (2*p 2+1) (RateupSubcriticalArgmax.sgedAmplitude (chart p)) L ∧
      TendstoInDistribution (fun (n:ℕ) w ↦ (n:ℝ)^((2*p 2+1)⁻¹)*(m.estimate n w-p 3)) atTop
        (fun z : ℝ ↦ deriv (sdSkew p) (chart p).2.1*z) (fun _ ↦ P) (L:Measure ℝ)
~~~

#### `Asymptotics.RateupSgedReportedMixed.held_mean_critical_limit`

~~~lean
theorem held_mean_critical_limit {p : V} (hp : p∈reportedDomain) (hv : p 2=1/2)
    (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability sample (fun x z ↦ SgedRegular.logDensity x (input p (p 0) z.1 z.2))
      {z | 0<z.1 ∧ 0<z.2} m) :
    let u := meanMixedChart hp
    TendstoInDistribution (fun n w ↦ (Endpoint.criticalRate n*
        ((chart (input p (p 0) (m.estimate n w).1 (m.estimate n w).2)).2.1-(chart p).2.1),
      sqrt (n:ℝ)*((m.estimate n w).1-p 1))) atTop
      (fun z : EuclideanSpace ℝ (Fin 2) ↦ (z 0/SgedSubunit.joinCriticalI (chart p) 1,z 1/information u 1))
      (fun _ ↦ P) (multivariateGaussian 0 (Matrix.diagonal ![SgedSubunit.joinCriticalI (chart p) 1,information u 1]))
~~~

#### `Asymptotics.RateupSgedReportedMixed.held_mean_subcritical_limit`

~~~lean
theorem held_mean_subcritical_limit {p : V} (hp : p∈reportedDomain) (hv : p 2<1/2)
    (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability sample (fun x z ↦ SgedRegular.logDensity x (input p (p 0) z.1 z.2))
      {z | 0<z.1 ∧ 0<z.2} m) :
    let u := meanMixedChart hp
    ∃ L : ProbabilityMeasure ℝ,FractionalArgmaxLaw (2*p 2+1) (RateupSubcriticalArgmax.sgedAmplitude (chart p)) L ∧
      TendstoInDistribution (fun (n:ℕ) w ↦ ((n:ℝ)^((2*p 2+1)⁻¹)*
        ((chart (input p (p 0) (m.estimate n w).1 (m.estimate n w).2)).2.1-(chart p).2.1),
        sqrt (n:ℝ)*((m.estimate n w).1-p 1))) atTop
        (fun z : ℝ×ℝ ↦ (z.1,z.2/information u 1)) (fun _ ↦ P)
        ((L:Measure ℝ).prod (gaussianReal 0 (information u 1).toNNReal))
~~~

#### `Asymptotics.RateupSgedReportedMixed.held_sd_critical_limit`

~~~lean
theorem held_sd_critical_limit {p : V} (hp : p∈reportedDomain) (hv : p 2=1/2)
    (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability sample (fun x z ↦ SgedRegular.logDensity x (input p z.1 (p 1) z.2))
      {z | 0<z.2} m) :
    let u := freeMixedChart hp (sdWidthCoords p)
    TendstoInDistribution (fun n w ↦ (Endpoint.criticalRate n*
        ((chart (input p (m.estimate n w).1 (p 1) (m.estimate n w).2)).2.1-(chart p).2.1),
      sqrt (n:ℝ)*((m.estimate n w).2-p 3))) atTop
      (fun z : EuclideanSpace ℝ (Fin 2) ↦ (z 0/SgedSubunit.joinCriticalI (chart p) 1,z 1/information u 1))
      (fun _ ↦ P) (multivariateGaussian 0 (Matrix.diagonal ![SgedSubunit.joinCriticalI (chart p) 1,information u 1]))
~~~

#### `Asymptotics.RateupSgedReportedMixed.held_sd_subcritical_limit`

~~~lean
theorem held_sd_subcritical_limit {p : V} (hp : p∈reportedDomain) (hv : p 2<1/2)
    (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability sample (fun x z ↦ SgedRegular.logDensity x (input p z.1 (p 1) z.2))
      {z | 0<z.2} m) :
    let u := freeMixedChart hp (sdWidthCoords p)
    ∃ L : ProbabilityMeasure ℝ,FractionalArgmaxLaw (2*p 2+1) (RateupSubcriticalArgmax.sgedAmplitude (chart p)) L ∧
      TendstoInDistribution (fun (n:ℕ) w ↦ ((n:ℝ)^((2*p 2+1)⁻¹)*
        ((chart (input p (m.estimate n w).1 (p 1) (m.estimate n w).2)).2.1-(chart p).2.1),
        sqrt (n:ℝ)*((m.estimate n w).2-p 3))) atTop
        (fun z : ℝ×ℝ ↦ (z.1,z.2/information u 1)) (fun _ ↦ P)
        ((L:Measure ℝ).prod (gaussianReal 0 (information u 1).toNNReal))
~~~

#### `Asymptotics.RateupSgedVector.held_shape_critical_limit`

~~~lean
theorem held_shape_critical_limit {p : R} (hp : p∈reportedDomain) (hv : p 2=1/2)
    (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω (ℝ×W))
    (hm : MaximizesInProbability sample (fun x z ↦ SgedRegular.logDensity x (input p z.1 (z.2 0) (z.2 1)))
      {z | 0<z.2 0 ∧ 0<z.2 1} m) :
    let u := freeMixedChart hp (bothWidthCoords p)
    TendstoInDistribution (fun n w ↦ (Endpoint.criticalRate n*
        ((SgedRegular.chart (input p (m.estimate n w).1 ((m.estimate n w).2 0) ((m.estimate n w).2 1))).2.1-
          (SgedRegular.chart p).2.1),
      sqrt (n:ℝ) • ((m.estimate n w).2-bothWidths p))) atTop id (fun _ ↦ P)
      (((gaussianReal 0 (joinCriticalI (SgedRegular.chart p) 1).toNNReal).map
        (fun x : ℝ ↦ x/joinCriticalI (SgedRegular.chart p) 1)).prod
        (multivariateGaussian 0 (info u)⁻¹))
~~~

#### `Asymptotics.RateupSgedVector.held_shape_subcritical_limit`

~~~lean
theorem held_shape_subcritical_limit {p : R} (hp : p∈reportedDomain) (hv : p 2<1/2)
    (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω (ℝ×W))
    (hm : MaximizesInProbability sample (fun x z ↦ SgedRegular.logDensity x (input p z.1 (z.2 0) (z.2 1)))
      {z | 0<z.2 0 ∧ 0<z.2 1} m) :
    let u := freeMixedChart hp (bothWidthCoords p)
    ∃ L : ProbabilityMeasure ℝ,FractionalArgmaxLaw (2*p 2+1)
      (RateupSubcriticalArgmax.sgedAmplitude (SgedRegular.chart p)) L ∧
      TendstoInDistribution (fun (n:ℕ) w ↦ ((n:ℝ)^((2*p 2+1)⁻¹)*
        ((SgedRegular.chart (input p (m.estimate n w).1 ((m.estimate n w).2 0) ((m.estimate n w).2 1))).2.1-
          (SgedRegular.chart p).2.1),
        sqrt (n:ℝ) • ((m.estimate n w).2-bothWidths p))) atTop id (fun _ ↦ P)
        ((L:Measure ℝ).prod (multivariateGaussian 0 (info u)⁻¹))
~~~

#### `Asymptotics.RateupHyperMLE.irrational_mle_limit`

~~~lean
theorem irrational_mle_limit {m : ℕ} (hm : 2≤m) {p : I}
    (hp : 0<(p:ℝ)) (hp1 : (p:ℝ)<1) (hirr : Irrational (p:ℝ))
    (sample : IIDSample P (binomial m p)) (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (a : EstimatorSequence Ω (ℝ×ℝ)) (ha : ∀ n w,Represents m (a.estimate n w) (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ sample.obs i w))
      (model m) (fit n w)}) atTop (𝓝 0)) :
    TendstoInDistribution (fun (n : ℕ) w ↦ scaled p (sqrt (n:ℝ)) (a.estimate n w)) atTop
      (fun z : ℝ×ℝ ↦ (z.1,max 0 z.2)) (fun _ ↦ P)
      ((gaussianReal 0 (1/infoP m p).toNNReal).prod (gaussianReal 0 (1/infoT m).toNNReal))
~~~

#### `Asymptotics.RateupHyperMLE.rational_mle_limit`

~~~lean
theorem rational_mle_limit {m : ℕ} (hm : 2≤m) {p : I}
    (hp : 0<(p:ℝ)) (hp1 : (p:ℝ)<1) (r q : ℕ) (hr : 0<r) (hrq : r<q)
    (hc : Nat.Coprime r q) (hpq : (p:ℝ)=(r:ℝ)/q)
    (sample : IIDSample P (binomial m p)) (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (a : EstimatorSequence Ω (ℝ×ℝ)) (ha : ∀ n w,Represents m (a.estimate n w) (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ sample.obs i w))
      (model m) (fit n w)}) atTop (𝓝 0)) :
    ∃ b : (ℝ×ℝ)→(ℝ×ℝ),Measurable b ∧
      (∀ z,b z∈HyperRationalMesh.raySet q ∧
        ∀ h∈HyperRationalMesh.raySet q,loss (infoP m p) (infoT m) z (b z)≤loss (infoP m p) (infoT m) z h) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ scaled p (sqrt (n:ℝ)) (a.estimate n w)) atTop b (fun _ ↦ P)
        ((gaussianReal 0 (1/infoP m p).toNNReal).prod (gaussianReal 0 (1/infoT m).toNNReal))
~~~

#### `Asymptotics.RateupHyperMLE.chernoff_atom`

~~~lean
theorem chernoff_atom {V : ℝ≥0} (hV : V≠0) :
    (gaussianReal 0 V).map (fun z : ℝ ↦ max 0 z) {0}=1/2
~~~

#### `Asymptotics.RateupHyperMesh.irrational_mesh`

~~~lean
theorem irrational_mesh (m : ℕ) {p : ℝ} (hp : 0<p) (hp1 : p<1) (hirr : Irrational p) :
    IsClosed halfPlane ∧
    (∀ s>0,feasible m p s⊆halfPlane) ∧
    (∀ z∈halfPlane,∀ ε>0,∀ᶠ s : ℝ in atTop,∃ y∈feasible m p s,dist y z<ε)
~~~

#### `Asymptotics.RateupHyperMesh.rational_mesh`

~~~lean
theorem rational_mesh (m a q : ℕ) (ha : 0<a) (haq : a<q) (hc : Nat.Coprime a q) :
    IsClosed (HyperRationalMesh.raySet q) ∧
    (∀ s>0,feasible m ((a:ℝ)/q) s⊆HyperRationalMesh.raySet q) ∧
    (∀ z∈HyperRationalMesh.raySet q,∀ ε>0,∀ᶠ s : ℝ in atTop,
      ∃ y∈feasible m ((a:ℝ)/q) s,dist y z<ε)
~~~

#### `Asymptotics.RateupHyperFaceScore.information_entries`

~~~lean
theorem information_entries (m : ℕ) (p : I) (hp : 0<(p:ℝ)) (hp1 : (p:ℝ)<1) :
    (∫ x,scoreP m p x ∂binomial m p)=0 ∧
    (∫ x,scoreT m p x ∂binomial m p)=0 ∧
    (∫ x,(scoreP m p x)^2 ∂binomial m p)=(m:ℝ)/((p:ℝ)*(1-p)) ∧
    (∫ x,scoreP m p x*scoreT m p x ∂binomial m p)=0 ∧
    (∫ x,(scoreT m p x)^2 ∂binomial m p)=(m:ℝ)*((m:ℝ)-1)/2
~~~

#### `Asymptotics.RateupMeshTransfer.mesh_limit`

~~~lean
theorem mesh_limit {C : Set E} (hC : IsClosed C)
    (D : ℕ→Set E) (hD : ∀ᶠ n in atTop,D n⊆C)
    (hrecover : ∀ y∈C,∀ ε>0,∀ᶠ n in atTop,∃ v∈D n,dist v y<ε)
    {F : E→E→ℝ} (hF : Continuous fun w : E×E ↦ F w.1 w.2)
    (Z X : ℕ→Ω→E) (hZ : TendstoInDistribution Z atTop id (fun _ ↦ P) Q)
    (hX : ∀ n,AEMeasurable (X n) P) (htight : BoundedInProbability P X)
    (hfit : ∀ S>0,∀ ε>0,Tendsto (fun n ↦ P {w | ¬(X n w∈D n ∧
      ∀ v∈D n,‖v‖≤S → F (Z n w) (X n w)≤F (Z n w) v+ε)}) atTop (𝓝 0))
    (b : E→E) (hb : Measurable b)
    (hu : ∀ᵐ z ∂Q,∀ x∈C,(∀ y∈C,F z x≤F z y) → x=b z) :
    TendstoInDistribution X atTop b (fun _ ↦ P) Q
~~~

### Continuation checks

All individual checks used one Lean process, through the mandated
CPU wrapper, nice -n 10, LEAN_NUM_THREADS=1, and a 1200 s timeout.
Representative successful checks (GNU time, peak RSS in KiB):

| Module | seconds | peak RSS KiB |
|---|---:|---:|
| RateupHyperMesh | 4.41 | 2153688 |
| RateupHyperFaceScore | 9.78 | 2264664 |
| RateupHyperLAN | 6.89 | 2185788 |
| RateupHyperProjection | 10.49 | 2173616 |
| RateupHyperFan | 3.28 | 2153372 |
| RateupMeshTransfer | 4.04 | 1828384 |
| RateupHyperMLE | 3.44 | 2205704 |
| RateupSgedHeldGeometry | 2.85 | 2173792 |
| RateupSgedMixedContrast | 7.01 | 1966476 |
| RateupApproxArgmax | 3.58 | 1845004 |
| RateupSgedJoinLimits | 8.56 | 1984676 |
| RateupSgedFastChart | 4.97 | 1962276 |
| RateupSgedHeldFast | 4.33 | 2253980 |
| RateupSgedMark | 6.93 | 1943436 |
| RateupSgedMixedChart | 8.04 | 2057328 |
| RateupSgedReportedMixed | 6.35 | 2241184 |
| RateupSgedVector | 7.55 | 2288912 |
| Final integrated umbrella (17 additional modules) | 14.90 | 1902904 |

Final command (from dev/lean):
`/tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics`
with the 17 new imports temporarily inserted.
**Build completed successfully (10780 jobs), exit 0.**
The umbrella was restored and its git diff is empty. No existing
Lean modules, coverage rows or board entries were modified. No commits.

### Updated ledger

The old eight lean results remain lean. The ten former rate results
are replaced below; the fixed-draw hypergeometric row is now a proved
joint weak law, with the exact face-selection qualification above.

| family | regime (held) | point | status | theorem |
|---|---|---|---|---|
| ged | nu | nu=1/2 | lean | RateupReportedJoint.ged_critical_joint_reported |
| sged | nu+xi | nu=1/2 | lean | RateupReportedJoint.sged_critical_joint_reported |
| sged | mean+nu | nu=1/2 | lean | RateupSgedReportedMixed.held_mean_critical_limit |
| sged | mean+nu | 0<nu<1/2 | lean | RateupSgedReportedMixed.held_mean_subcritical_limit |
| sged | mean+nu+sd | nu=1/2 | lean | RateupSgedHeldFast.held_mean_sd_critical_skew_limit |
| sged | mean+nu+sd | 0<nu<1/2 | lean | RateupSgedHeldFast.held_mean_sd_subcritical_skew_limit |
| sged | mean+nu+xi | nu=1/2 | lean | RateupSgedHeldFast.held_mean_skew_critical_scale_limit; RateupSgedSymmetricScale.held_mean_symmetric_scale_limit |
| sged | mean+nu+xi | 0<nu<1/2 | lean | RateupSgedHeldFast.held_mean_skew_subcritical_scale_limit; RateupSgedSymmetricScale.held_mean_symmetric_scale_limit |
| sged | nu | nu=1/2 | lean | RateupSgedVector.held_shape_critical_limit |
| sged | nu | 0<nu<1/2 | lean | RateupSgedVector.held_shape_subcritical_limit |
| sged | nu+sd | nu=1/2 | lean | RateupSgedReportedMixed.held_sd_critical_limit |
| sged | nu+sd | 0<nu<1/2 | lean | RateupSgedReportedMixed.held_sd_subcritical_limit |
| ged | nu | 0<nu<1/2 | lean | RateupGlobalMLE.ged_joint_global_limit |
| ged | nu+sd | 0<nu<1/2 | lean | RateupGlobalMLE.ged_fixed_width_global_limit |
| sged | nu+sd+xi | 0<nu<1/2 | lean | RateupGlobalMLE.sged_fixed_width_global_limit |
| sged | nu+xi | 0<nu<1/2 | lean | RateupGlobalMLE.sged_joint_global_limit |
| foldnorm | all free | mu=0 | lean | RateupFoldnormProfile.allFree_joint_limit_scaled |
| sn | omega | alpha=0 | lean | RateupSnSigned.held_joint_signed_reported |
| hyper | k | binomial large population face | lean | RateupHyperMLE.irrational_mle_limit; rational_mle_limit; chernoff_atom (m>=2); HyperBinaryFaceLimit.binary_mle_limit (m=1, identifiable mass only) |

Total: 19 row-level limit laws, including ten newly upgraded SGED
rows and one new hypergeometric row. No remaining rate-only
held-SGED row. Exact hypergeometric face-selection probability,
as distinguished from the atom of the limiting chart distribution,
is an additional open assertion.
