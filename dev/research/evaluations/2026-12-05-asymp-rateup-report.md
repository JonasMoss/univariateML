# TASK-680 — Rate and limit upgrades

2026-12-05 · `codex/asymp-rateup` · working tree, no commit

## Scope and status

The target is the conditional asymptotic law of a measurable sequence of
global MLEs (success probability tending to one), in the existing fitted
domains. No existence guarantee is inferred from an asymptotic argmax
theorem. No original Lean source, coverage CSV, board, or existence-family
file is changed.

The critical joint laws and folded-normal physical-coordinate law are
proved. The ten previously consistency-only SGED held slices have an
anisotropic rate theorem on their exact reported chart. For the subcritical
translations, compact functional convergence, finite-dimensional Gaussian
laws (including singular covariance matrices), compact argmax uniqueness,
and an increasing-window argmax limit theorem are proved. The joint-width
subcritical cases require an additional joint process/width-score limit,
not just their now-proved two marginal limits. The skew-normal held-scale
magnitude limit and the higher-order reflected-branch comparison are proved; the final signed distribution transfer remains open.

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
G$u$=\phi(|h_0|)+h_1^2+h_2^2,qquad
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
(cG$u$) drift on a small full chart ball.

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
limit theorem in this increasing-window formulation. For SGED the
held mean-only free coordinate is a pure translation of the kernel
join when sd, ν and ξ are fixed, as the reported transfer proves.
The joint-width rows now have that fast marginal even for an arbitrary
joint global maximizer. The probability law on continuous paths on
the entire line and its almost surely attained global argmax have
not been separately constructed: the definition of the estimator's
limit here is the limit of unique compact-window argmax laws.
The missing joint-width obligation is to augment the compact functional
limit by the regular score and establish block independence in the
limit, then apply the simultaneous estimator linearizations.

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
as the fitted chart shape. These are checked comparison theorems, not
assumptions. The remaining obligation is the joint distribution transfer:
derive the joint scale/score limit, establish negligible probability
of an incorrect nonzero fitted sign, and apply the signed square-root
map (discontinuous only at zero skew score, a Gaussian null set).
No final signed limit is asserted.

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
| Final integrated umbrella build (all 24 new modules) | 21.29 | 1765316 |

Final integrated build: **Build completed successfully (10586 jobs).**
Temporary imports were removed and `git diff --exit-code dev/lean/Asymptotics.lean`
was clean. The new source files contained no `sorry`, `admit`, `axiom`
or `native_decide`. Existing long-line and style lint warnings are
replayed by the umbrella; no errors. No other build or package update
was run. No commit was made.

## Coverage ledger

Here **lean** denotes a proved limit law for the row (for the scalar
subcritical cases the law is specified by the weak limit of unique
Gaussian compact-window maximizers); **rate** denotes a proved rate
without the complete requested limit. The joint subcritical rows have
both marginal limits but are deliberately not marked lean.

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
| ged | nu | 0<nu<1/2 | rate | RateupSubcriticalArgmax.ged_joint_location_argmax_limit; existing joint_reported_sd_clt; joint dependence open |
| ged | nu+sd | 0<nu<1/2 | lean | RateupSubcriticalArgmax.ged_location_argmax_limit |
| sged | nu+sd+xi | 0<nu<1/2 | lean | RateupSubcriticalArgmax.sged_held_mean_subcritical_limit |
| sged | nu+xi | 0<nu<1/2 | rate | RateupSubcriticalArgmax.sged_joint_join_argmax_limit; existing scale marginal; joint dependence open |
| foldnorm | all free | mu=0 | lean | RateupFoldnormProfile.allFree_joint_limit_scaled |
| sn | omega | alpha=0 | rate | RateupSnHeldMagnitude.held_shape_magnitude_limit; RateupSnOddExpansion.odd_score_linearization and reflected_maximum_sign; signed transfer open |

Five complete limit-law upgrades and ten new rate upgrades; three
previously rate-only joint/signed rows retain that status with
additional marginal results. The ledger describes checked statements,
not an assertion that the remaining joint or signed obligations have
been proved.
