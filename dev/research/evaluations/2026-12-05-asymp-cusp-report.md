# TASK-673 — GED / SGED critical and subcritical cusp asymptotics

2026-12-05 · branch `codex/asymp-cusp` · working copy, no commit

## Scope correction

The ledger contains 36 rows (18 per point type), but only 18 are actually
held-shape rows. Nine per point type have shape in the **free** set. Both
fitted domains restrict estimated shape to ν ≥ 1, as the dossiers and
the pre-existing regular-family charts specify. A fitted subunit truth
in those nine regimes is incompatible, not a further nonregular
interior MLE problem. The unrestricted all-free family is not a
workaround: the dossiers record the small-shape likelihood spike. The
two new `subunit_truth_not_mem` theorems prove domain exclusion in the
actual reported coordinates. No coverage CSV was edited (the task
requires new files only and coordinator integration).

For SGED, in particular, the reported mean is not the join. Write the
shape ν, skew ξ, left fraction w = 1/(1+ξ²), total kernel width B,
and half-moment M₁(ν). The reported standard deviation is
σ = B sdFactor(ν,w) and the reported mean is the join plus M₁(ν)B(1−2w).
The exact identities in `CuspReportedCoordinates.lean` prove
\(\mathrm{join}=\mu-k(\nu,\xi)\sigma\), where \(k=M_1(1-2w)/\mathrm{sdFactor}\),
and that \(k\ne0\) at positive nonsymmetric skew. With both shapes held,
the difference in reported means equals the difference of joins plus
\(k\) times the difference in reported standard deviations. In
particular the fast location coordinate is the join, or the appropriate
linear combination of reported coordinates; a free reported mean cannot
generally have the fast join rate if scale is free. Holding the mean can
also transfer a moving cusp to a free scale or skew coordinate. The
blanket diagonal mixed-rate claim in the task therefore is not correct
in the reported SGED chart. The mean-only slice with both shapes and sd
held is a pure translation and does have the predicted location rate.

## Approach

The fixed-width positive-shape law and existence-chart formulas were
reused, not copied into a different model. GED uses `GedSubunit` and
`Ged.finLogLikelihood_eq` (from `UnivariateML.TwoPieceGED.kernelLogLik`);
SGED uses `SgedKernel` and `SgedSubunit` (the `AE4SGED` / TwoPieceSGED
kernel chart). The old entire-shape-domain envelopes require shape ≥ 1,
so those theorem statements cannot simply be applied to a subunit
truth. For a fixed-width, held-shape translation there is just
the location/join escape. A positive-mass fixed interval supplies an
explicit negative-loss envelope tending to minus infinity as the join
escapes. The peak is an integrable constant on every compact
translation set. Strict population comparison and compact Wald then give
global consistency.

For subcritical ν, the squared log-contrast increment over Lebesgue
measure of the two-piece power kernel is *exactly* the unit-displacement
integral times \(h^{2\nu+1}\). The unit-displacement integral is finite:
the central part is continuous and compact, the far-tail derivative
is bounded by ν x^(ν−1), and 2ν−2 < −1. Translation and the bounded true
density give a uniform second moment inequality for all pairs of
alternate joins. The lower squared Hellinger bound comes from an
interval of length h/2 adjacent to the true join; the root-density
difference is bounded below by a positive multiple of h^ν. Normalization
and the inequality KL ≥ H² give a two-sided population power margin.
In one dimension, the new second-moment Kolmogorov–Chentsov chaining
uses exponent 2ν+1 > 1. It supplies a shell supremum bound and the
dyadic peeling proof yields \(n|\hat m-m_0|^{2\nu+1}=O_P(1)\)
without requiring the score to be square-integrable or assuming that
the MLE solves a score equation.

At the critical point, the left/right square-root-power increment has
a logarithmic bulk window. On h ≤ x, its square is between h²/(9x)
and h²/(4x). In the crossing window of length 2h it is at most h.
With positive continuous true density near the join, the bulk
window provides a two-sided lower order \(h^2\log(d/h)\); splitting
at h and 1 and using the probability density bound gives a full
upper order \(h^2(1+\log(1/h))\). This follows the window philosophy of
`Edge.General`, not its one-sided endpoint score equation. The
endpoint local-curvature and clearance lemmas are not directly
applicable: a location cusp is crossed by many observations, and at
subunit shape an exact MLE can land at a data knot where the usual
location derivative is undefined.

The critical rate proof uses the increasing local gauge
\(\phi(h)=h^2(1-\log h)\) on [0,1], with \(\phi(0)=0\). The shell-index
modulus is weakened to exponent 3/2 on the unit interval, retaining
the exact gauge in the radius. Normalization gives
\(E\Delta\le-\tfrac14 E\Delta^2\) for sufficiently small uniformly
bounded contrasts. The lower window dominates \(\phi\) on a smaller
radius. Monotone-gauge peeling therefore proves
\(n\phi(|\hat m-m_0|)=O_P(1)\); consistency converts this into
\(\sqrt{n\log n}(\hat m-m_0)=O_P(1)\). No Gaussian limit is inferred
from the rate alone.

For fixed-shape GED and fixed-shape, fixed-skew SGED with joint
location/scale estimation, the exact finite-sample location ordering
is invariant under a positive common width multiplier. Thus the
location component of **any** joint maximizer also maximizes the
fixed-true-width location criterion, without assuming a consistent
nuisance estimate or differentiability at a data knot. The rate and
shell bound give a profile likelihood improvement \(O_P(1)\). Exact
stationarity in the positive scale alone gives the power-mean
formula; subtracting the oracle estimator with the join fixed changes
the normalized power-width score by the profile improvement divided
by \(\sqrt n\). The ordinary i.i.d. CLT and scalar delta method thus
give the scale's marginal Gaussian limit, for **both** critical and
subcritical shapes. This avoids a mixed-rate Hessian approximation
at a nonsmooth location MLE.

## New modules

| Module | New mathematical content |
|---|---|
| CuspInfiniteInformation | Nonintegrability of the squared one-sided score by positive continuous density and the power integral criterion. Actual GED and SGED location/join scores are not in L². |
| CuspReportedCoordinates | Incompatible free-shape truth exclusion, exact SGED reported mean–join identity, offset nonzero away from symmetry. |
| CuspPowerIncrements | Unit-displacement integrability, exact Lebesgue scaling, uniform bounded-density weighted L² modulus and actual GED/SGED log-contrast instances. |
| CuspHellinger, CuspHellingerUpper | Lower and upper squared Hellinger modulus, KL ≥ H², two-sided drift; positive-shape reflection. |
| CuspChaining | Arbitrary exponent second-moment Kolmogorov–Chentsov; scalar shell tail; power-rate peeling. |
| CuspCriticalWindow | Crossing and bulk window bounds, translated two-piece upper and both directional lower moments for the actual critical likelihoods. |
| CuspCriticalRateTools, CuspCriticalShell, CuspCriticalMean | Monotone-gauge peeling, critical gauge properties and shell modulus, root-log-n conversion, mean bound by normalization. |
| CuspLikelihoodGain, CuspRateTransfer | O_P(1) maximized profile gain; vanishing normalized gain and root-n negligible fast errors. |
| GedFixedCuspProfile, GedSubcriticalRate, CuspCriticalFamilies | Actual scalar and projected joint GED rates, projected scalar SGED critical rate, held-mean reported SGED transfer. |
| GedCuspNuisance | Exact positive-shape log-width score moments, common-scale score CLT and joint-estimated reported-sd marginal CLT. |
| SgedPositiveShapeConsistency, SgedSubcriticalRate | Positive-shape law domination, integrability, identifiability, population gap, fixed-width join confinement and consistency, subcritical rate and reported mean transfer. |
| SgedFixedSkewCuspProfile, SgedFixedSkewCuspNuisance, SgedFixedSkewCuspReported | Exact fixed-skew common-width profile, join rate and marginal scale CLT, reported-coordinate transfer and rank-one root-n limit. |

## GED: theorem statements

The statements below are copied from the new source files. Throughout,
the sample has the actual true law and m is a measurable estimator
sequence. MaximizesInProbability assumes exact global maximization
with probability tending to one, not a selected stationary point.
The power-rate conclusion is equivalent to boundedness in probability
of \(n^{1/(2\nu+1)}\) times the centered location.

All in namespace Asymptotics.GedSubunit.

~~~lean
theorem location_score_not_memLp {p : Parameter} (hp : p ∈ domain) (hv : p.2.2 ≤ 1/2) :
    ¬ MemLp (locationScore p) 2 (law p)
~~~

~~~lean
theorem location_critical_rate {p : Parameter} (hp : p∈domain) (hv : p.2.2=1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) univ m) :
    Consistent P m.estimate p.1 ∧
    BoundedInProbability P (fun n ω ↦ sqrt ((n:ℝ)*log n)*(m.estimate n ω-p.1))
~~~

~~~lean
theorem location_subcritical_rate {p : Parameter} (hp : p∈domain)
    (hv : p.2.2<1/2) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) univ m) :
    Consistent P m.estimate p.1 ∧
    ∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {ω | M<(n:ℝ)*|m.estimate n ω-p.1|^(2*p.2.2+1)} < η
~~~

~~~lean
theorem joint_location_critical_rate {p : Parameter} (hp : p∈domain) (hv : p.2.2=1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (fun x q ↦ logDensity x (q.1,q.2,p.2.2))
      {q | 0<q.2} m) :
    Consistent P (fun n ω ↦ (m.estimate n ω).1) p.1 ∧
    BoundedInProbability P (fun n ω ↦ sqrt ((n:ℝ)*log n)*((m.estimate n ω).1-p.1))
~~~

~~~lean
theorem joint_location_subcritical_rate {p : Parameter} (hp : p∈domain)
    (hv : p.2.2<1/2) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (fun x q ↦ logDensity x (q.1,q.2,p.2.2))
      {q | 0<q.2} m) :
    Consistent P (fun n ω ↦ (m.estimate n ω).1) p.1 ∧
    ∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {ω | M<(n:ℝ)*|(m.estimate n ω).1-p.1|^(2*p.2.2+1)} < η
~~~

~~~lean
theorem joint_reported_sd_clt {p : Parameter} (hp : p∈domain) (hv : p.2.2≤1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (fun x q ↦ logDensity x (q.1,q.2,p.2.2))
      {q | 0<q.2} m) :
    let σ := p.2.1*UnivariateML.Ged.sdFactor p.2.2
    TendstoInDistribution (fun (n:ℕ) w ↦ sqrt (n:ℝ)*
      ((m.estimate n w).2*UnivariateML.Ged.sdFactor p.2.2-σ)) atTop id (fun _ ↦ P)
      (gaussianReal 0 (σ^2/p.2.2).toNNReal)
~~~

### GED information and escapes

For positive held shape, logWidthScore_moments proves centered
log-width score \(\nu(|X-\mu|/b)^\nu-1\) has finite second moment ν.
Thus the ordinary nuisance information in reported standard-deviation
coordinates is \(I_{\sigma\sigma}=\nu/\sigma^2\), irrespective of the
cusp's infinite location information. The marginal scale law above is
proved, not a conjectural Hessian inverse. The mean-only scale-held
slice is exactly the reported mean because the positive-shape
standard deviation is \(b\sqrt{\Gamma(3/\nu)/\Gamma(1/\nu)}\).

For reference, the *analytic expected* critical information coefficient
in the fast location experiment is \(f(\mu_0)/(4b)\), equal to
\(1/(16b^2)\) at ν=1/2 (the normalization uses \(\sqrt{n\log n}\)).
This coefficient and the Gaussian location limit have not been proved
in Lean by the order-of-magnitude window bounds.

Escape analysis: with b,ν held the sole escape is |μ|→∞, with
the pre-existing GedSubunit.location_confines indicator envelope
\(K-1_{[-1,1]}R^\nu\); choose R so its expected score is strictly below
truth. With b free and ν held, joint location ordering is independent
of b, and the scale stationarity formula fixes the positive multiplier.
The existing finite-sample existence library identifies constant-data
collapse and the exact positive residual-power profile
(TwoPieceGED.kernelLogLik_eq, Ged.heldLocation).
The new convergence proof needs neither an all-free-shape uniform
envelope nor a presumed finite optimum on every sample. Shape→0 or
∞ is unreachable at held ν; free shape under the actual fitted bound
cannot be at either targeted truth.

## SGED: theorem statements

In namespace Asymptotics.SgedSubunit:

~~~lean
theorem join_score_not_memLp {p : Parameter} (hp : p ∈ domain) (hv : p.1 ≤ 1/2) :
    ¬ MemLp (joinScore p) 2 (law p)
~~~

~~~lean
theorem join_critical_rate {p : Parameter} (hp : p∈domain) (hv : p.1=1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) univ m) :
    Consistent P m.estimate p.2.1 ∧
    BoundedInProbability P (fun n ω ↦ sqrt ((n:ℝ)*log n)*(m.estimate n ω-p.2.1))
~~~

~~~lean
theorem join_subcritical_rate {p : Parameter} (hp : p∈domain)
    (hv : p.1<1/2) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) univ m) :
    Consistent P m.estimate p.2.1 ∧
    ∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {ω | M<(n:ℝ)*|m.estimate n ω-p.2.1|^(2*p.1+1)} < η
~~~

~~~lean
theorem joint_join_critical_rate {p : Parameter} (hp : p∈domain) (hv : p.1=1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (scaledCriterion p) {q | 0<q.2} m) :
    Consistent P (fun n w ↦ (m.estimate n w).1) p.2.1 ∧
    BoundedInProbability P (fun n w ↦ sqrt ((n:ℝ)*log n)*((m.estimate n w).1-p.2.1))
~~~

~~~lean
theorem joint_join_subcritical_rate {p : Parameter} (hp : p∈domain) (hv : p.1<1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (scaledCriterion p) {q | 0<q.2} m) :
    Consistent P (fun n w ↦ (m.estimate n w).1) p.2.1 ∧
    ∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {w | M<(n:ℝ)*|(m.estimate n w).1-p.2.1|^(2*p.1+1)}<η
~~~

~~~lean
theorem joint_multiplier_clt {p : Parameter} (hp : p∈domain) (hv : p.1≤1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (scaledCriterion p) {q | 0<q.2} m) :
    TendstoInDistribution (fun (n:ℕ) w ↦ sqrt (n:ℝ)*((m.estimate n w).2-1))
      atTop id (fun _ ↦ P) (gaussianReal 0 (1/p.1).toNNReal)
~~~

In namespace Asymptotics.SgedRegular, the actual reported-coordinate slices:

~~~lean
theorem held_mean_critical_rate {p : V}
    (hσ : 0<p 1) (hv2 : p 2=1/2) (hξ : 0<p 3)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample
      (fun x t ↦ logDensity x (WithLp.toLp 2 ![t,p 1,p 2,p 3])) univ m) :
    Consistent P m.estimate (p 0) ∧
    BoundedInProbability P (fun n ω ↦ sqrt ((n:ℝ)*log n)*(m.estimate n ω-p 0))
~~~

~~~lean
theorem held_mean_subcritical_rate {p : V}
    (hσ : 0<p 1) (hv : 0<p 2) (hv2 : p 2<1/2) (hξ : 0<p 3)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample
      (fun x t ↦ logDensity x (WithLp.toLp 2 ![t,p 1,p 2,p 3])) univ m) :
    Consistent P m.estimate (p 0) ∧
    ∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {ω | M<(n:ℝ)*|m.estimate n ω-p 0|^(2*p 2+1)} < η
~~~

~~~lean
theorem fixed_skew_critical_join_rate {p : V} (hσ : 0<p 1) (hv : p 2=1/2)
    (hξ : 0<p 3) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample
      (fun x q ↦ logDensity x (WithLp.toLp 2 ![q.1,q.2,p 2,p 3])) {q | 0<q.2} m) :
    BoundedInProbability P (fun (n:ℕ) w ↦ sqrt ((n:ℝ)*log n)*
      ((m.estimate n w).1-p 0-joinOffset (p 2) (p 3)*((m.estimate n w).2-p 1)))
~~~

~~~lean
theorem fixed_skew_subcritical_join_rate {p : V} (hσ : 0<p 1) (hv : 0<p 2)
    (hv2 : p 2<1/2) (hξ : 0<p 3)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample
      (fun x q ↦ logDensity x (WithLp.toLp 2 ![q.1,q.2,p 2,p 3])) {q | 0<q.2} m) :
    ∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {w | M<(n:ℝ)*|(m.estimate n w).1-p 0-
        joinOffset (p 2) (p 3)*((m.estimate n w).2-p 1)|^(2*p 2+1)}<η
~~~

~~~lean
theorem fixed_skew_reported_rootN_joint {p : V} (hσ : 0<p 1) (hv : 0<p 2)
    (hv2 : p 2≤1/2) (hξ : 0<p 3)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample
      (fun x q ↦ logDensity x (WithLp.toLp 2 ![q.1,q.2,p 2,p 3])) {q | 0<q.2} m) :
    TendstoInDistribution (fun (n:ℕ) w ↦
      (sqrt (n:ℝ)*((m.estimate n w).1-p 0),sqrt (n:ℝ)*((m.estimate n w).2-p 1)))
      atTop (fun z : ℝ ↦ (joinOffset (p 2) (p 3)*p 1*z,p 1*z))
      (fun _ ↦ P) (gaussianReal 0 (1/p 2).toNNReal)
~~~

### SGED information and escapes

In positive-shape kernel coordinates (join m, left width l, right
width r), the location/join score has infinite information. The
analytic critical fast coefficient is
\(f(m_0)(1/l+1/r)/8\), not the finite Hessian inverse. The exact
marginal common-width result at fixed skew has information ν in
log-scale; in reported σ it is ν/σ². logMultiplierScore_moments
proves this by the full signed-law power-loss moment identity:
\(E L^k=\Gamma((k\nu+1)/\nu)/\Gamma(1/\nu)\) for integer k≥0.

For all-free widths at fixed join and shape, the expected *analytic*
finite nuisance matrix (not formalized here) is
\[
I_{ll}=(\nu+1)/(l(l+r))-1/(l+r)^2,\quad
I_{rr}=(\nu+1)/(r(l+r))-1/(l+r)^2,\quad
I_{lr}=-1/(l+r)^2.
\]
Its restriction must be pulled back on the tangent space keeping
the join fixed. In the reported chart the fast tangent is governed
by \(dm=d\mu-k\,d\sigma-\sigma k_\xi\,d\xi\). At fixed skew and free
mean/sd, the root-n pair is therefore rank one with covariance
\(\sigma^2\nu^{-1}(k,1)^T(k,1)\), not independent mean and sd.
The fast contrast is \(\Delta\mu-k\Delta\sigma\).
For the mean-only slice k and σ are fixed, so the location theorem
transfers by exact translation.

Escape analysis: SgedPositiveShapeConsistency re-proves the
domination by a GED with total width, at cost log 2 in the log peak,
for every positive shape. The pointwise loss of the wider symmetric
GED is a lower bound on two-piece loss. This supplies integrability
and the same fixed-interval confinement for pure translations,
with \(B=l+r\). Compact strict separation follows from the unique
mode and both side-power shapes. With skew held and mean/sd free,
the common scale ordering and positive width profile handle the
two joint free directions without assuming a regular Hessian.
With skew free, the individual side-width collapses lead to the
translated half-family escape, while total-width collapse, divergence
and join escape also need uniform population-margin envelopes.
The old SgedKernelConfine requires shape ≥1 and does not cover
the held subunit model. The positive-shape integrability transfer
here helps that extension but does not establish all the free-skew
global confinement bounds.

## Coverage ledger (all 36 source rows)

Each line below corresponds to two rows in coverage.csv, one at the
critical point and one in the subcritical interval. Regimes are named
by the **held** coordinates, exactly as in the CSV.

- **R**: consistency and the fast rate proved, not the fast limit law.
- **R+N**: R plus a proved nuisance marginal Gaussian limit.
- **R*+N**: corrected fast contrast rate and joint root-n reported
  coordinate limit; the literal diagonal prediction is false away
  from symmetric skew.
- **X**: fitted parameter-domain incompatibility proved; reclassify
  rather than count as an asymptotic limit result.
- **O**: open, including the requisite full held-slice rate.

| Family | Regime | Critical ν=1/2 | Subcritical 0<ν<1/2 |
|---|---|---|---|
| ged | all free | X | X |
| ged | nu | R+N | R+N |
| ged | nu+sd | R | R |
| ged | sd | X | X |
| sged | all free | X | X |
| sged | mean | X | X |
| sged | mean+nu | O | O |
| sged | mean+nu+sd | O | O |
| sged | mean+nu+xi | O | O |
| sged | mean+sd | X | X |
| sged | mean+xi | X | X |
| sged | nu | O | O |
| sged | nu+sd | O | O |
| sged | nu+sd+xi | R | R |
| sged | nu+xi | R*+N | R*+N |
| sged | sd | X | X |
| sged | sd+xi | X | X |
| sged | xi | X | X |

Totals: six literal rate-level rows, two corrected rate-level rows,
eighteen incompatible rows, ten open valid held-shape rows. Zero
fast-location limit-law closures. The nuisance CLTs are genuine
limit-law results but are not the entire predicted mixed-rate limit.

## Remaining proof obligations

**Critical GED and fixed-skew SGED.** The logarithmic window is proved
at the two-sided comparison level, not as an exact asymptotic
equivalent. To obtain the Gaussian experiment one must prove the
normalized signed truncated-score covariance equivalent, Lindeberg
and the uniform likelihood expansion on bounded local index sets,
including observations crossing the join. The endpoint clearance
and smooth stationary-point arguments cannot be reused as-is because
the join is interior and a global maximizer need not be differentiable.
The rate and gain lemmas already supply tightness of the maximizing
index; an experiment-to-argmax transfer is still needed. Independence
from the finite nuisance limit requires a joint score/contrast limit
with vanishing normalized cross covariance; the established marginal
scale CLTs alone do not imply it.

**Subcritical GED and fixed-skew SGED.** The rate and two-sided
Hellinger order are proved. The exact limiting covariance of the
rescaled log contrasts (not just their Lebesgue scaling), the
triangular-array finite-dimensional CLT, fractional Brownian motion
construction/identification, functional convergence of the
likelihood on compact index intervals and almost-sure uniqueness of
the limiting argmax remain open. The new scalar second-moment
chaining addresses the modulus bounds but is not itself a functional
weak convergence or argmax theorem. Independence of the finite
nuisance Gaussian requires joint convergence as above.

**SGED remaining held slices.** Held mean and free skew or scale
are curved restrictions on the kernel join. The derivative of that
restriction must be separated into directions moving the join
and directions preserving it. In particular with mean and skew held
and only sd free, the symmetric case is an ordinary scale problem,
whereas in the nonsymmetric case sd moves the cusp. Holding mean and
sd while varying skew also moves the cusp. The free-mean/free-skew
cases require a multidimensional uniform contrast bound with different
rates along the join and width directions; the scalar shell theorem
does not establish this. There is no exact common-scale profiling
identity when the width ratio is estimated. In addition the positive
shape confinement extension for free skew needs both individual
side-width collapse envelopes, including their interaction with total
width and join escape. These are missing and are not inserted as
hypotheses of putative full-family limit theorems. Consequently no
rate claim is made for the ten open rows.

All actual MLE theorems use the existing IIDSample, measurable
estimator and MaximizesInProbability contracts. They do not prove
existence or uniqueness of a finite-sample global maximizer for
every sample. No hypotheses asserting the desired consistency,
rate, LAN, or CLT are hidden in the reported family conclusions.

## Validation

Twenty-one new Lean modules, 5,008 lines in total, largest 703 lines.
No sorry, admit, axiom or native_decide tokens in these modules.
No C++/R/JS builds and no changes to the existence library.

Selected final individual Lean check measurements (wall time /
maximum RSS, as reported by GNU time; KiB):

| Module | Seconds | Peak RSS (KiB) |
|---|---:|---:|
| CuspChaining | 7.24 | 1884384 |
| CuspCriticalWindow | 16.57 | 1956032 |
| CuspCriticalRateTools | 5.23 | 1856680 |
| CuspCriticalShell | 8.77 | 1814308 |
| CuspCriticalMean | 2.57 | 1822044 |
| CuspHellingerUpper | 4.60 | 1847424 |
| CuspLikelihoodGain | 2.87 | 1814316 |
| CuspRateTransfer | 6.24 | 1814532 |
| GedCuspNuisance | 4.37 | 1881932 |
| SgedPositiveShapeConsistency | 4.70 | 1870200 |
| SgedFixedSkewCuspNuisance | 3.32 | 1888932 |
| SgedFixedSkewCuspReported | 2.85 | 1870996 |

The final umbrella build imported the three terminal modules
CuspInfiniteInformation, CuspHellingerUpper and
SgedFixedSkewCuspReported, covering all 21 modules transitively.
The preceding incremental integration attempts exposed elaboration
and import-interface problems; these were corrected rather than
accepted as proof hypotheses.

Final command, run from dev/lean with one Lean thread and CPU gate:

    /usr/bin/time -f '%e s %M KB' timeout 1200 /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics

Result: **Build completed successfully (10052 jobs)**; exit 0,
12.89 seconds wall time, peak RSS 1,586,140 KiB. These are incremental
build measurements, not a clean Mathlib build.

The temporary umbrella imports were removed after the build.
Both the requested umbrella diff check and the full tracked-file
diff check passed. Only the 21 new modules and this report remain
untracked. No commit or board edit was made.

## Continuation after the checkpoint (merged master c71151a7)

The first-pass validation above describes the checkpoint 387ce780.
The subsequent master merge added positive-shape SGED confinement
and several regular/subunit modules that overlap the checkpoint's
positive-shape observations. The continuation reuses the shared
SgedSubunitConsistency and SgedSubunitConfine rather than defining
the same theorems twice. The checkpoint's strict **full-parameter**
identifiability/expected log-likelihood separation is now reused
from SgedFixedShapeConsistency (joint_integral_logDensity_lt),
distinct from the master's fixed-translation separation.

The continuation's additional confinement route is the full
fixed-shape kernel domain: total width collapse, total width
divergence, unbounded join, and both individual side-width
collapses. It uses the pre-existing fixed_confines theorem (two
separated positive-mass sets at small total width, constant peak
at large width, fixed-interval negative-loss envelope at large
join, and tail indicators for individual collapsing sides).
The full positive-shape strict KL separation and continuity
on this compact set yield consistency of all estimators
competitive with the truth, even when restricted to an arbitrary
held subset of the actual reported chart. The positive chart
inverse and continuity are proved directly; no shape-at-least-one
hypothesis is used.

The subcritical magnification proof uses the exact scaling of both
contrasts under the same integration variable, and dominated
convergence against the continuous true density at the join.
The limiting covariance has the fractional Brownian form from
polarization of the exact translation-invariant Lebesgue
squared-norm scaling; no Gaussian-process limit is implied by
this deterministic statement alone.

For the critical coefficient, the bulk secant lower bound
is sharpened to the derivative coefficient by taking the bulk
window to start at Kh (K arbitrarily large), while keeping the
near-join and distant contributions of order h². The positive
side log integral has coefficient f(m)/4. Reflection proves
the negative side result and the cross product, supported only
on the crossing window, contributes O(h²). This sharpens the
checkpoint's logarithmic comparison to an exact equivalent,
including translated centers at distance order h.

## Continuation results: local experiments and limits

The critical exact equivalent is
\(E(\Delta_s-\Delta_t)^2/(h^2\log(1/h))\to
 (a^2+b^2)f(m)(s-t)^2/4\).
Here \(a,b\) are the left and right inverse widths to the power ν.
Since \(nh_n^2\log(1/h_n)\to1/2\) at
\(h_n=1/\sqrt{n\log n}\), the LAN information is
\(J=(a^2+b^2)f(m)/8\). In GED they are equal to σ-kernel-width
to the power −ν. In SGED they are the actual side widths to the
power −ν. The Gaussian MLE variance is \(1/J\) in the fast
coordinate. This is finite *rescaled* information, not the
classical infinite location Fisher information.

The likelihood normalization identity and a uniform small-contrast
bound give the limiting drift −Jt²/2. Triangular-array Lindeberg
for the bounded vanishing contrasts gives the scalar Gaussian
limit. Polarization gives a rank-one centered covariance limit;
the residual from t times the unit-index contrast tends to zero
in L², and the local second-moment modulus plus chaining and finite
nets upgrades this to a uniform remainder on compact intervals.
The deterministic drift is uniform there too. A quadratic
argmax comparison uses the already-proved tightness of the actual
maximizer, comparison at the random quadratic maximizer, and the
strict quadratic gap. This establishes the location MLE limit
without requiring a score equation or excluding data knots.

For the subcritical local experiment, the positive constant is the
Lebesgue squared norm of the unit displacement of the two-piece
power kernel times the true density at the join. Polarization
gives covariance proportional to
\((|s|^{2ν+1}+|t|^{2ν+1}-|s-t|^{2ν+1})/2\).
The drift is minus half the diagonal. Every finite linear
projection with strictly positive limiting variance is proved
Gaussian with the corresponding projected mean and variance.
These are local log-likelihood results, not a Gaussian MLE claim
at subcritical shape.

The following statements are copied from the checked Lean modules.
The namespaces identify the actual family and parameterization.

### CuspCriticalReportedLimit

~~~lean
theorem location_critical_mle_limit {p : Parameter} (hp : p∈domain) (hv : p.2.2=1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) univ m) :
    TendstoInDistribution (fun n w ↦ Endpoint.criticalRate n*(m.estimate n w-p.1))
      atTop (fun z : ℝ ↦ z/locationCriticalI p 1) (fun _ ↦ P) (gaussianReal 0 (locationCriticalI p 1).toNNReal)
~~~

~~~lean
theorem joint_location_critical_mle_limit {p : Parameter} (hp : p∈domain) (hv : p.2.2=1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (fun x q ↦ logDensity x (q.1,q.2,p.2.2)) {q | 0<q.2} m) :
    TendstoInDistribution (fun n w ↦ Endpoint.criticalRate n*((m.estimate n w).1-p.1))
      atTop (fun z : ℝ ↦ z/locationCriticalI p 1) (fun _ ↦ P) (gaussianReal 0 (locationCriticalI p 1).toNNReal)
~~~

~~~lean
theorem join_critical_mle_limit {p : Parameter} (hp : p∈domain) (hv : p.1=1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) univ m) :
    TendstoInDistribution (fun n w ↦ Endpoint.criticalRate n*(m.estimate n w-p.2.1))
      atTop (fun z : ℝ ↦ z/joinCriticalI p 1) (fun _ ↦ P) (gaussianReal 0 (joinCriticalI p 1).toNNReal)
~~~

~~~lean
theorem joint_join_critical_mle_limit {p : Parameter} (hp : p∈domain) (hv : p.1=1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (scaledCriterion p) {q | 0<q.2} m) :
    TendstoInDistribution (fun n w ↦ Endpoint.criticalRate n*((m.estimate n w).1-p.2.1))
      atTop (fun z : ℝ ↦ z/joinCriticalI p 1) (fun _ ↦ P) (gaussianReal 0 (joinCriticalI p 1).toNNReal)
~~~

~~~lean
theorem held_mean_critical_mle_limit {p : V}
    (hσ : 0<p 1) (hv2 : p 2=1/2) (hξ : 0<p 3)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample
      (fun x t ↦ logDensity x (WithLp.toLp 2 ![t,p 1,p 2,p 3])) univ m) :
    TendstoInDistribution (fun n w ↦ Endpoint.criticalRate n*(m.estimate n w-p 0))
      atTop (fun z : ℝ ↦ z/SgedSubunit.joinCriticalI (chart p) 1)
      (fun _ ↦ P) (gaussianReal 0 (SgedSubunit.joinCriticalI (chart p) 1).toNNReal)
~~~

~~~lean
theorem fixed_skew_critical_join_limit {p : V} (hσ : 0<p 1) (hv : p 2=1/2)
    (hξ : 0<p 3) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample
      (fun x q ↦ logDensity x (WithLp.toLp 2 ![q.1,q.2,p 2,p 3])) {q | 0<q.2} m) :
    TendstoInDistribution (fun n w ↦ Endpoint.criticalRate n*
      ((m.estimate n w).1-p 0-joinOffset (p 2) (p 3)*((m.estimate n w).2-p 1)))
      atTop (fun z : ℝ ↦ z/SgedSubunit.joinCriticalI (chart p) 1)
      (fun _ ↦ P) (gaussianReal 0 (SgedSubunit.joinCriticalI (chart p) 1).toNNReal)
~~~


### CuspSubcriticalFDD

~~~lean
theorem location_subcritical_finite_projection {p : Parameter} (hp : p∈domain) (hv : p.2.2<1/2)
    (τ a : ι→ℝ) {I : ℝ} (hI : 0<I)
    (hIC : I=∑ s,∑ t,a s*a t*locationSubcriticalCov p (τ s) (τ t))
    (sample : IIDSample P (law p)) :
    TendstoInDistribution (fun n w ↦ ∑ t,a t*(∑ i ∈ Finset.range n,
      (logDensity (sample.obs i w) (p.1+subcriticalStep p.2.2 n*τ t,p.2.1,p.2.2)-logDensity (sample.obs i w) p)))
      atTop (fun z : ℝ ↦ z-(∑ t,a t*locationSubcriticalCov p (τ t) (τ t))/2)
      (fun _ ↦ P) (gaussianReal 0 I.toNNReal)
~~~

~~~lean
theorem join_subcritical_finite_projection {p : Parameter} (hp : p∈domain) (hv : p.1<1/2)
    (τ a : ι→ℝ) {I : ℝ} (hI : 0<I)
    (hIC : I=∑ s,∑ t,a s*a t*joinSubcriticalCov p (τ s) (τ t))
    (sample : IIDSample P (law p)) :
    TendstoInDistribution (fun n w ↦ ∑ t,a t*(∑ i ∈ Finset.range n,
      (logDensity (sample.obs i w) (p.1,p.2.1+subcriticalStep p.1 n*τ t,p.2.2.1,p.2.2.2)-logDensity (sample.obs i w) p)))
      atTop (fun z : ℝ ↦ z-(∑ t,a t*joinSubcriticalCov p (τ t) (τ t))/2)
      (fun _ ↦ P) (gaussianReal 0 I.toNNReal)
~~~


### SgedCuspHeldConsistency

~~~lean
theorem fixed_shape_held_consistent {p : V} (hp : p ∈ positiveFixedDomain (p 2))
    {D : Set V} (hD : D ⊆ positiveFixedDomain (p 2)) (hpD : p∈D)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity D m) : Consistent P m.estimate p
~~~


### SgedCuspWidthInformation

~~~lean
theorem widthScore_moments {p : Parameter} (hp : p∈domain) (left : Bool) :
    MemLp (widthScore p left) 2 (law p) ∧
    (∫ x,widthScore p left x ∂law p)=0 ∧
    (∫ x,widthScore p left x^2 ∂law p)=
      (p.1+1)/(sideWidth left p*width p)-(width p)⁻¹^2
~~~

~~~lean
theorem widthScore_cross {p : Parameter} (hp : p∈domain) :
    (∫ x,widthScore p true x*widthScore p false x ∂law p)= -(width p)⁻¹^2
~~~


### CuspFamilyOrthogonality

~~~lean
theorem location_critical_orthogonal {p : Parameter} (hp : p∈domain) (hv : p.2.2=1/2)
    (S : ℝ→ℝ) (hS : MemLp S 2 (law p)) :
    Tendsto (fun n : ℕ ↦ ∫ x,|sqrt (n:ℝ)*(logDensity x (p.1+criticalStep n,p.2.1,p.2.2)-logDensity x p)*S x| ∂law p)
      atTop (𝓝 0)
~~~

~~~lean
theorem location_subcritical_orthogonal {p : Parameter} (hp : p∈domain) (hv : p.2.2<1/2)
    (S : ℝ→ℝ) (hS : MemLp S 2 (law p)) :
    Tendsto (fun n : ℕ ↦ ∫ x,|sqrt (n:ℝ)*(logDensity x (p.1+subcriticalStep p.2.2 n,p.2.1,p.2.2)-logDensity x p)*S x| ∂law p)
      atTop (𝓝 0)
~~~

~~~lean
theorem join_critical_orthogonal {p : Parameter} (hp : p∈domain) (hv : p.1=1/2)
    (S : ℝ→ℝ) (hS : MemLp S 2 (law p)) :
    Tendsto (fun n : ℕ ↦ ∫ x,|sqrt (n:ℝ)*(logDensity x (p.1,p.2.1+criticalStep n,p.2.2.1,p.2.2.2)-logDensity x p)*S x| ∂law p)
      atTop (𝓝 0)
~~~

~~~lean
theorem join_subcritical_orthogonal {p : Parameter} (hp : p∈domain) (hv : p.1<1/2)
    (S : ℝ→ℝ) (hS : MemLp S 2 (law p)) :
    Tendsto (fun n : ℕ ↦ ∫ x,|sqrt (n:ℝ)*(logDensity x (p.1,p.2.1+subcriticalStep p.1 n,p.2.2.1,p.2.2.2)-logDensity x p)*S x| ∂law p)
      atTop (𝓝 0)
~~~


The width information just stated is in the kernel side-width
coordinates, with diagonal entries (ν+1)/(B b_i)−1/B² and
off-diagonal −1/B². It is positive definite: the determinant is
ν(ν+1)/(B² b_L b_R), since B=b_L+b_R. A common width multiplier
recovers the finite scalar information already used in the profile
proofs. The absolute-cross-moment results apply to any fixed L²
score, in particular the actual width scores, at either cusp scale.
They establish the requisite cross-moment vanishing, stronger than
signed covariance convergence, but do not themselves establish a
joint estimator limit.

## Updated coverage ledger (supersedes the checkpoint table)

- **L**: actual fast MLE Gaussian law, with no free nuisance.
- **L+N**: fast MLE Gaussian marginal and nuisance Gaussian marginal;
  joint independence remains unproved.
- **L*+N**: corrected fast join Gaussian marginal and reported
  root-n joint limit, but no joint mixed-rate independence theorem.
- **R+F**: consistency, fast rate and subcritical finite-projection
  experiment, not the global MLE argmax law.
- **R+F+N**: same plus nuisance Gaussian marginal.
- **R*+F+N**: same in corrected SGED fast contrast coordinate.
- **C**: full held-slice consistency, but no complete rate result.
- **X**: incompatible fitted truth, not an asymptotic closure.

| Family | Regime | Critical ν=1/2 | Subcritical 0<ν<1/2 |
|---|---|---|---|
| ged | all free | X | X |
| ged | nu | L+N | R+F+N |
| ged | nu+sd | L | R+F |
| ged | sd | X | X |
| sged | all free | X | X |
| sged | mean | X | X |
| sged | mean+nu | C | C |
| sged | mean+nu+sd | C | C |
| sged | mean+nu+xi | C | C |
| sged | mean+sd | X | X |
| sged | mean+xi | X | X |
| sged | nu | C | C |
| sged | nu+sd | C | C |
| sged | nu+sd+xi | L | R+F |
| sged | nu+xi | L*+N | R*+F+N |
| sged | sd | X | X |
| sged | sd+xi | X | X |
| sged | xi | X | X |

Of 36 rows, 18 are incompatible, two are complete scalar critical
limit-law closures, two further critical rows have both marginal
limits (one in a corrected coordinate), four subcritical rows have
rate-level closures (one in a corrected coordinate), and ten valid
held-shape rows have consistency only. None of the remaining
non-scalar rows should be marked as a complete mixed-rate limit.

## Outstanding obligations after continuation

1. The critical common-width nuisance independence needs a joint
   triangular-array CLT for the unit-index centered contrast and
   ordinary width score and a joint transfer using both estimator
   linearizations. The absolute cross-moment vanishing and marginal
   CLTs are now established, but not this joint theorem.
2. The subcritical finite projections cover positive variances.
   Degenerate projections, construction of the full Gaussian process,
   compact functional weak convergence, a limiting global maximizer
   and its almost-sure uniqueness are not yet assembled into an
   argmax theorem. No claim of the subcritical MLE distribution or
   independence is made.
3. For SGED with free width ratio or held reported mean the full
   consistency obstacle is removed. A multidimensional anisotropic
   modulus and mixed-rate peeling theorem are needed to establish
   the joint rate. The existing scalar shell proof only compares
   translations with widths fixed; for free skew the maximizing
   location need not maximize that fixed-width criterion. On held
   mean slices the cusp-moving direction can instead be a width
   direction, and at symmetric skew the mean-held, skew-held
   scale-only slice is regular. The curved restriction must be
   treated in its actual reported coordinates. We do not impose
   unproved mixed-rate localization as a family theorem assumption.

Thus the original target is not fully closed: the remaining items
are unproved mathematical steps rather than failing Lean checks.

## Continuation validation

The 18 added continuation modules and checkpoint modules were
integrated transitively, using the master's additional positive-shape
SGED modules. The only changed previously tracked Lean file is our
checkpoint compatibility import, SgedPositiveShapeConsistency, now
re-exporting SgedFixedShapeConsistency to remove duplicate declarations
introduced by the intervening master merge. The existence library
was untouched.

Selected measured direct checks:

| Module | Wall seconds | Peak RSS (KiB) |
|---|---:|---:|
| CuspCriticalLinearization | 14.59 | 1865856 |
| CuspCriticalMle | 5.73 | 1912960 |

Final incremental umbrella command, from dev/lean:

    /usr/bin/time -f '%e s %M KB' timeout 1200 /tmp/umvl-cpu/run4 nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics

Temporary imports: CuspInfiniteInformation, CuspHellingerUpper,
SgedCuspHeldConsistency, CuspCriticalReportedLimit, CuspSubcriticalFDD,
SgedCuspWidthInformation, CuspFamilyOrthogonality.

**Build completed successfully (10280 jobs)**, exit 0,
10.63 seconds wall time, 1,596,172 KiB maximum RSS. No Mathlib
rebuild, package update, non-Lean build, commit or board edit.
The temporary umbrella imports were removed and
`git diff --exit-code dev/lean/Asymptotics.lean` passed.
