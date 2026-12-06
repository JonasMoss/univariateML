# TASK-651 — grouped normal/gamma and negative-binomial held probability

2026-12-02 · branch `codex/asymp-loose` · second pass using the merged
monotone estimating-equation machinery (TASK-648).

**All six requested interior regimes are proved.** The two named
`sorry` lemmas from the first pass are gone; no new proof placeholders or
undischarged score moment, domination, stochastic remainder or positive
information hypotheses remain. The theorems use IID observations and
measurable estimator sequences maximizing the indicated likelihood with
probability tending to one, as in the shared asymptotics framework.
The reported-coordinate theorems act on the corresponding maximizing
working-coordinate estimator. They are about ideal likelihood maximizers;
they do not certify the numerical fitter, construct a measurable choice of
maximizer, or assert that every finite sample has an interior maximizer.

## Per-regime results

| Family | Held | Working parameter | Reported result | Principal checked theorem |
|---|---|---|---|---|
| nbinom | probability p in (0,1) | size r > 0 | consistent, root-n normal variance 1/I(r;p) | `NbinomHeldProb.heldProb_mle_limit` |
| dgamma | shape a > 0 | log-rate u | rate exp(u), variance exp(2u)/I_u | `DiscreteGamma.heldShape_rate_limit` |
| dgamma | rate r > 0 | shape a > 0 | consistent, root-n normal variance 1/I_a | `DiscreteGamma.heldRate_shape_limit` |
| dnorm | mean c | inverse SD η > 0, working pair (cη,η) | SD η⁻¹, variance η⁻⁴/I_η | `DiscreteNormal.heldMean_sd_limit` |
| dnorm | SD s > 0 | scaled mean τ, working pair (τ,1/s) | mean sτ, variance s²/I_τ | `DiscreteNormal.heldSd_mean_limit` |
| dnorm | none | (τ,η) = (μ/σ,1/σ) | (μ,σ) with inverse reported information | `DiscreteNormal.full_reported_limit` |

The scalar information I is the expected negative second derivative of the
one-observation log mass in the free chart; it equals the variance of the
centered score. Lean expresses the scalar Gaussian variance as
`I.toNNReal / ⟨I^2, sq_nonneg _⟩`, equal to 1/I since I > 0.
The scalar delta map multiplies that variance by the square of its
derivative. The joint normal information is the matrix of integrals of
score products; its inverse is the working-coordinate limiting covariance.
The reported information is the inverse-Jacobian congruence
`Reparam.targetInformation (reportedJacobian q) (fullInformation (coords q))`.

## 1. Negative binomial: size free, probability held

Source: `Asymptotics/Families/NbinomHeldProb.lean`.

The counting law is the already verified fixed-size NB law evaluated at
the designated positive truth r and interior success probability p.
Its singleton masses match the exponential of the new finite-product
log mass exactly. The score and observed curvature are

    s_r(k) = log p + Σ(j<k) 1/(r+j)
    C_r(k) = Σ(j<k) 1/(r+j)^2.

The log mass derivatives and strict concavity when k>0 are verified; a
sample containing at least one positive count has a strictly decreasing
summed score. If all counts are zero the log likelihood is nr log p,
strictly decreasing with r, with boundary maximum at **size zero**
(p remains held). This is the parameterization in the current dossier,
not an escape of probability to zero. The exact all-zero probability
at positive truth is (p^r)^n and tends to zero.

For score moment identities, differentiate a likelihood ratio against
a *fixed larger-size reference law* with R=2r. On the neighborhood
r/2<s<2r, the likelihood ratio is bounded by exp(−R log p); the score
absolute value is bounded by k/(r/2)+|log p| and the curvature by
k/(r/2)^2. The reference law has finite count second moment by the
existing fixed-size exponential-family theorem. The two derivatives of
the ratio are ratio times s_s(k) and ratio times (s_s(k)^2−C_s(k)).
Dominated differentiation of its integral, which is identically one
on positive sizes, gives score centering and the expected-curvature
identity. Positive information follows from curvature integrability and
strictly positive mass on count one. This completely discharges the
old `score_identities` placeholder.

Consistency is proved independently from sign brackets: the expected
score at a fixed test size is strictly decreasing under the true law,
with zero at the truth; the strong law supplies positive/negative
sample scores at arbitrarily close fixed bracketing sizes. The root
failure event is contained eventually in the failure of interior
maximization, because an interior maximizing root for n>0 cannot be
all-zero data. Apply `Monotone.consistent_of_signs`.

For the limit the local score shift is controlled by the exact reciprocal
identity

    1/(s+j) − 1/(r+j) + (s−r)/(r+j)^2
       = (s−r)^2 / ((s+j)(r+j)^2).

Its uniform remainder is bounded by k(s−r)^2/(r/2)^3 on a neighborhood.
With s=r+v/√n the summed normalized remainder tends to zero by the
strong law for counts, and the empirical curvature tends to I. The
score CLT at r and `Monotone.gaussian_crossing`/ `limit_of_roots`
then give the limit with variance I/I². The old general concave
`sample_expansion` placeholder is removed, not assumed or relabeled.

## 2. Grouped gamma: both held regimes

Source: `Asymptotics/Families/DiscreteGammaRegular.lean`.

The probability law, support and cell partition are verified by
disjoint half-open intervals on the unit-rate latent gamma variable Y.
The law over cells has exactly their latent probabilities; the union
covers the support up to a null set.

A generic countable partition lemma proves the integral of the
conditional cell average of any integrable function equals its latent
integral. It proves the conditional cell-average square inequality by
integrating (f−cellAverage f)^2 over the restricted measure, and therefore
the cell-averaged function inherits L². This avoids exchanging a
derivative with an infinite sum without domination. The necessary
latent gamma moments are provided by the existing gamma log-partition
moment and variance theorems, and differentiation of restricted log
moments (existing `logMoment_derivative` with gamma-tail domination).
The zero cell with unbounded log-coordinate lower endpoint is included.

- **Shape held, log-rate u:** the cell score is the cell average of
  a−Y. Its curvature equals score² minus the cell average of
  (a−Y)²−Y, by integrating the derivative of (a−Y) times the gamma flux.
  The latent mean and variance of Y both equal a, giving centered
  score and expected curvature equal to score variance. There is strict
  observed curvature in every cell, inherited from the flux proof,
  and positive information. The first-cell score is strictly positive.
  The conditional variance inequality bounds curvature by the cell
  mean of Y, at most (k+1) exp(u). On a fixed log-rate neighborhood the
  envelope is integrable because the counts have finite first moment,
  proved using the partition inequality k r ≤ Y.

- **Rate held, shape a:** the score is the cell average of log Y
  minus its full expectation. The second log derivative is the
  difference of within-cell and full log-gamma variances, by the
  existing variance-contraction theorem. The full first and second
  moments equal the sums of their conditional cell averages; hence
  the expected curvature equals the variance of the centered grouped
  score. Cell curvature is positive and is bounded above by the full
  log-gamma variance. The latter is the derivative of digamma and
  continuous on positive shapes; a compact neighborhood of truth
  provides a constant integrable bound. In particular the information
  is positive and there must be a nonzero shape-score cell
  (`shapeScore_rank`). This does not rely on strict stochastic order
  alone implying a nonzero derivative.

The reusable scalar route in the same new module (`ScalarRegular`)
uses filled-in divided differences of the score (Lean `dslope`):
they are continuous on a compact interval containing the truth and
bounded by the curvature envelope, by the mean-value theorem. They
are Banach-valued observables in C(K,ℝ) with an integrable norm.
The strong law controls the whole interval; evaluation at the moving
test point gives the local normalized score Z_n−I v+o_P(1).
A score CLT and the monotone Gaussian crossing/root transfer give
the root-n limit, and thus consistency. No sample-scale quadratic
likelihood expansion is needed for the held regimes. The log-rate
limit is valid for **all** positive shapes, and the reported rate
limit is proved by the scalar delta method.

## 3. Grouped normal: both held regimes and joint

Source: `Asymptotics/Families/DiscreteNormalRegular.lean`.

Normalization is verified by partitioning the standardized Gaussian
variable Z into Ioc(kη−τ,(k+1)η−τ). The exact singleton law is the
pushforward cell law of the standard normal. The partition machinery
from the gamma module is reused.

For p=(τ,η), η>0, and direction v=(vτ,vη), write c=vη/η,
d=cτ−vτ, and w(z)=cz+d. The cell directional log-score is the
conditional average of the raw score c−z w(z), by integrating the
derivative of kernel(z) w(z). The second raw derivative is
(c−zw)^2−c²−w², whose kernel-weighted integral is the difference of
−z kernel(z) w(z)^2 at the endpoints. Both raw quantities are
polynomials with finite Gaussian moments. Their integrals are zero
by the existing exact standard-normal polynomial moments, so the
grouped directional score is centered and L², and expected directional
curvature equals the variance of that score. The previously proved
endpoint information identity gives strictly positive curvature in
each cell for each nonzero direction; separately the directional rank
proof chooses a cell across the zero of the endpoint velocity,
or a wholly positive cell when scale velocity vanishes.

The derivative of the directional score along each affine line is
minus the directional curvature. The conditional variance inequality
implies the upper bound

    C_p,v(k) ≤ (vη/η)^2 + (|vη| (|k|+1) + |vτ|)^2.

Indeed the remaining term after subtracting the conditional variance
is c² plus the cell-average of w², and on the cell
w = vη times the latent observation minus vτ. The counts are L²:
the conditional average of (Z+τ)/η lies between k and k+1, and the
latent affine coordinate is L². On a fixed interior neighborhood
η is bounded below, so the curvature bound is an integrable envelope.
This is uniform local domination derived from the Gaussian moments,
not a moment or remainder hypothesis.

The mean-held and SD-held lines use the scalar monotone route and
apply the derivative of inverse scale (−η⁻²), respectively the
derivative of scaled mean (s), for the reported-coordinate limit.

For the joint model, the two basis directional scores define a
two-coordinate score. Its projection in any direction is exactly
the directional score; the matrix of score products has quadratic
form equal to the expected directional curvature and thus is
positive definite. All fields of `ScoreMoments` are proved.

For each fixed direction, the stochastic sample-scale quadratic
expansion (`line_quadratic`) is proved with a uniform strong law for
the filled-in divided differences of the directional score. On a
positive-radius compact interval in the direction, those divided
differences are continuous and dominated by the integrable curvature
envelope. The Cauchy mean-value theorem applies to the entire sample
negative-log-likelihood increment minus its linear score term and
the squared line parameter. For t_n=1/√n the remainder is exactly
minus one half the empirical divided difference at some 0<c_n<t_n.
Uniform convergence of the empirical mean in C(K,ℝ) and continuity
of its population mean give the limit I(v)/2. No stochastic
remainder assumption or differentiation of an unbounded cell sum
is left.

Apply the existing concave route to the working chart with
`fullScore_moments` and `line_quadratic`. The reported map
(τ,η) ↦ (τ/η,1/η) has verified derivative

    [1/η   −τ/η²]
    [  0    −1/η²],

which is nonsingular at η>0. The delta-method information
congruence supplies the joint reported-coordinate consistency and
inverse-information Gaussian limit.

## Coverage and scope

Exactly six interior rows of
`dev/research/asymptotics-coverage/coverage.csv` upgraded to `lean`
with the principal theorems above: five formerly conditional rows
and the formerly unproved probability-held NB row.
The positivity/normalization, score identities and local expansion
or crossing conditions are now all internal results rather than
hypotheses of the family-level theorems. The remaining assumptions
are the interior truth, IID law and the standard measurable
asymptotically maximizing sequence premise.

**Open items within TASK-651: none.** No new claim about all-free
dgamma or all-free interior nbinom, support-changing boundary
asymptotics, inference for a misspecified model, or the numerical
fitters is made by this job. Those are outside this card.

## Statements proved (Lean signatures)

The following are copied from the new modules; the principal results
and supporting lemmas are written here without their proof bodies.
Local notations and surrounding section variables are as declared in the
source files. The generic `CellPartition` and `ScalarRegular` machinery
is in `DiscreteGammaRegular.lean` and used by both grouped families.

### NbinomHeldProb

```lean
theorem logMass_concave (p : ℝ) (k : ℕ) :
    ConcaveOn ℝ (Ioi 0) (logMass p k)
```

```lean
theorem logMass_derivative (p : ℝ) (k : ℕ) {r : ℝ} (hr : 0 < r) :
    HasDerivAt (logMass p k) ((∑ j ∈ Finset.range k, (r+(j:ℝ))⁻¹) + Real.log p) r
```

```lean
theorem logMass_second (p : ℝ) (k : ℕ) {r : ℝ} (hr : 0 < r) :
    deriv (deriv (logMass p k)) r = -(∑ j ∈ Finset.range k, (r+(j:ℝ))^(-2 : ℤ))
```

```lean
theorem logMass_strictConcave (p : ℝ) {k : ℕ} (hk : 0 < k) :
    StrictConcaveOn ℝ (Ioi 0) (logMass p k)
```

```lean
theorem sample_strictConcave (p : ℝ) {n : ℕ} (x : Fin n → ℕ)
    (hx : ∃ i, 0 < x i) :
    StrictConcaveOn ℝ (Ioi 0) (fun r ↦ ∑ i, logMass p (x i) r)
```

```lean
theorem all_zero_boundary {p : ℝ} (hp : p ∈ Ioo 0 1) {n : ℕ} (hn : 0 < n) :
    StrictAntiOn (fun r : ℝ ↦ n * logMass p 0 r) (Ici 0)
```

```lean
theorem law_probability {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) :
    IsProbabilityMeasure (law p r hr)
```

```lean
theorem law_singleton {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) (k : ℕ) :
    law p r hr {k} = ENNReal.ofReal (Real.exp (logMass p k r))
```

```lean
theorem score_measurable (p r : ℝ) : Measurable (score p r)
```

```lean
theorem count_memLp {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) :
    MemLp (fun k : ℕ ↦ (k:ℝ)) 2 (law p r hr)
```

```lean
theorem score_square_integrable {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) (v : V) :
    MemLp (fun k ↦ ⟪score p r k, v⟫) 2 (law p r hr)
```

```lean
theorem information_posDef {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) :
    (information p r hr).PosDef
```

```lean
theorem logDensity_concave (p : ℝ) (k : ℕ) :
    ConcaveOn ℝ {q : V | 0 < q 0} (logDensity p k)
```

```lean
theorem all_zero_probability {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r)
    (sample : IIDSample P (law p r hr)) (n : ℕ) :
    P {ω | ∀ i < n, sample.obs i ω = 0} =
      (ENNReal.ofReal (Real.exp (r * Real.log p))) ^ n
```

```lean
theorem all_zero_vanishes {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r)
    (sample : IIDSample P (law p r hr)) :
    Tendsto (fun n ↦ P {ω | ∀ i < n, sample.obs i ω = 0}) atTop (𝓝 0)
```

```lean
theorem scalarScore_deriv (p : ℝ) (k : ℕ) {r : ℝ} (hr : 0 < r) :
    HasDerivAt (fun s ↦ scalarScore p s k) (-curvature r k) r
```

```lean
theorem scalarScore_bound (p : ℝ) {r a : ℝ} (ha : 0 < a) (har : a ≤ r) (k : ℕ) :
    |scalarScore p r k| ≤ k*a⁻¹ + |Real.log p|
```

```lean
theorem curvature_bound {r a : ℝ} (ha : 0 < a) (har : a ≤ r) (k : ℕ) :
    0 ≤ curvature r k ∧ curvature r k ≤ k*(a⁻¹)^2
```

```lean
theorem ratio_bound {p R s : ℝ} (hp : p ∈ Ioo 0 1) (hs : 0 < s) (hsR : s ≤ R)
    (k : ℕ) : ratio p R s k ≤ Real.exp (-R * Real.log p)
```

```lean
theorem ratio_deriv (p R : ℝ) (k : ℕ) {s : ℝ} (hs : 0 < s) :
    HasDerivAt (fun u ↦ ratio p R u k) (ratio p R s k * scalarScore p s k) s
```

```lean
theorem weighted_deriv (p R : ℝ) (k : ℕ) {s : ℝ} (hs : 0 < s) :
    HasDerivAt (fun u ↦ ratio p R u k * scalarScore p u k)
      (ratio p R s k * (scalarScore p s k ^ 2 - curvature s k)) s
```

```lean
theorem law_ratio {p R s : ℝ} (hp : p ∈ Ioo 0 1) (hR : 0 < R) (hs : 0 < s) :
    law p s hs = (law p R hR).withDensity (fun k ↦ ENNReal.ofReal (ratio p R s k))
```

```lean
theorem integral_ratio {p R s : ℝ} (hp : p ∈ Ioo 0 1) (hR : 0 < R) (hs : 0 < s)
    (f : ℕ → ℝ) :
    (∫ k, f k ∂law p s hs) = ∫ k, ratio p R s k * f k ∂law p R hR
```

```lean
theorem ratio_integral_one {p R s : ℝ} (hp : p ∈ Ioo 0 1) (hR : 0 < R) (hs : 0 < s) :
    (∫ k, ratio p R s k ∂law p R hR) = 1
```

```lean
theorem scalarScore_centered {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) :
    (∫ k, scalarScore p r k ∂law p r hr) = 0
```

```lean
theorem weighted_deriv_bound {p R a s : ℝ} (hp : p ∈ Ioo 0 1)
    (ha : 0 < a) (has : a ≤ s) (hsR : s ≤ R) (k : ℕ) :
    ‖ratio p R s k * (scalarScore p s k ^ 2 - curvature s k)‖ ≤
      Real.exp (-R * Real.log p) * ((k*a⁻¹ + |Real.log p|)^2 + k*(a⁻¹)^2)
```

```lean
theorem scalarScore_second_identity {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) :
    (∫ k, scalarScore p r k ^ 2 - curvature r k ∂law p r hr) = 0
```

```lean
theorem scalarScore_memLp {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) :
    MemLp (scalarScore p r) 2 (law p r hr)
```

```lean
theorem curvature_integrable {p r s : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) (hs : 0 < s) :
    Integrable (curvature s) (law p r hr)
```

```lean
theorem scalarScore_variance {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) :
    Var[scalarScore p r; law p r hr] = ∫ k, curvature r k ∂law p r hr
```

```lean
theorem projected_score (p r : ℝ) (v : V) (k : ℕ) :
    ⟪score p r k, v⟫ = scalarScore p r k * v 0
```

```lean
theorem score_identities {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) :
    (∀ v : V, (∫ k, ⟪score p r k, v⟫ ∂law p r hr) = 0) ∧
    (∀ v : V, Var[fun k ↦ ⟪score p r k, v⟫; law p r hr] =
      ⟪op (information p r hr) v, v⟫)
```

```lean
theorem score_moments {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) :
    ScoreMoments (law p r hr) (score p r) (information p r hr)
```

```lean
theorem scalarScore_linearization_bound (p : ℝ) {r s a : ℝ} (ha : 0 < a)
    (har : a ≤ r) (has : a ≤ s) (k : ℕ) :
    |scalarScore p s k - scalarScore p r k + (s-r)*curvature r k| ≤
      k * ((s-r)^2 * (a⁻¹)^3)
```

```lean
theorem scalarScore_strictAnti (p : ℝ) {k : ℕ} (hk : 0 < k) :
    StrictAntiOn (fun r ↦ scalarScore p r k) (Ioi 0)
```

```lean
theorem scalarScore_antitone (p : ℝ) (k : ℕ) :
    AntitoneOn (fun r ↦ scalarScore p r k) (Ioi 0)
```

```lean
theorem summedScore_strictAnti {p r : ℝ} {hr : 0 < r} (sample : IIDSample P (law p r hr))
    (n : ℕ) (ω : Ω) (h : ∃ i < n, 0 < sample.obs i ω) :
    StrictAntiOn (summedScore sample n ω) (Ioi 0)
```

```lean
theorem fisher_pos {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) :
    0 < fisher p r hr
```

```lean
theorem scalarScore_clt {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r)
    (sample : IIDSample P (law p r hr)) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ (Real.sqrt (n:ℝ))⁻¹ * summedScore sample n ω r)
      atTop id (fun _ ↦ P) (gaussianReal 0 (fisher p r hr).toNNReal)
```

```lean
theorem shift_bound {p r : ℝ} {hr : 0 < r} (sample : IIDSample P (law p r hr))
    {a s : ℝ} (ha : 0 < a) (har : a ≤ r) (has : a ≤ s) (n : ℕ) (ω : Ω) :
    |summedScore sample n ω s - summedScore sample n ω r +
        (s-r)*(∑ i ∈ Finset.range n, curvature r (sample.obs i ω))| ≤
      (∑ i ∈ Finset.range n, (sample.obs i ω : ℝ)) * ((s-r)^2 * (a⁻¹)^3)
```

```lean
theorem normalized_shift_remainder {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r)
    (sample : IIDSample P (law p r hr)) (v : ℝ) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦
      (Real.sqrt (n:ℝ))⁻¹ * summedScore sample n ω (r+v/Real.sqrt n) -
      (Real.sqrt (n:ℝ))⁻¹ * summedScore sample n ω r + fisher p r hr*v)
      atTop (fun _ ↦ 0)
```

```lean
theorem scalarScore_integrable_at {p r s : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) (hs : 0 < s) :
    Integrable (scalarScore p s) (law p r hr)
```

```lean
theorem expectedScore_strictAnti {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) :
    StrictAntiOn (fun s ↦ ∫ k, scalarScore p s k ∂law p r hr) (Ioi 0)
```

```lean
theorem sumLogMass_deriv {p r : ℝ} {hr : 0 < r} (sample : IIDSample P (law p r hr))
    (n : ℕ) (ω : Ω) {s : ℝ} (hs : 0 < s) :
    HasDerivAt (sampleLogLikelihood sample (logMass p) n ω) (summedScore sample n ω s) s
```

```lean
theorem root_of_max {p r : ℝ} (hp : p ∈ Ioo 0 1) {hr : 0 < r}
    (sample : IIDSample P (law p r hr)) {n : ℕ} (hn : 0 < n) (ω : Ω)
    {s : ℝ} (hs : 0 < s)
    (hm : IsMaxOn (sampleLogLikelihood sample (logMass p) n ω) (Ioi 0) s) :
    summedScore sample n ω s = 0 ∧ StrictAntiOn (summedScore sample n ω) (Ioi 0)
```

```lean
theorem summedScore_aemeasurable {p r : ℝ} {hr : 0 < r}
    (sample : IIDSample P (law p r hr)) (n : ℕ) (s : ℝ) :
    AEMeasurable (fun ω ↦ summedScore sample n ω s) P
```

```lean
theorem heldProb_consistent_signs {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r)
    (sample : IIDSample P (law p r hr)) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample (logMass p) (Ioi 0) m) :
    Consistent P m.estimate r
```

```lean
theorem heldProb_mle_limit {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r)
    (sample : IIDSample P (law p r hr)) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample (logMass p) (Ioi 0) m) :
    Consistent P m.estimate r ∧
      TendstoInDistribution (rootNError m.estimate r) atTop id (fun _ ↦ P)
        (gaussianReal 0 ((fisher p r hr).toNNReal /
          ⟨(fisher p r hr)^2, sq_nonneg _⟩))
```

### DiscreteGammaRegular

```lean
theorem Partition.mass_real_pos (C : Partition μ ν) (k : K) :
    0 < μ.real (C.cell k)
```

```lean
theorem Partition.sum_restrict (C : Partition μ ν) :
    Measure.sum (fun k ↦ μ.restrict (C.cell k)) = μ
```

```lean
theorem Partition.average_integrable (C : Partition μ ν) {f : X → ℝ}
    (hf : Integrable f μ) : Integrable (C.average f) ν
```

```lean
theorem Partition.average_integral (C : Partition μ ν) {f : X → ℝ}
    (hf : Integrable f μ) :
    (∫ k, C.average f k ∂ν) = ∫ x, f x ∂μ
```

```lean
theorem Partition.average_sq_le (C : Partition μ ν) {f : X → ℝ}
    (hf : MemLp f 2 μ) (k : K) :
    (C.average f k)^2 ≤ C.average (fun x ↦ f x ^ 2) k
```

```lean
theorem Partition.average_memLp (C : Partition μ ν) {f : X → ℝ}
    (hf : MemLp f 2 μ) : MemLp (C.average f) 2 ν
```

```lean
theorem summed_aemeasurable (sample : IIDSample P ν) (g : X → ℝ → ℝ) (n : ℕ) (s : ℝ) :
    AEMeasurable (fun ω ↦ summed sample g n ω s) P
```

```lean
theorem dslope_bound {f : ℝ → ℝ} {t l u B : ℝ} (ht : t ∈ Icc l u)
    (hd : ∀ s ∈ Icc l u, DifferentiableAt ℝ f s)
    (hb : ∀ s ∈ Icc l u, ‖deriv f s‖ ≤ B) (s : ℝ) (hs : s ∈ Icc l u) :
    ‖dslope f t s‖ ≤ B
```

```lean
theorem local_shift {g : X → ℝ → ℝ} {t l u κ : ℝ} (hlt : l < t) (htu : t < u)
    (sample : IIDSample P ν)
    (hd : ∀ x s, s ∈ Icc l u → DifferentiableAt ℝ (g x) s)
    (hmean : (∫ x, deriv (g x) t ∂ν) = -κ)
    {B : X → ℝ} (hB : Integrable B ν)
    (hb : ∀ x s, s ∈ Icc l u → ‖deriv (g x) s‖ ≤ B x) (v : ℝ) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦
      (Real.sqrt (n:ℝ))⁻¹ * summed sample g n ω (t+v/Real.sqrt n) -
      (Real.sqrt (n:ℝ))⁻¹ * summed sample g n ω t + κ*v) atTop (fun _ ↦ 0)
```

```lean
theorem mle_limit {D : Set ℝ} {t l u κ : ℝ} (hD : IsOpen D)
    (hlt : l < t) (htu : t < u) (hK : Icc l u ⊆ D) (hκ : 0 < κ)
    (sample : IIDSample P ν) (ℓ g : X → ℝ → ℝ)
    (hℓ : ∀ x s, s ∈ D → HasDerivAt (ℓ x) (g x s) s)
    (hanti : ∀ x, StrictAntiOn (g x) D)
    (hd : ∀ x s, s ∈ Icc l u → DifferentiableAt ℝ (g x) s)
    (h2 : MemLp (fun x ↦ g x t) 2 ν) (hm : (∫ x, g x t ∂ν) = 0)
    (hv : Var[fun x ↦ g x t; ν] = κ)
    (hmean : (∫ x, deriv (g x) t ∂ν) = -κ)
    {B : X → ℝ} (hB : Integrable B ν)
    (hb : ∀ x s, s ∈ Icc l u → ‖deriv (g x) s‖ ≤ B x)
    (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample ℓ D m) :
    Consistent P m.estimate t ∧
      TendstoInDistribution (rootNError m.estimate t) atTop id (fun _ ↦ P)
        (gaussianReal 0 (κ.toNNReal / ⟨κ^2, sq_nonneg _⟩))
```

```lean
theorem delta_scalar {m : EstimatorSequence Ω ℝ} {t d : ℝ} {φ : ℝ → ℝ}
    {τ : NNReal} (hφ : HasDerivAt φ d t) (hmeas : Measurable φ)
    (h : TendstoInDistribution (rootNError m.estimate t) atTop id (fun _ ↦ P)
      (gaussianReal 0 τ)) :
    Consistent P (fun n ↦ φ ∘ m.estimate n) (φ t) ∧
      TendstoInDistribution (rootNError (fun n ↦ φ ∘ m.estimate n) (φ t))
        atTop id (fun _ ↦ P) (gaussianReal 0 (⟨d^2,sq_nonneg _⟩ * τ))
```

```lean
theorem law_probability {a r : ℝ} (ha : 0 < a) (hr : 0 < r) :
    IsProbabilityMeasure (law a r)
```

```lean
theorem cell_mass_eq {a r : ℝ} (ha : 0 < a) (hr : 0 < r) (k : ℕ) :
    gammaMeasure a 1 (Ioc ((k:ℝ)*r) (((k:ℝ)+1)*r)) = ENNReal.ofReal (cellProb a r k)
```

```lean
theorem gammaPartition_mass_real {a r : ℝ} (ha : 0 < a) (hr : 0 < r) (k : ℕ) :
    (gammaMeasure a 1).real ((gammaPartition ha hr).cell k) = cellProb a r k
```

```lean
theorem gammaPartition_average_eq {a r : ℝ} (ha : 0 < a) (hr : 0 < r) (k : ℕ)
    (f : ℝ → ℝ) :
    (gammaPartition ha hr).average f k =
      (∫ y in Ioc ((k:ℝ)*r) (((k:ℝ)+1)*r), f y * gammaPDFReal a 1 y) / cellProb a r k
```

```lean
theorem rateScore_measurable (a u : ℝ) : Measurable (rateScore a u)
```

```lean
theorem shapeScore_measurable (a r : ℝ) : Measurable (shapeScore a r)
```

```lean
theorem rateScore_zero_pos {a : ℝ} (ha : 0 < a) (u : ℝ) :
    0 < rateScore a u 0 0
```

```lean
theorem latent_memLp {a : ℝ} (ha : 0 < a) :
    MemLp Real.log 2 (gammaMeasure a 1) ∧ MemLp (fun y : ℝ ↦ y) 2 (gammaMeasure a 1)
```

```lean
theorem latent_mean {a : ℝ} (ha : 0 < a) :
    (∫ y, y ∂gammaMeasure a 1) = a
```

```lean
theorem latent_variance {a : ℝ} (ha : 0 < a) :
    Var[(fun y : ℝ ↦ y); gammaMeasure a 1] = a
```

```lean
theorem rateScore_average {a : ℝ} (ha : 0 < a) (u : ℝ) (k : ℕ) :
    rateScore a u k 0 = (gammaPartition ha (Real.exp_pos u)).average (fun y ↦ a-y) k
```

```lean
theorem scalarRate_memLp {a : ℝ} (ha : 0 < a) (u : ℝ) :
    MemLp (fun k ↦ rateScore a u k 0) 2 (law a (Real.exp u))
```

```lean
theorem scalarRate_centered {a : ℝ} (ha : 0 < a) (u : ℝ) :
    (∫ k, rateScore a u k 0 ∂law a (Real.exp u)) = 0
```

```lean
theorem rateCurvature_eq {a : ℝ} (ha : 0 < a) (u : ℝ) (k : ℕ) :
    rateCurvature a u k =
      (rateScore a u k 0)^2 -
        (gammaPartition ha (Real.exp_pos u)).average (fun y ↦ (a-y)^2-y) k
```

```lean
theorem rateCurvature_integral {a : ℝ} (ha : 0 < a) (u : ℝ) :
    Integrable (rateCurvature a u) (law a (Real.exp u)) ∧
      (∫ k, rateCurvature a u k ∂law a (Real.exp u)) =
        Var[fun k ↦ rateScore a u k 0; law a (Real.exp u)]
```

```lean
private theorem logMoment_measure_eq {a : ℝ} (ha : 0 < a) {S : Set ℝ}
    (hS : MeasurableSet S) (hs : S ⊆ Ioi 0) (j : ℕ) :
    (∫ y in S, (Real.log y)^j ∂gammaMeasure a 1) = logMoment S j a / Real.Gamma a
```

```lean
private theorem logMoment_full_measure_eq {a : ℝ} (ha : 0 < a) (j : ℕ) :
    (∫ y, (Real.log y)^j ∂gammaMeasure a 1) = logMoment (Ioi 0) j a / Real.Gamma a
```

```lean
private theorem shapeLog_deriv {a r : ℝ} (ha : 0 < a) (hr : 0 < r) (k : ℕ) :
    HasDerivAt (fun b ↦ Real.log (cellProb b r k))
      (logMoment (Ioc ((k:ℝ)*r) (((k:ℝ)+1)*r)) 1 a /
        logMoment (Ioc ((k:ℝ)*r) (((k:ℝ)+1)*r)) 0 a -
        logMoment (Ioi 0) 1 a / logMoment (Ioi 0) 0 a) a
```

```lean
private theorem cellMoment_avg {a r : ℝ} (ha : 0 < a) (hr : 0 < r) (k j : ℕ) :
    (gammaPartition ha hr).average (fun y ↦ (Real.log y)^j) k =
      logMoment (Ioc ((k:ℝ)*r) (((k:ℝ)+1)*r)) j a /
        logMoment (Ioc ((k:ℝ)*r) (((k:ℝ)+1)*r)) 0 a
```

```lean
theorem shapeScore_average {a r : ℝ} (ha : 0 < a) (hr : 0 < r) (k : ℕ) :
    shapeScore a r k 0 =
      (gammaPartition ha hr).average Real.log k - ∫ y, Real.log y ∂gammaMeasure a 1
```

```lean
theorem scalarShape_memLp {a r : ℝ} (ha : 0 < a) (hr : 0 < r) :
    MemLp (fun k ↦ shapeScore a r k 0) 2 (law a r)
```

```lean
theorem scalarShape_centered {a r : ℝ} (ha : 0 < a) (hr : 0 < r) :
    (∫ k, shapeScore a r k 0 ∂law a r) = 0
```

```lean
private theorem shapeCurvature_variances {a r : ℝ} (ha : 0 < a) (hr : 0 < r) (k : ℕ) :
    shapeCurvature a r k =
      logGammaVariance (Ioi 0) a - logGammaVariance (Ioc ((k:ℝ)*r) (((k:ℝ)+1)*r)) a
```

```lean
theorem shapeCurvature_eq {a r : ℝ} (ha : 0 < a) (hr : 0 < r) (k : ℕ) :
    shapeCurvature a r k =
      (∫ y, (Real.log y)^2 ∂gammaMeasure a 1) -
        (∫ y, Real.log y ∂gammaMeasure a 1)^2 -
        ((gammaPartition ha hr).average (fun y ↦ (Real.log y)^2) k -
          ((gammaPartition ha hr).average Real.log k)^2)
```

```lean
theorem shapeCurvature_integral {a r : ℝ} (ha : 0 < a) (hr : 0 < r) :
    Integrable (shapeCurvature a r) (law a r) ∧
      (∫ k, shapeCurvature a r k ∂law a r) =
        Var[fun k ↦ shapeScore a r k 0; law a r]
```

```lean
theorem rateCurvature_pos {a : ℝ} (ha : 0 < a) (u : ℝ) (k : ℕ) :
    0 < rateCurvature a u k
```

```lean
theorem shapeCurvature_pos {a r : ℝ} (ha : 0 < a) (hr : 0 < r) (k : ℕ) :
    0 < shapeCurvature a r k
```

```lean
theorem rateCurvature_le {a : ℝ} (ha : 0 < a) (u : ℝ) (k : ℕ) :
    rateCurvature a u k ≤ ((k:ℝ)+1)*Real.exp u
```

```lean
theorem shapeCurvature_le {a r : ℝ} (ha : 0 < a) (hr : 0 < r) (k : ℕ) :
    shapeCurvature a r k ≤ Var[Real.log; gammaMeasure a 1]
```

```lean
theorem count_integrable {a r : ℝ} (ha : 0 < a) (hr : 0 < r) :
    Integrable (fun k : ℕ ↦ (k:ℝ)) (law a r)
```

```lean
theorem rateScore_hasDerivAt {a : ℝ} (ha : 0 < a) (k : ℕ) (u : ℝ) :
    HasDerivAt (fun v ↦ rateScore a v k 0) (-rateCurvature a u k) u
```

```lean
theorem shapeScore_hasDerivAt {r a : ℝ} (hr : 0 < r) (ha : 0 < a) (k : ℕ) :
    HasDerivAt (fun b ↦ shapeScore b r k 0) (-shapeCurvature a r k) a
```

```lean
theorem latent_log_variance_eq {a : ℝ} (ha : 0 < a) :
    Var[Real.log; gammaMeasure a 1] = deriv UnivariateML.Gamma.digamma a
```

```lean
theorem latent_log_variance_continuousOn :
    ContinuousOn (fun a ↦ Var[Real.log; gammaMeasure a 1]) (Ioi 0)
```

```lean
theorem rateInformation_pos {a : ℝ} (ha : 0 < a) (u : ℝ) :
    0 < rateInformation a u
```

```lean
theorem shapeInformation_pos {a r : ℝ} (ha : 0 < a) (hr : 0 < r) :
    0 < shapeInformation a r
```

```lean
theorem shapeScore_rank {a r : ℝ} (ha : 0 < a) (hr : 0 < r) :
    ∃ k : ℕ, shapeScore a r k 0 ≠ 0
```

```lean
theorem heldShape_logRate_limit {a : ℝ} (ha : 0 < a) (u : ℝ)
    (sample : IIDSample P (law a (Real.exp u))) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample (fun k v ↦ Real.log (cellProb a (Real.exp v) k)) univ m) :
    Consistent P m.estimate u ∧
      TendstoInDistribution (rootNError m.estimate u) atTop id (fun _ ↦ P)
        (gaussianReal 0 ((rateInformation a u).toNNReal /
          ⟨(rateInformation a u)^2, sq_nonneg _⟩))
```

```lean
theorem heldRate_shape_limit {a r : ℝ} (ha : 0 < a) (hr : 0 < r)
    (sample : IIDSample P (law a r)) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample (fun k b ↦ Real.log (cellProb b r k)) (Ioi 0) m) :
    Consistent P m.estimate a ∧
      TendstoInDistribution (rootNError m.estimate a) atTop id (fun _ ↦ P)
        (gaussianReal 0 ((shapeInformation a r).toNNReal /
          ⟨(shapeInformation a r)^2, sq_nonneg _⟩))
```

```lean
theorem heldShape_rate_limit {a : ℝ} (ha : 0 < a) (u : ℝ)
    (sample : IIDSample P (law a (Real.exp u))) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample (fun k v ↦ Real.log (cellProb a (Real.exp v) k)) univ m) :
    Consistent P (fun n ↦ Real.exp ∘ m.estimate n) (Real.exp u) ∧
      TendstoInDistribution (rootNError (fun n ↦ Real.exp ∘ m.estimate n) (Real.exp u))
        atTop id (fun _ ↦ P) (gaussianReal 0
          (⟨(Real.exp u)^2,sq_nonneg _⟩ * ((rateInformation a u).toNNReal /
            ⟨(rateInformation a u)^2,sq_nonneg _⟩)))
```

### DiscreteNormalRegular

```lean
theorem law_probability {p : ℝ × ℝ} (hp : p ∈ workingDomain) :
    IsProbabilityMeasure (law p)
```

```lean
theorem standardPDF_eq (z : ℝ) : gaussianPDFReal 0 1 z = kernel z / gaussianTotal
```

```lean
theorem normal_cell_mass {p : ℝ × ℝ} (hp : p ∈ workingDomain) (k : ℤ) :
    gaussianReal 0 1 (Ioc ((k:ℝ)*p.2-p.1) (((k:ℝ)+1)*p.2-p.1)) =
      ENNReal.ofReal (intervalProb (k*p.2-p.1) ((k+1)*p.2-p.1))
```

```lean
theorem normalPartition_average {p : ℝ × ℝ} (hp : p ∈ workingDomain) (k : ℤ)
    (f : ℝ → ℝ) :
    (normalPartition hp).average f k =
      (∫ z in (k*p.2-p.1)..((k+1)*p.2-p.1), f z * kernel z) /
        intervalMass (k*p.2-p.1) ((k+1)*p.2-p.1)
```

```lean
theorem chartScore_measurable {d : ℕ} (A : EuclideanSpace ℝ (Fin d) →ᵃ[ℝ] (ℝ × ℝ))
    (q : EuclideanSpace ℝ (Fin d)) : Measurable (chartScore A q)
```

```lean
theorem directional_rank {p v : ℝ × ℝ} (hp : p ∈ workingDomain)
    (hv : v ≠ 0) : ∃ k : ℤ,
    intervalScore (k*p.2-p.1) ((k+1)*p.2-p.1) (k*v.2-v.1) ((k+1)*v.2-v.1) ≠ 0
```

```lean
theorem velocity_edge {p v : ℝ × ℝ} (hp : p ∈ workingDomain) (x : ℝ) :
    velocity p v (x*p.2-p.1) = x*v.2-v.1
```

```lean
theorem velocity_deriv (p v : ℝ × ℝ) (z : ℝ) :
    HasDerivAt (velocity p v) (v.2/p.2) z
```

```lean
theorem rawScore_average {p v : ℝ × ℝ} (hp : p ∈ workingDomain) (k : ℤ) :
    dirScore p v k = (normalPartition hp).average (rawScore p v) k
```

```lean
theorem rawSecond_average {p v : ℝ × ℝ} (hp : p ∈ workingDomain) (k : ℤ) :
    dirCurvature p v k = (dirScore p v k)^2 -
      (normalPartition hp).average (rawSecond p v) k
```

```lean
theorem rawScore_memLp (p v : ℝ × ℝ) : MemLp (rawScore p v) 2 (gaussianReal 0 1)
```

```lean
theorem rawScore_centered (p v : ℝ × ℝ) :
    (∫ z, rawScore p v z ∂gaussianReal 0 1) = 0
```

```lean
theorem rawSecond_integrable_centered (p v : ℝ × ℝ) :
    Integrable (rawSecond p v) (gaussianReal 0 1) ∧
    (∫ z, rawSecond p v z ∂gaussianReal 0 1) = 0
```

```lean
theorem dirScore_memLp {p v : ℝ × ℝ} (hp : p ∈ workingDomain) :
    MemLp (dirScore p v) 2 (law p)
```

```lean
theorem dirScore_centered {p v : ℝ × ℝ} (hp : p ∈ workingDomain) :
    (∫ k, dirScore p v k ∂law p) = 0
```

```lean
theorem dirCurvature_integral {p v : ℝ × ℝ} (hp : p ∈ workingDomain) :
    Integrable (dirCurvature p v) (law p) ∧
    (∫ k, dirCurvature p v k ∂law p) = Var[dirScore p v; law p]
```

```lean
theorem dirCurvature_pos {p v : ℝ × ℝ} (hp : p ∈ workingDomain) (hv : v ≠ 0) (k : ℤ) :
    0 < dirCurvature p v k
```

```lean
theorem dirCurvature_nonneg {p v : ℝ × ℝ} (hp : p ∈ workingDomain) (k : ℤ) :
    0 ≤ dirCurvature p v k
```

```lean
theorem dirInformation_pos {p v : ℝ × ℝ} (hp : p ∈ workingDomain) (hv : v ≠ 0) :
    0 < dirInformation p v
```

```lean
theorem count_memLp {p : ℝ × ℝ} (hp : p ∈ workingDomain) :
    MemLp (fun k : ℤ ↦ (k:ℝ)) 2 (law p)
```

```lean
theorem dirCurvature_bound {p v : ℝ × ℝ} (hp : p ∈ workingDomain) (k : ℤ) :
    dirCurvature p v k ≤ (v.2/p.2)^2 + (|v.2| *(|(k:ℝ)|+1)+|v.1|)^2
```

```lean
theorem lineLog_deriv {p v : ℝ × ℝ} (s : ℝ) (hp : p+s • v ∈ workingDomain) (k : ℤ) :
    HasDerivAt (fun t ↦ cellLog k (p+t • v)) (dirScore (p+s • v) v k) s
```

```lean
theorem dirScore_hasDerivAt {p v : ℝ × ℝ} (s : ℝ) (hp : p+s • v ∈ workingDomain) (k : ℤ) :
    HasDerivAt (fun t ↦ dirScore (p+t • v) v k) (-dirCurvature (p+s • v) v k) s
```

```lean
theorem dirScore_strictAnti {p v : ℝ × ℝ} (hv : v ≠ 0)
    {D : Set ℝ} (hD : Convex ℝ D) (hp : ∀ s ∈ D, p+s • v ∈ workingDomain) (k : ℤ) :
    StrictAntiOn (fun t ↦ dirScore (p+t • v) v k) D
```

```lean
theorem curvature_envelope_integrable {p : ℝ × ℝ} (hp : p ∈ workingDomain) (v : ℝ × ℝ)
    (a : ℝ) :
    Integrable (fun k : ℤ ↦ (v.2/a)^2 + (|v.2| *(|(k:ℝ)|+1)+|v.1|)^2) (law p)
```

```lean
theorem curvature_uniform_bound {p v : ℝ × ℝ} (hp : p ∈ workingDomain) {a : ℝ}
    (ha : 0 < a) (h : a ≤ p.2) (k : ℤ) :
    ‖dirCurvature p v k‖ ≤ (v.2/a)^2 + (|v.2| *(|(k:ℝ)|+1)+|v.1|)^2
```

```lean
theorem affineLine_limit {b v : ℝ × ℝ} (hv : v ≠ 0) {D : Set ℝ} (hD : IsOpen D)
    (hc : Convex ℝ D) (hpos : ∀ s ∈ D, b+s • v ∈ workingDomain)
    {t l u a : ℝ} (hlt : l < t) (htu : t < u) (hK : Icc l u ⊆ D)
    (ha : 0 < a) (hη : ∀ s ∈ Icc l u, a ≤ (b+s • v).2)
    (sample : IIDSample P (law (b+t • v))) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample (fun k s ↦ cellLog k (b+s • v)) D m) :
    Consistent P m.estimate t ∧
      TendstoInDistribution (rootNError m.estimate t) atTop id (fun _ ↦ P)
        (gaussianReal 0 ((dirInformation (b+t • v) v).toNNReal /
          ⟨(dirInformation (b+t • v) v)^2, sq_nonneg _⟩))
```

```lean
theorem heldMean_sd_limit (c : ℝ) {η : ℝ} (hη : 0 < η)
    (sample : IIDSample P (law ((0:ℝ × ℝ)+η • (c,1))))
    (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample (fun k s ↦ cellLog k ((0:ℝ × ℝ)+s • (c,1))) (Ioi 0) m) :
    Consistent P (fun n ↦ Inv.inv ∘ m.estimate n) η⁻¹ ∧
      TendstoInDistribution (rootNError (fun n ↦ Inv.inv ∘ m.estimate n) η⁻¹)
        atTop id (fun _ ↦ P) (gaussianReal 0
          (⟨(-(1:ℝ)/η^2)^2,sq_nonneg _⟩ *
            ((dirInformation ((0:ℝ × ℝ)+η • (c,1)) (c,1)).toNNReal /
              ⟨(dirInformation ((0:ℝ × ℝ)+η • (c,1)) (c,1))^2, sq_nonneg _⟩)))
```

```lean
theorem heldSd_mean_limit {s : ℝ} (hs : 0 < s) (τ : ℝ)
    (sample : IIDSample P (law ((0,s⁻¹)+τ • (1,0)))) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample (fun k u ↦ cellLog k ((0,s⁻¹)+u • (1,0))) univ m) :
    Consistent P (fun n ↦ (fun x ↦ s*x) ∘ m.estimate n) (s*τ) ∧
      TendstoInDistribution (rootNError (fun n ↦ (fun x ↦ s*x) ∘ m.estimate n) (s*τ))
        atTop id (fun _ ↦ P) (gaussianReal 0
          (⟨s^2,sq_nonneg _⟩ * ((dirInformation ((0,s⁻¹)+τ • (1,0)) (1,0)).toNNReal /
            ⟨(dirInformation ((0,s⁻¹)+τ • (1,0)) (1,0))^2, sq_nonneg _⟩)))
```

```lean
theorem fullScore_projection (p : ℝ × ℝ) (k : ℤ) (v : V) :
    ⟪fullScore p k, v⟫ = dirScore p (coords v) k
```

```lean
theorem fullInformation_quad {p : ℝ × ℝ} (hp : p ∈ workingDomain) (v : V) :
    ⟪op (fullInformation p) v, v⟫ = dirInformation p (coords v)
```

```lean
theorem fullInformation_posDef {p : ℝ × ℝ} (hp : p ∈ workingDomain) :
    (fullInformation p).PosDef
```

```lean
theorem fullScore_moments {p : ℝ × ℝ} (hp : p ∈ workingDomain) :
    ScoreMoments (law p) (fullScore p) (fullInformation p)
```

```lean
theorem line_quadratic {p v : ℝ × ℝ} (hp : p ∈ workingDomain)
    (sample : IIDSample P (law p)) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦
      (∑ i ∈ Finset.range n, (cellLog (sample.obs i ω) p -
        cellLog (sample.obs i ω) (p+(Real.sqrt (n:ℝ))⁻¹ • v))) +
      (Real.sqrt (n:ℝ))⁻¹ * ∑ i ∈ Finset.range n, dirScore p v (sample.obs i ω))
      atTop (fun _ ↦ dirInformation p v / 2)
```

```lean
theorem fullLogDensity_concave (k : ℤ) :
    ConcaveOn ℝ {q : V | 0 < q 1} (fullLogDensity k)
```

```lean
theorem full_mle_limit (t : InteriorPoint V) (hD : t.domain = {q : V | 0 < q 1})
    (sample : IIDSample P (law (coords t.truth))) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample fullLogDensity t.domain m) :
    Consistent P m.estimate t.truth ∧ Efficient P m.estimate t.truth (fullInformation (coords t.truth))
```

```lean
theorem toReported_measurable : Measurable toReported
```

```lean
theorem reported_derivative {q : V} (hq : 0 < q 1) :
    HasFDerivAt toReported (op (reportedJacobian q)) q
```

```lean
theorem reportedJacobian_unit {q : V} (hq : 0 < q 1) : IsUnit (reportedJacobian q)
```

```lean
theorem full_reported_limit (t : InteriorPoint V) (hD : t.domain = {q : V | 0 < q 1})
    (sample : IIDSample P (law (coords t.truth))) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample fullLogDensity t.domain m) :
    Consistent P (fun n ↦ toReported ∘ m.estimate n) (toReported t.truth) ∧
      Efficient P (fun n ↦ toReported ∘ m.estimate n) (toReported t.truth)
        (Reparam.targetInformation (reportedJacobian t.truth) (fullInformation (coords t.truth)))
```

## Validation

All individual Lean checks used the exact prescribed command with
`/usr/bin/time -f '%e s %M KB'`, CPU reservation, `nice -n 10`,
and `LEAN_NUM_THREADS=1`; no concurrent Lean commands were launched
by this job. Only existing Mathlib artifacts were used.

| Module | Final individual wall time (s) | Peak RSS (KB) |
|---|---:|---:|
| NbinomHeldProb | 2.83 | 1,782,516 |
| DiscreteGammaRegular | 3.30 | 2,071,680 |
| DiscreteNormalRegular | 6.56 | 2,134,572 |

The slowest final module and the one with largest final peak memory
was DiscreteNormalRegular. An earlier successful check of its
directional quadratic proof took 9.60 s (2,106,432 KB).
The largest measured individual peak, including unsuccessful
iterations, was 2,143,360 KB (normal final-transfer iteration).
An initial NB second-identity proof timed out at 12.42 s; a
higher-heartbeat retry was interrupted and replaced with a separately
typed bound lemma, which solved the elaboration issue.

The merged master contained the monotone source modules but no local
olean for Crossings; a dependency-preparation build of Asymptotics
completed (8,648 jobs, 21.96 s, 1,738,208 KB). A temporary-import build
after the gamma and NB proofs completed (8,652 jobs, 10.08 s,
1,857,108 KB) so the normal module could import the partition and scalar
regularity lemmas.

**Final `lake build Asymptotics`: successful, 8,654 jobs,
19.72 s, 1,925,796 KB peak RSS** (time's measured command).
All three modules temporarily imported at the head of
`Asymptotics.lean`. The imports were removed, and
`git diff --exit-code Asymptotics.lean` passed. Existing library lint
warnings and harmless unused-section-variable warnings in the new
modules are not proof failures. No `sorry`, `admit`, `axiom`, or
`native_decide` occurs in the three new modules. No Mathlib rebuild,
cache update, non-Lean build, git write or board edit was performed.
