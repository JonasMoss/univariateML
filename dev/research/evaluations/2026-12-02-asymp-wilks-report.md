# TASK-631: Wilks and variance-estimate consistency

**Date:** 2026-12-02. **Branch:** codex/asymp-wilks. **Status:** Lean checked,
ready for coordinator integration. No commit or board edit. New Lean files
only in dev/lean/Asymptotics/Inference/; this is the requested separate report.

## Results

All four targets have checked results, including Wilks by both routes
and a nested held-coordinate theorem. No sorry, admit, axiom or native_decide
in the new modules.

| Module | Results |
| --- | --- |
| Wilks | Regular concave Wilks, Gaussian quadratic law, generic exponential-family Wilks, held linear contrast and held natural coordinate |
| LocalWilks | Deterministic and stochastic likelihood-ratio quadratic error, local and Wald-local likelihood-ratio limit |
| Variance | Continuous mapping in probability and a.s., inverse-information consistency, full EF covariance continuity, EF directional observed-information identity and consistency |
| Observed | Uniform local empirical Hessian control from the integrable envelope; observed-information consistency |
| Wald | Coordinate coverage using consistent scalar variance or plug-in inverse information |

### 1. Wilks

RegularConcaveLikelihood.wilks reuses the existing positive-definite
information, centered score and finite second projection moments, concavity,
and pointwise stochastic local expansion. No additional remainder bound is
assumed. The convex uniform-in-probability lemma upgrades the expansion
on compact local balls. The interior tangent is the entire Euclidean
space. The Face optimized-value theorem with a shared inverse-information
score CLT identifies the LR limit as the information quadratic of
a centered Gaussian with inverse-information covariance. For the law,
the positive matrix square root S of the inverse satisfies S*S=J⁻¹,
is symmetric, and S*J*S=1, so the quadratic pushforward is the squared
norm of a standard d-dimensional Gaussian. This is chiSquareLaw d,
including d=0. Mathlib's standard Gaussian has independent standard-normal
orthonormal coordinates. For d=1 we also prove equality with the squared
scalar standard-normal law.

The nested theorem holds a nonzero linear contrast through the truth.
The restricted tangent set is its kernel. The full and restricted
quadratic fits use the same score draw; the restricted center is the
information-metric projection onto the hyperplane. The LR difference
is exactly the square of the standardized information-normal coordinate,
giving one degree of freedom (full dimension d versus restricted d-1).
The generic exponential-family corollary holds a natural coordinate.
Both estimator sequences must separately maximize with probability
tending to one. No independent-fit CLT or separate localization premise.

The local route uses the existing LocalLikelihood structure: closed
ball in the open domain, log-density and gradient Fréchet derivatives,
continuous Hessian sections, measurable Hessian sections, integrable
norm envelope. LocalLikelihood.wilks takes the same score moments,
expected-Hessian identity and consistency as the existing Gaussian
efficiency theorem, and maximizing probability. At an interior maximizer
the gradient vanishes. Two scalar mean-value bounds along the segment
from fitted parameter to truth yield an LR quadratic error at most
2*c*||root-n error||² if the per-observation negative Hessian differs
from information by at most c in operator norm along the segment.
The uniform Hessian control is proved in Observed; root-n tightness
follows from the existing efficient limit and failure-to-maximize and
leaving-ball probabilities vanish. No Taylor-remainder premise.
WaldLocalLikelihood.wilks_quadratic takes the existing hypothesis
structure (consistency, derivatives, Hessian identity, specified
score limit) and returns the information quadratic of its supplied
limit, which need not be Gaussian.

The caller supplies AE measurability of likelihood differences for
convergence in distribution, since the generic likelihood structures
do not guarantee global/joint measurability. In both EF corollaries
this is discharged by measurable statistic, sample laws, estimator
measurability and measurable partition. Model.normalized restricts
the partition only on the open domain, so global measurability of
the supplied partition is a genuine explicit assumption. All the
remaining concave regular fields (including score moment identities
and stochastic local expansion) are discharged by Model.regular at
any minimal open-domain truth. Nested geometry and tightness are proved.

### 2. Plug-in inverse information

StronglyConsistent P m p means almost-everywhere sample-path convergence:
∀ᵐ ω ∂P, Tendsto (fun n ↦ m n ω) atTop (𝓝 p). It is distinct from
Consistent (convergence in measure). The pinned WaldCondition.consistent
provides the latter even though it uses strong laws; probability-maximizing
sequences are not necessarily strongly consistent. The a.s. plug-in
theorem requires strong consistency explicitly. Matrix inverse continuity
uses nonzero determinant (implied by positive definiteness). Matrix
convergence uses the elementwise norm, compatible with the finite-dimensional
matrix topology; continuity only at truth suffices.

EF information covariance is continuous at every open-domain parameter
(not just minimal points). Uses Uniform.ExpMoments.score_second_moment_tendsto
for every fixed projection, the existing variance identity, covariance
symmetry and polarization on coordinate basis pairs. Every entry converges
along convergent parameter sequences. Inverse corollaries additionally
require minimality at truth. This estimates asymptotic covariance;
it does not establish convergence of n Var(MLE).

### 3. Observed information

LocalLikelihood.observed_information_consistent uses the existing local
envelope and expected-Hessian identity. The Hessian on a closed local
ball is a continuous-map-valued random variable. Its supremum norm is
integrably bounded, and the Banach-valued strong law controls the empirical
function in supremum norm. Its expected continuous map at truth equals
the expected Hessian. A sufficiently small fixed ball has arbitrarily
small deterministic bias, and the stochastic error probability tends
to zero. Evaluation at a consistent estimator gives the result; the
uniform LLN is proved, not assumed.

For natural exponential families observed_directional_eq proves the
exact negative sample Hessian per observation in **every direction**,
for every positive sample size and every data draw, at each open-domain
parameter. The affine statistic term has zero second derivative and
the partition's directional second derivative equals the information
quadratic. Local line analyticity follows from tilting and the CGF,
not an extra differentiability hypothesis. Covariance-matrix consistency
and consistency of the actual directional second derivative follow,
even permitting estimates outside the natural domain on a vanishing
probability event. This is the directional Hessian representation
of ExpFamily.Basic.partition_derivatives; the stronger joint Fréchet
second derivative identity is not included (see below).

### 4. Wald coverage

Efficient.wald_coordinate_coverage requires existing Gaussian efficiency
and a measurable scalar variance estimator converging in probability
to the corresponding inverse-information diagonal. Slutsky on a pair,
then continuous mapping of the absolute root-n error minus the random
half-width, gives the limit on the continuity set at zero. The
multivariate Gaussian marginal theorem and strictly positive diagonal
identify the standardized coordinate as standard normal. The frontier
has zero probability, including when z=0. For z≥0 the limit is Gaussian
probability of [-z,z], i.e. 1-alpha at the usual critical value.
Lean's total square root is zero for negative inputs; the limit does
not depend on every finite-sample estimate being feasible or regular.

Efficient.plugin_wald_coordinate_coverage proves both estimator and
variance consistency from the efficient limit and information continuity.
It requires measurability of the scalar inverse-information diagonal;
continuity at one point does not guarantee global measurability of
arbitrary extensions. It applies to either regular route, including
regular EF with a measurable variance extension/fallback.

## Remaining work and integration

- No new unproved moment identity or remainder bound. The existing local
  score covariance and expected Hessian identity are family-level
  assumptions (not discharged anew for every family); Model.regular
  discharges the generic EF regular structure.
- General nested codimension k>1 is not included. The single held-coordinate
  case is done. The general result would whiten the tangent subspace
  and identify the Gaussian projection norm on its orthogonal complement.
- A literal joint Fréchet second derivative theorem identifying
  fderiv ℝ (fderiv ℝ F.partition) p with the information bilinear form
  is not proved here. The all-direction sample identity and covariance
  consistency are proved. To construct a generic EF LocalLikelihood
  instance, prove the joint differentiability of the partition gradient
  (e.g. using a local exponential envelope and differentiation under the
  integral). This is distinct from the proved directional identities.
- No automatic global measurability theorem for arbitrary EF partition
  or variance extensions, nor strong consistency from maximizing in
  probability. A convenience Wald interface could choose a positive
  measurable fallback outside the regular domain.
- No shared module change is required. Coordinator may refactor
  Face.uniform_of_ambient_pointwise to use the generic
  regular_uniform_expansion and share the compact-map Hessian proof
  with LocalLikelihood.mle_limit. These are optional deduplications.

## Verification

Every individual check used the requested CPU wrapper, nice priority,
LEAN_NUM_THREADS=1 and /usr/bin/time -f '%e s %M KB', from dev/lean/.
Final standalone checks on final source:

| Module | Wall time | Peak RSS (KB) |
| --- | ---: | ---: |
| Wilks | 3.50 s | 1,761,948 |
| Variance | 1.91 s | 1,712,036 |
| Observed | 3.45 s | 1,691,116 |
| LocalWilks | 4.79 s | 1,725,892 |
| Wald | 2.24 s | 1,685,132 |

Slowest final standalone module: LocalWilks. Highest final standalone
RSS: Wilks (about 1.68 GiB). Largest observed iterative RSS: Wilks,
1,764,180 KB. Slowest observed iteration: LocalWilks, 5.28 s.

Full lake build Asymptotics with all five temporary public imports:
**Build completed successfully (8336 jobs).** 13.33 s, 1,582,976 KB
maximum RSS reported by time. Per-new-module Lake times Observed 2.1 s,
Variance 1.5 s, Wald 1.4 s, Wilks 2.0 s, LocalWilks 2.6 s.
Final cached recheck also succeeded (8336 jobs; 2.08 s, 891,808 KB).
Only existing warnings in replayed UnivariateML modules.
Temporary imports removed; git diff --exit-code dev/lean/Asymptotics.lean
returned 0. No commits, board writes, other builds or dependency updates.

## Public interface (source statements)

The following statements are copied from the new modules, omitting proof
bodies. Local notation and variable declarations are as in the source.
The namespace is Asymptotics, except for the indicated ExpFamily.Model
section of Variance.

### Wilks.lean

```lean
theorem regular_uniform_expansion {ν : Measure X} {sample : IIDSample P ν}
    {parameter : InteriorPoint V} {ℓ : X → V → ℝ} {score : X → V}
    {M : Matrix (Fin d) (Fin d) ℝ}
    (H : RegularConcaveLikelihood sample parameter ℓ score M) {D : Set V} :
    UniformExpansion P (localDomain D parameter.truth) (contrast sample ℓ parameter.truth)
      (op M) (normalizedScore sample score)

theorem tangent_eq_univ_of_interior {p : InteriorPoint V} :
    tangent p.domain p.truth = univ

theorem RegularConcaveLikelihood.wilks_quadratic
    {ν : Measure X} {sample : IIDSample P ν} {parameter : InteriorPoint V}
    {ℓ : X → V → ℝ} {score : X → V} {J : Matrix (Fin d) (Fin d) ℝ}
    (H : RegularConcaveLikelihood sample parameter ℓ score J)
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample ℓ parameter.domain m)
    (hmeas : ∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
      sampleLogLikelihood sample ℓ n ω parameter.truth) P) :
    TendstoInDistribution
      (fun n ω ↦ 2 * (sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
        sampleLogLikelihood sample ℓ n ω parameter.truth))
      atTop (fun z ↦ ⟪op J z, z⟫) (fun _ ↦ P) (multivariateGaussian 0 J⁻¹)

@[expose] noncomputable def chiSquareLaw (d : ℕ) : Measure ℝ :=
  (stdGaussian (EuclideanSpace ℝ (Fin d))).map (fun x ↦ ‖x‖ ^ 2)

instance (d : ℕ) : IsProbabilityMeasure (chiSquareLaw d)

theorem information_quadratic_law {J : Matrix (Fin d) (Fin d) ℝ} (hJ : J.PosDef) :
    (multivariateGaussian (0 : V) J⁻¹).map (fun z ↦ ⟪op J z, z⟫) = chiSquareLaw d

theorem RegularConcaveLikelihood.wilks
    {ν : Measure X} {sample : IIDSample P ν} {parameter : InteriorPoint V}
    {ℓ : X → V → ℝ} {score : X → V} {J : Matrix (Fin d) (Fin d) ℝ}
    (H : RegularConcaveLikelihood sample parameter ℓ score J)
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample ℓ parameter.domain m)
    (hmeas : ∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
      sampleLogLikelihood sample ℓ n ω parameter.truth) P) :
    TendstoInDistribution
      (fun n ω ↦ 2 * (sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
        sampleLogLikelihood sample ℓ n ω parameter.truth))
      atTop id (fun _ ↦ P) (chiSquareLaw d)

theorem ExpFamily.Model.wilks (F : ExpFamily.Model X d) {p : V} (hp : p ∈ F.domain)
    (hmin : F.MinimalAt p) (hmeas : Measurable F.partition)
    (sample : IIDSample P (F.law p)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample F.logDensity F.domain m) :
    TendstoInDistribution
      (fun n ω ↦ 2 * (sampleLogLikelihood sample F.logDensity n ω (m.estimate n ω) -
        sampleLogLikelihood sample F.logDensity n ω p))
      atTop id (fun _ ↦ P) (chiSquareLaw d)

@[expose] def heldContrast (p : InteriorPoint V) (v : V) : Set V :=
  p.domain ∩ {q | ⟪v, q - p.truth⟫ = 0}

theorem heldContrast_convex {p : InteriorPoint V} (hd : Convex ℝ p.domain) (v : V) :
    Convex ℝ (heldContrast p v)

theorem heldContrast_truth_mem (p : InteriorPoint V) (v : V) :
    p.truth ∈ heldContrast p v := ⟨p.truth_mem, by simp⟩

theorem heldContrast_tangent (p : InteriorPoint V) (v : V) :
    tangent (heldContrast p v) p.truth = {h | ⟪v, h⟫ = 0}

theorem heldContrast_tangent (p : InteriorPoint V) (v : V) :
    tangent (heldContrast p v) p.truth = {h | ⟪v, h⟫ = 0}

theorem chiSquareLaw_one : chiSquareLaw 1 = (gaussianReal 0 1).map (fun x ↦ x ^ 2)

theorem RegularConcaveLikelihood.wilks_held_contrast
    {ν : Measure X} {sample : IIDSample P ν} {parameter : InteriorPoint V}
    {ℓ : X → V → ℝ} {score : X → V} {J : Matrix (Fin d) (Fin d) ℝ}
    (H : RegularConcaveLikelihood sample parameter ℓ score J)
    (v : V) (hv : v ≠ 0)
    (m f : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample ℓ parameter.domain m)
    (hf : MaximizesInProbability sample ℓ (heldContrast parameter v) f)
    (hmeas : ∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
      sampleLogLikelihood sample ℓ n ω (f.estimate n ω)) P) :
    TendstoInDistribution (fun n ω ↦ 2 *
      (sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
        sampleLogLikelihood sample ℓ n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) (chiSquareLaw 1)

theorem ExpFamily.Model.wilks_held_coordinate (F : ExpFamily.Model X d)
    {p : V} (hp : p ∈ F.domain) (hmin : F.MinimalAt p)
    (hmeas : Measurable F.partition) (i : Fin d)
    (sample : IIDSample P (F.law p)) (m f : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample F.logDensity F.domain m)
    (hf : MaximizesInProbability sample F.logDensity (F.domain ∩ {q | q i = p i}) f) :
    TendstoInDistribution (fun n ω ↦ 2 *
      (sampleLogLikelihood sample F.logDensity n ω (m.estimate n ω) -
        sampleLogLikelihood sample F.logDensity n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) (chiSquareLaw 1)
```

### LocalWilks.lean

```lean
theorem quadratic_error_of_second_derivative {f g h : ℝ → ℝ} {q c : ℝ}
    (h₁ : ∀ t ∈ Icc (0 : ℝ) 1, HasDerivAt f (g t) t)
    (h₂ : ∀ t ∈ Icc (0 : ℝ) 1, HasDerivAt g (h t) t)
    (hbound : ∀ t ∈ Icc (0 : ℝ) 1, ‖h t + q‖ ≤ c)
    (hc : 0 ≤ c) (hzero : g 0 = 0) :
    ‖f 1 - f 0 + q / 2‖ ≤ c

theorem LocalLikelihood.lr_error_bound
    {p : InteriorPoint E} {ℓ : X → E → ℝ} {g : X → E → E}
    {H : X → E → E →L[ℝ] E} (h : LocalLikelihood (ν := ν) p ℓ g H)
    (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n) (ω : Ω) {y : E}
    (hy : y ∈ Metric.closedBall p.truth h.radius)
    (hmax : IsMaxOn (sampleLogLikelihood sample ℓ n ω) p.domain y)
    (J : E →L[ℝ] E) {c : ℝ} (hc : 0 ≤ c)
    (hH : ∀ t ∈ Icc (0 : ℝ) 1,
      ‖empiricalMean sample (fun x ↦ H x (y + t • (p.truth - y))) n ω + J‖ ≤ c) :
    |2 * (sampleLogLikelihood sample ℓ n ω y - sampleLogLikelihood sample ℓ n ω p.truth) -
      ⟪J (Real.sqrt (n : ℝ) • (y - p.truth)), Real.sqrt (n : ℝ) • (y - p.truth)⟫| ≤
      2 * c * ‖Real.sqrt (n : ℝ) • (y - p.truth)‖ ^ 2

theorem LocalLikelihood.lr_quadratic_error
    {p : InteriorPoint E} {ℓ : X → E → ℝ} {g : X → E → E}
    {H : X → E → E →L[ℝ] E} (h : LocalLikelihood (ν := ν) p ℓ g H)
    (sample : IIDSample P ν) (m : EstimatorSequence Ω E)
    (hcons : Consistent P m.estimate p.truth)
    (hmax : MaximizesInProbability sample ℓ p.domain m)
    (htight : BoundedInProbability P (rootNError m.estimate p.truth))
    (J : E →L[ℝ] E) (hmean : (∫ x, H x p.truth ∂ν) = -J) :
    TendstoInMeasure P (fun n ω ↦
      2 * (sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
        sampleLogLikelihood sample ℓ n ω p.truth) -
      ⟪J (rootNError m.estimate p.truth n ω), rootNError m.estimate p.truth n ω⟫)
      atTop (fun _ ↦ 0)

theorem WaldLocalLikelihood.wilks_quadratic
    {Ω' : Type*} [MeasurableSpace Ω'] {Q : Measure Ω'} [IsProbabilityMeasure Q]
    {Z : Ω' → E} {sample : IIDSample P ν} {p : InteriorPoint E}
    {ℓ : X → E → ℝ} {score : X → E} {J : E ≃L[ℝ] E}
    (H : WaldLocalLikelihood (Q := Q) sample p ℓ score J Z)
    (m : EstimatorSequence Ω E) (hmax : MaximizesInProbability sample ℓ p.domain m)
    (hmeas : ∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
      sampleLogLikelihood sample ℓ n ω p.truth) P) :
    TendstoInDistribution (fun n ω ↦
      2 * (sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
        sampleLogLikelihood sample ℓ n ω p.truth))
      atTop (fun ω ↦ ⟪J (Z ω), Z ω⟫) (fun _ ↦ P) Q

theorem LocalLikelihood.wilks
    {sample : IIDSample P ν} {p : InteriorPoint V}
    {ℓ : X → V → ℝ} {g : X → V → V}
    {H : X → V → V →L[ℝ] V} (h : LocalLikelihood (ν := ν) p ℓ g H)
    {J : Matrix (Fin d) (Fin d) ℝ}
    (hs : ScoreMoments ν (fun x ↦ g x p.truth) J)
    (hmean : (∫ x, H x p.truth ∂ν) = -op J)
    (m : EstimatorSequence Ω V) (hcons : Consistent P m.estimate p.truth)
    (hmax : MaximizesInProbability sample ℓ p.domain m)
    (hmeas : ∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
      sampleLogLikelihood sample ℓ n ω p.truth) P) :
    TendstoInDistribution (fun n ω ↦
      2 * (sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
        sampleLogLikelihood sample ℓ n ω p.truth))
      atTop id (fun _ ↦ P) (chiSquareLaw d)
```

### Variance.lean

```lean
theorem consistent_map {m : ℕ → Ω → E} {p : E} {f : E → F}
    (hm : TendstoInMeasure P m atTop (fun _ ↦ p)) (hf : ContinuousAt f p) :
    TendstoInMeasure P (fun n ω ↦ f (m n ω)) atTop (fun _ ↦ f p)

@[expose] def StronglyConsistent (P : Measure Ω) (m : ℕ → Ω → E) (p : E) : Prop :=
  ∀ᵐ ω ∂P, Tendsto (fun n ↦ m n ω) atTop (𝓝 p)

theorem StronglyConsistent.map {m : ℕ → Ω → E} {p : E} {f : E → F}
    (hm : StronglyConsistent P m p) (hf : ContinuousAt f p) :
    StronglyConsistent P (fun n ω ↦ f (m n ω)) (f p)

theorem inverse_information_continuousAt {I : E → Matrix (Fin d) (Fin d) ℝ} {p : E}
    (hI : ContinuousAt I p) (hp : (I p).PosDef) :
    ContinuousAt (fun q ↦ (I q)⁻¹) p

theorem inverse_information_consistent {I : E → Matrix (Fin d) (Fin d) ℝ} {p : E}
    {m : ℕ → Ω → E} (hm : TendstoInMeasure P m atTop (fun _ ↦ p))
    (hI : ContinuousAt I p) (hp : (I p).PosDef) :
    TendstoInMeasure P (fun n ω ↦ (I (m n ω))⁻¹) atTop (fun _ ↦ (I p)⁻¹)

theorem inverse_information_stronglyConsistent {I : E → Matrix (Fin d) (Fin d) ℝ} {p : E}
    {m : ℕ → Ω → E} (hm : StronglyConsistent P m p)
    (hI : ContinuousAt I p) (hp : (I p).PosDef) :
    StronglyConsistent P (fun n ω ↦ (I (m n ω))⁻¹) (I p)⁻¹

theorem information_continuousAt {p : V} (hp : p ∈ D.domain) :
    ContinuousAt D.information p

theorem inverse_information_consistent {p : V} (hp : p ∈ D.domain) (hmin : D.MinimalAt p)
    {m : ℕ → Ω → V} (hm : Consistent P m p) :
    TendstoInMeasure P (fun n ω ↦ (D.information (m n ω))⁻¹) atTop
      (fun _ ↦ (D.information p)⁻¹)

theorem inverse_information_stronglyConsistent {p : V} (hp : p ∈ D.domain) (hmin : D.MinimalAt p)
    {m : ℕ → Ω → V} (hm : StronglyConsistent P m p) :
    StronglyConsistent P (fun n ω ↦ (D.information (m n ω))⁻¹) (D.information p)⁻¹

theorem observed_directional_eq {p : V} (hp : p ∈ D.domain)
    {ν : Measure X} (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n) (ω : Ω) (h : V) :
    -(n : ℝ)⁻¹ * iteratedDeriv 2
      (fun t : ℝ ↦ sampleLogLikelihood sample D.logDensity n ω (p + t • h)) 0 =
      ⟪op (D.information p) h, h⟫

theorem observed_information_consistent {p : V} (hp : p ∈ D.domain)
    {m : ℕ → Ω → V} (hm : Consistent P m p) :
    TendstoInMeasure P (fun n ω ↦ D.information (m n ω)) atTop (fun _ ↦ D.information p)

theorem observed_directional_consistent {p : V} (hp : p ∈ D.domain)
    {ν : Measure X} (sample : IIDSample P ν) {m : ℕ → Ω → V}
    (hm : Consistent P m p) (h : V) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ -(n : ℝ)⁻¹ * iteratedDeriv 2
      (fun t : ℝ ↦ sampleLogLikelihood sample D.logDensity n ω (m n ω + t • h)) 0)
      atTop (fun _ ↦ ⟪op (D.information p) h, h⟫)
```

### Observed.lean

```lean
@[expose] noncomputable def observedInformation (sample : IIDSample P ν)
    (H : X → E → E →L[ℝ] E) (m : ℕ → Ω → E) (n : ℕ) (ω : Ω) : E →L[ℝ] E :=
  -empiricalMean sample (fun x ↦ H x (m n ω)) n ω

theorem LocalLikelihood.uniform_hessian_near_truth
    {p : InteriorPoint E} {ℓ : X → E → ℝ} {g : X → E → E}
    {H : X → E → E →L[ℝ] E} (h : LocalLikelihood (ν := ν) p ℓ g H)
    (sample : IIDSample P ν) (J : E →L[ℝ] E)
    (hmean : (∫ x, H x p.truth ∂ν) = -J) {c : ℝ} (hc : 0 < c) :
    ∃ r > 0, r ≤ h.radius ∧
      Tendsto (fun n ↦ P {ω | ∃ θ ∈ Metric.closedBall p.truth r,
        c ≤ ‖empiricalMean sample (fun x ↦ H x θ) n ω + J‖}) atTop (𝓝 0)

theorem LocalLikelihood.observed_information_consistent
    {p : InteriorPoint E} {ℓ : X → E → ℝ} {g : X → E → E}
    {H : X → E → E →L[ℝ] E} (h : LocalLikelihood (ν := ν) p ℓ g H)
    (sample : IIDSample P ν) (m : EstimatorSequence Ω E)
    (hcons : Consistent P m.estimate p.truth)
    (J : E →L[ℝ] E) (hmean : (∫ x, H x p.truth ∂ν) = -J) :
    TendstoInMeasure P (observedInformation sample H m.estimate) atTop (fun _ ↦ J)
```

### Wald.lean

```lean
theorem Efficient.wald_coordinate_coverage
    {m : ℕ → Ω → V} {p : V} {J : Matrix (Fin d) (Fin d) ℝ}
    (heff : Efficient P m p J) (i : Fin d) {v : ℕ → Ω → ℝ}
    (hv : TendstoInMeasure P v atTop (fun _ ↦ J⁻¹ i i))
    (hvm : ∀ n, AEMeasurable (v n) P) {z : ℝ} (hz : 0 ≤ z) :
    Tendsto (fun n ↦ P.real {ω | |m n ω i - p i| ≤ z * Real.sqrt (v n ω / n)}) atTop
      (𝓝 ((gaussianReal 0 1).real (Icc (-z) z)))

theorem Efficient.plugin_wald_coordinate_coverage
    {m : EstimatorSequence Ω V} {p : V} {I : V → Matrix (Fin d) (Fin d) ℝ}
    (heff : Efficient P m.estimate p (I p)) (hI : ContinuousAt I p)
    (i : Fin d) (hIm : Measurable (fun q ↦ (I q)⁻¹ i i))
    {z : ℝ} (hz : 0 ≤ z) :
    Tendsto (fun n ↦ P.real {ω | |m.estimate n ω i - p i| ≤
      z * Real.sqrt ((I (m.estimate n ω))⁻¹ i i / n)}) atTop
      (𝓝 ((gaussianReal 0 1).real (Icc (-z) z)))
```

