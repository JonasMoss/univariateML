# Lean asymptotics pilot

TASK-609 formalizes the convex route to regular interior MLE asymptotics and applies it to gamma with both shape and rate free. The gamma MLE exists uniquely almost surely for each sample size at least two. A measurable maximizing sequence exists. Every measurable sequence that maximizes with probability tending to one has the inverse-Fisher linear expansion, is consistent, and converges on the root-sample-size scale to the centered Gaussian with inverse-Fisher covariance.

## Module layout

| Module | Role |
| --- | --- |
| `Asymptotics.Basic.Model` | I.i.d. sampling on a general measurable observation space, measurable estimator sequences, an interior truth, consistency, the local scale, and Gaussian efficiency in finite-dimensional Euclidean space |
| `Asymptotics.Basic.Limit` | The i.i.d. vector CLT through Cramér–Wold and the scalar CLT, including zero-variance projections |
| `Asymptotics.Convex.Uniform` | Pointwise convergence in probability of convex criteria implies uniform convergence in probability on compacts |
| `Asymptotics.Convex.Argmin` | Deterministic localization on a sphere and convergence in probability for a tight quadratic comparison |
| `Asymptotics.Convex.Quadratic` | Positive definiteness gives a uniform quadratic gap and the comparison center is the negative inverse image of the linear coefficient |
| `Asymptotics.Convex.Expansion` | The one-observation mean and variance route to a pointwise sample expansion |
| `Asymptotics.Convex.Likelihood` | Local scaled domains, asymptotic linearity, consistency, and transfer of the transformed-score limit |
| `Asymptotics.Convex.Gaussian` | The regular likelihood hypothesis structure and its efficient Gaussian MLE theorem |
| `Asymptotics.Families.Gamma` | The gamma tilt, score, information, remainder, finite-sample existence, measurable MLE, and asymptotic results |
| `Asymptotics` | Root module for the new library |

## Mapping to Hjort–Pollard

- **Lemma 1.** `convex_uniform_in_probability` admits an open limit domain and convex domains that can vary with sample size. Each point of the limit domain must be in those domains eventually. The proof uses a simplex near each point, an upper bound from its vertices, and a lower bound from reflection through its center. Compactness produces finitely many evaluation points and a union bound controls the bad event. The bad event is stated with a witness in the compact set and uses Mathlib's measure of arbitrary sets. [Hjort and Pollard, Lemma 1](https://arxiv.org/abs/1107.3806)
- **Lemma 2 and the Basic Corollary.** `dist_lt_of_min_on_of_sphere_lt` gives the segment argument. The stochastic theorem uses a uniform quadratic growth bound, an eventually bounded-in-probability center, and the pointwise limit of the criterion after subtracting its random linear term. `quadratic_argmin_in_probability` specializes to a symmetric positive definite operator and a tight linear coefficient. A random additive constant can be subtracted from the criterion without changing optimality. The local domains must eventually contain each compact set, and optimality may fail on an event whose probability tends to zero. [Hjort and Pollard, Lemma 2 and Basic Corollary](https://arxiv.org/abs/1107.3806)
- **Theorem 2.1.** Use the negative log-likelihood increment for the criterion and the negative score for the paper's linear coefficient. The paper's quadratic expansion of the mean and its `o(‖h‖²)` remainder variance imply convergence of the scaled remainder mean and vanishing summed variance in each fixed direction. `likelihood_pointwise_of_moments` proves the resulting pointwise convergence by Chebyshev. The expected expansion alone leaves the random fluctuations uncontrolled. `ConcaveLikelihoodLocal` takes the resulting pointwise convergence directly and accepts any transformed-score limit law. `RegularConcaveLikelihood` supplies the correctly specified likelihood case where the score covariance and curvature are the same positive definite matrix. The sample process criterion is convex on the scaled domain, and each compact set fits in that domain eventually because the truth is interior. The proof uses Mathlib's Slutsky theorem to transfer the score limit to the estimator. [Hjort and Pollard, Theorem 2.1](https://arxiv.org/abs/1107.3806)

## Gamma and deviations

The gamma proof uses the log partition function in shape–rate order. Normalization and convexity of the exponential give joint concavity of the log density. Exponential tilting gives the cumulant generating function of each sufficient-statistic projection, so its first two derivatives give the mean and variance. The variance is positive in every nonzero direction. The gamma density is positive on the positive half-line, and a continuous statistic of the form `u log x - v x` can only be constant there when both coefficients vanish. The resulting information matrix has entries `ψ′(a)`, `−1/r`, and `a/r²`. Evaluating positivity in direction `(1, r/a)` gives `a ψ′(a) > 1` directly for the derivative of digamma. Taylor expansion of the log partition gives the pointwise remainder, which is deterministic after the score is subtracted.

The finite-sample existence criterion reuses the specific repository theorem in `UnivariateML.Family.Gamma`. It applies to positive observations and nonempty samples. For i.i.d. gamma observations, two observations differ almost surely by absolute continuity and independence. The measurable estimator uses the inverse of the strictly decreasing profile score gap on the positive half-line and measurable versions of the observations. The extension outside positive samples and at sample sizes zero and one provides a total measurable sequence. Likelihood comparisons and the limit theorem use the original observations.

The formal argmin statement allows varying domains and asymptotically negligible failures of optimality. The MLE structure assumes a measurable score and the stochastic pointwise expansion rather than differentiability of the log density for every model. The gamma leaf separately verifies that its score is the directional derivative. The regular theorem is pointwise in the true parameter. Wald consistency, alternative MLE routes, nonregular regimes, and other families are outside this pilot.

## Conventions for follow-up modules

- Import the narrowest module that provides the interface. Use `Basic.Model` for shared model vocabulary and import convex modules only for the convex route.
- Keep public statements stable and add characterization lemmas when a consumer needs more information. Use `@[expose]` only where downstream proofs need definitional reduction.
- Keep observation laws, sample spaces, and canonical limit laws explicit. Work with `EuclideanSpace ℝ (Fin d)` at the matrix-covariance boundary.
- Use `EstimatorSequence` for measurable sequences and state attainment or its failure probability separately. Discharge interior and covariance hypotheses at the family leaf.
- For a new concave likelihood, supply the pointwise expansion directly when algebra makes the remainder deterministic, or use the one-observation moment result. Mathlib already provides Slutsky and the scalar CLT; the pilot provides their vector-estimation interface.

## Lean verification

Each module passed a separate check from `dev/lean` using the requested CPU reservation, `nice -n 10`, `LEAN_NUM_THREADS=1`, and `lake env lean <file>`. The measurements are elapsed wall time and maximum resident set size as printed by `/usr/bin/time -f '%e s %M KB'`.

| Module | Wall time | Maximum RSS (KB) |
| --- | ---: | ---: |
| `Basic.Model` | 1.56 s | 1,646,112 |
| `Basic.Limit` | 1.71 s | 1,605,668 |
| `Convex.Uniform` | 2.04 s | 1,513,832 |
| `Convex.Argmin` | 2.03 s | 1,508,260 |
| `Convex.Quadratic` | 2.16 s | 1,536,644 |
| `Convex.Expansion` | 1.94 s | 1,669,836 |
| `Convex.Likelihood` | 3.27 s | 1,702,896 |
| `Convex.Gaussian` | 4.74 s | 1,713,572 |
| `Families.Gamma` | 4.12 s | 1,777,672 |
| `Asymptotics` | 1.47 s | 1,630,292 |

`Convex.Gaussian` took the longest. `Families.Gamma` had the highest individual peak RSS, approximately 1.70 GiB. The final `lake build Asymptotics` completed successfully with **7,840 jobs**, including cached dependency jobs, in **15.19 s** with **1,605,360 KB** maximum RSS reported by the wrapper. The build had no warnings and used the existing Mathlib cache. The declarations contain no proof placeholders.

The pilot closes all three targets. Future modules can add other families and routes against the public interfaces below.

## Public interface

The declarations below reproduce the public signatures in their defining modules. The root module has no declarations of its own.

### `Asymptotics.Basic.Model`

```lean
structure IIDSample {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    (P : Measure Ω) (ν : Measure X) where
  obs : ℕ → Ω → X
  independent : iIndepFun obs P
  law : ∀ i, HasLaw (obs i) ν P

structure EstimatorSequence (Ω E : Type*) [MeasurableSpace Ω] [MeasurableSpace E] where
  estimate : ℕ → Ω → E
  measurable_estimate : ∀ n, Measurable (estimate n)

structure InteriorPoint (E : Type*) [TopologicalSpace E] where
  domain : Set E
  isOpen_domain : IsOpen domain
  truth : E
  truth_mem : truth ∈ domain

@[expose] def Consistent (P : Measure Ω) (estimate : ℕ → Ω → E) (truth : E) : Prop

@[expose] noncomputable def rootNError (estimate : ℕ → Ω → E) (truth : E) (n : ℕ) (ω : Ω) : E

@[expose] def AsymptoticallyNormal {d : ℕ} (P : Measure Ω) [IsProbabilityMeasure P]
    (estimate : ℕ → Ω → EuclideanSpace ℝ (Fin d)) (truth : EuclideanSpace ℝ (Fin d))
    (covariance : Matrix (Fin d) (Fin d) ℝ) : Prop

@[expose] noncomputable def Efficient {d : ℕ} (P : Measure Ω) [IsProbabilityMeasure P]
    (estimate : ℕ → Ω → EuclideanSpace ℝ (Fin d)) (truth : EuclideanSpace ℝ (Fin d))
    (information : Matrix (Fin d) (Fin d) ℝ) : Prop

theorem IIDSample.identDistrib {X : Type*} [MeasurableSpace X]
    {P : Measure Ω} {ν : Measure X} (sample : IIDSample P ν) (i j : ℕ) :
    IdentDistrib (sample.obs i) (sample.obs j) P P
```

### `Asymptotics.Basic.Limit`

```lean
theorem iid_vector_clt {X : ℕ → Ω → E} {Z : Ω' → E}
    (hind : iIndepFun X P) (hiid : ∀ n, IdentDistrib (X n) (X 0) P P)
    (hZ : HasGaussianLaw Z Q)
    (h₂ : ∀ t : E, MemLp (fun ω ↦ ⟪X 0 ω, t⟫) 2 P)
    (hmean : ∀ t : E, (∫ ω, ⟪X 0 ω, t⟫ ∂P) = 0)
    (hZmean : ∀ t : E, (∫ ω, ⟪Z ω, t⟫ ∂Q) = 0)
    (hvar : ∀ t : E, Var[fun ω ↦ ⟪Z ω, t⟫; Q] = Var[fun ω ↦ ⟪X 0 ω, t⟫; P]) :
    TendstoInDistribution
      (fun (n : ℕ) ω ↦ (Real.sqrt (n : ℝ))⁻¹ • ∑ i ∈ Finset.range n, X i ω)
      atTop Z (fun _ ↦ P) Q
```

### `Asymptotics.Convex.Uniform`

```lean
theorem convex_uniform_in_probability {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {D : Set E} (hD : IsOpen D) {Dₙ : ℕ → Set E}
    (hdom : ∀ x ∈ D, ∀ᶠ n in atTop, x ∈ Dₙ n)
    {A : ℕ → Ω → E → ℝ} {f : E → ℝ} (hf : ConvexOn ℝ D f)
    (hA : ∀ n ω, ConvexOn ℝ (Dₙ n) (A n ω))
    (hpoint : ∀ x ∈ D, TendstoInMeasure P (fun n ω ↦ A n ω x) atTop (fun _ ↦ f x))
    {K : Set E} (hK : IsCompact K) (hKD : K ⊆ D) {ε : ℝ} (hε : 0 < ε) :
    Tendsto (fun n ↦ P {ω | ∃ x ∈ K, ε ≤ |A n ω x - f x|}) atTop (𝓝 0)
```

### `Asymptotics.Convex.Argmin`

```lean
@[expose] def BoundedInProbability {Ω : Type*} [MeasurableSpace Ω]
    (P : Measure Ω) (X : ℕ → Ω → E) : Prop

theorem dist_lt_of_min_on_of_sphere_lt {D : Set E} {A : E → ℝ} {b m : E} {δ : ℝ}
    (hA : ConvexOn ℝ D A) (hb : b ∈ D) (hm : m ∈ D) (hmin : IsMinOn A D m)
    (hδ : 0 < δ) (hs : ∀ x ∈ Metric.sphere b δ, x ∈ D → A b < A x) :
    dist m b < δ

theorem convex_argmin_in_probability {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {D : ℕ → Set E} (hD : ∀ K : Set E, IsCompact K → ∀ᶠ n in atTop, K ⊆ D n)
    {A : ℕ → Ω → E → ℝ} (hA : ∀ n ω, ConvexOn ℝ (D n) (A n ω))
    {q : E → ℝ} (hq : ConvexOn ℝ univ q) (L : ℕ → Ω → E →ₗ[ℝ] ℝ)
    (hpoint : ∀ x, TendstoInMeasure P (fun n ω ↦ A n ω x - L n ω x) atTop (fun _ ↦ q x))
    {b m : ℕ → Ω → E} (hb : BoundedInProbability P b)
    {κ : ℝ} (hκ : 0 < κ)
    (hgrowth : ∀ n ω x, κ * ‖x - b n ω‖ ^ 2 ≤
      (q x + L n ω x) - (q (b n ω) + L n ω (b n ω)))
    (hmin : Tendsto (fun n ↦ P {ω | ¬ (m n ω ∈ D n ∧ IsMinOn (A n ω) (D n) (m n ω))})
      atTop (𝓝 0)) :
    TendstoInMeasure P (fun n ω ↦ m n ω - b n ω) atTop (fun _ ↦ 0)
```

### `Asymptotics.Convex.Quadratic`

```lean
theorem exists_quadratic_lower_bound (J : E →L[ℝ] E)
    (hJ : ∀ x : E, x ≠ 0 → 0 < ⟪J x, x⟫) :
    ∃ k : ℝ, 0 < k ∧ ∀ x : E, k * ‖x‖ ^ 2 ≤ ⟪J x, x⟫

theorem convex_quadratic (J : E →L[ℝ] E)
    (hsym : ∀ x y, ⟪J x, y⟫ = ⟪J y, x⟫)
    (hpos : ∀ x, 0 ≤ ⟪J x, x⟫) :
    ConvexOn ℝ univ (fun x ↦ ⟪J x, x⟫ / 2)

theorem quadratic_growth (J : E →L[ℝ] E)
    (hsym : ∀ x y, ⟪J x, y⟫ = ⟪J y, x⟫) {k : ℝ}
    (hpos : ∀ x, k * ‖x‖ ^ 2 ≤ ⟪J x, x⟫) {b u : E} (hb : J b = u) (x : E) :
    (k / 2) * ‖x - b‖ ^ 2 ≤
      (⟪J x, x⟫ / 2 - ⟪u, x⟫) - (⟪J b, b⟫ / 2 - ⟪u, b⟫)

theorem quadratic_argmin_in_probability {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {D : ℕ → Set E} (hD : ∀ K : Set E, IsCompact K → ∀ᶠ n in atTop, K ⊆ D n)
    {A : ℕ → Ω → E → ℝ} (hA : ∀ n ω, ConvexOn ℝ (D n) (A n ω))
    (J : E ≃L[ℝ] E) (hsym : ∀ x y, ⟪J x, y⟫ = ⟪J y, x⟫)
    (hpos : ∀ x, x ≠ 0 → 0 < ⟪J x, x⟫)
    {U m : ℕ → Ω → E} (hU : BoundedInProbability P U)
    (hpoint : ∀ h, TendstoInMeasure P
      (fun n ω ↦ A n ω h - ⟪U n ω, h⟫) atTop (fun _ ↦ ⟪J h, h⟫ / 2))
    (hmin : Tendsto (fun n ↦ P {ω | ¬ (m n ω ∈ D n ∧ IsMinOn (A n ω) (D n) (m n ω))})
      atTop (𝓝 0)) :
    TendstoInMeasure P (fun n ω ↦ m n ω + J.symm (U n ω)) atTop (fun _ ↦ 0)
```

### `Asymptotics.Convex.Expansion`

```lean
theorem iid_sum_tendstoInMeasure_of_moments (sample : IIDSample P ν)
    {R : ℕ → X → ℝ} (hR : ∀ n, Measurable (R n)) (h₂ : ∀ n, MemLp (R n) 2 ν)
    {q : ℝ}
    (hmean : Tendsto (fun n : ℕ ↦ (n : ℝ) * ∫ x, R n x ∂ν) atTop (𝓝 q))
    (hvar : Tendsto (fun n : ℕ ↦ (n : ℝ) * Var[R n; ν]) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n ω ↦ ∑ i ∈ Finset.range n, R n (sample.obs i ω))
      atTop (fun _ ↦ q)

@[expose] def likelihoodRemainder (logDensity : X → E → ℝ) (score : X → E)
    (truth h : E) (x : X) : ℝ

theorem likelihood_pointwise_of_moments (sample : IIDSample P ν)
    (logDensity : X → E → ℝ) (score : X → E) (truth h : E) {q : ℝ}
    (hR : ∀ n : ℕ, Measurable
      (likelihoodRemainder logDensity score truth ((Real.sqrt (n : ℝ))⁻¹ • h)))
    (h₂ : ∀ n : ℕ, MemLp
      (likelihoodRemainder logDensity score truth ((Real.sqrt (n : ℝ))⁻¹ • h)) 2 ν)
    (hmean : Tendsto (fun n : ℕ ↦ (n : ℝ) *
      ∫ x, likelihoodRemainder logDensity score truth ((Real.sqrt (n : ℝ))⁻¹ • h) x ∂ν)
      atTop (𝓝 q))
    (hvar : Tendsto (fun n : ℕ ↦ (n : ℝ) *
      Var[likelihoodRemainder logDensity score truth ((Real.sqrt (n : ℝ))⁻¹ • h); ν])
      atTop (𝓝 0)) :
    TendstoInMeasure P
      (fun n ω ↦ (∑ i ∈ Finset.range n, (logDensity (sample.obs i ω) truth -
        logDensity (sample.obs i ω) (truth + (Real.sqrt (n : ℝ))⁻¹ • h))) +
        ⟪(Real.sqrt (n : ℝ))⁻¹ • ∑ i ∈ Finset.range n, score (sample.obs i ω), h⟫)
      atTop (fun _ ↦ q)
```

### `Asymptotics.Convex.Likelihood`

```lean
structure ConcaveLikelihoodLocal {X : Type*} [MeasurableSpace X] {ν : Measure X}
    (sample : IIDSample P ν) (parameter : InteriorPoint E) where
  logDensity : X → E → ℝ
  concave : ∀ x, ConcaveOn ℝ parameter.domain (logDensity x)
  score : X → E
  inverseHessian : E →L[ℝ] E
  quadratic : E → ℝ
  convex_quadratic : ConvexOn ℝ univ quadratic
  curvature : ℝ
  curvature_pos : 0 < curvature
  growth : ∀ u h : E, curvature * ‖h - inverseHessian u‖ ^ 2 ≤
    (quadratic h - ⟪u, h⟫) -
      (quadratic (inverseHessian u) - ⟪u, inverseHessian u⟫)
  pointwise : ∀ h : E, TendstoInMeasure P
    (fun n ω ↦
      (∑ i ∈ Finset.range n, (logDensity (sample.obs i ω) parameter.truth -
        logDensity (sample.obs i ω) (parameter.truth + (Real.sqrt (n : ℝ))⁻¹ • h))) +
      ⟪(Real.sqrt (n : ℝ))⁻¹ • ∑ i ∈ Finset.range n, score (sample.obs i ω), h⟫)
    atTop (fun _ ↦ quadratic h)

@[expose] def sampleLogLikelihood {X : Type*} [MeasurableSpace X] {ν : Measure X}
    (sample : IIDSample P ν) (logDensity : X → E → ℝ) (n : ℕ) (ω : Ω) (θ : E) : ℝ

@[expose] noncomputable def normalizedScore {X : Type*} [MeasurableSpace X] {ν : Measure X}
    (sample : IIDSample P ν) (score : X → E) (n : ℕ) (ω : Ω) : E

theorem concave_mle_limit {X Ω' : Type*} [MeasurableSpace X] [MeasurableSpace Ω']
    {ν : Measure X} {Q : Measure Ω'} [IsProbabilityMeasure Q] {Z : Ω' → E}
    {sample : IIDSample P ν} {parameter : InteriorPoint E}
    (H : ConcaveLikelihoodLocal sample parameter) (m : EstimatorSequence Ω E)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ parameter.domain ∧
      IsMaxOn (sampleLogLikelihood sample H.logDensity n ω) parameter.domain (m.estimate n ω))})
      atTop (𝓝 0))
    (hCLT : TendstoInDistribution
      (fun n ω ↦ H.inverseHessian (normalizedScore sample H.score n ω)) atTop Z (fun _ ↦ P) Q) :
    TendstoInMeasure P
      (fun n ω ↦ rootNError m.estimate parameter.truth n ω -
        H.inverseHessian (normalizedScore sample H.score n ω)) atTop (fun _ ↦ 0) ∧
      Consistent P m.estimate parameter.truth ∧
      TendstoInDistribution (rootNError m.estimate parameter.truth) atTop Z (fun _ ↦ P) Q
```

### `Asymptotics.Convex.Gaussian`

Here `E` abbreviates `EuclideanSpace ℝ (Fin d)` and `operator` abbreviates `Matrix.toEuclideanCLM` at those coordinates.

```lean
structure RegularConcaveLikelihood (sample : IIDSample P ν) (parameter : InteriorPoint E)
    (logDensity : X → E → ℝ) (score : X → E) (J : Matrix (Fin d) (Fin d) ℝ) : Prop where
  concave : ∀ x, ConcaveOn ℝ parameter.domain (logDensity x)
  posDef : J.PosDef
  measurable_score : Measurable score
  square_integrable : ∀ t : E, MemLp (fun x ↦ ⟪score x, t⟫) 2 ν
  centered : ∀ t : E, (∫ x, ⟪score x, t⟫ ∂ν) = 0
  variance : ∀ t : E, Var[fun x ↦ ⟪score x, t⟫; ν] = ⟪operator J t, t⟫
  pointwise : ∀ h : E, TendstoInMeasure P
    (fun n ω ↦
      (∑ i ∈ Finset.range n, (logDensity (sample.obs i ω) parameter.truth -
        logDensity (sample.obs i ω) (parameter.truth + (Real.sqrt (n : ℝ))⁻¹ • h))) +
      ⟪normalizedScore sample score n ω, h⟫)
    atTop (fun _ ↦ ⟪operator J h, h⟫ / 2)

theorem RegularConcaveLikelihood.mle_limit
    {sample : IIDSample P ν} {parameter : InteriorPoint E}
    {logDensity : X → E → ℝ} {score : X → E} {J : Matrix (Fin d) (Fin d) ℝ}
    (H : RegularConcaveLikelihood sample parameter logDensity score J)
    (m : EstimatorSequence Ω E)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ parameter.domain ∧
      IsMaxOn (sampleLogLikelihood sample logDensity n ω) parameter.domain (m.estimate n ω))})
      atTop (𝓝 0)) :
    TendstoInMeasure P
      (fun n ω ↦ rootNError m.estimate parameter.truth n ω -
        operator J⁻¹ (normalizedScore sample score n ω)) atTop (fun _ ↦ 0) ∧
      Consistent P m.estimate parameter.truth ∧ Efficient P m.estimate parameter.truth J
```

### `Asymptotics.Families.Gamma`

Here `E` abbreviates `EuclideanSpace ℝ (Fin 2)` in shape–rate order.

```lean
noncomputable def logPartition (p : ℝ × ℝ) : ℝ

noncomputable def directionStatistic (h : ℝ × ℝ) (x : ℝ) : ℝ

theorem gamma_exponential_tilt {p h : ℝ × ℝ} {t : ℝ}
    (hp : p ∈ UnivariateML.Gamma.domain) (hz : p + t • h ∈ UnivariateML.Gamma.domain) :
    Integrable (fun x ↦ Real.exp (t * directionStatistic h x)) (gammaMeasure p.1 p.2) ∧
    (∫ x, Real.exp (t * directionStatistic h x) ∂gammaMeasure p.1 p.2) =
      Real.exp (logPartition (p + t • h) - logPartition p)

theorem directional_partition_moments {p : ℝ × ℝ} (hp : p ∈ UnivariateML.Gamma.domain)
    (h : ℝ × ℝ) :
    MemLp (directionStatistic h) 2 (gammaMeasure p.1 p.2) ∧
    deriv (fun t : ℝ ↦ logPartition (p + t • h)) 0 =
      (∫ x, directionStatistic h x ∂gammaMeasure p.1 p.2) ∧
    iteratedDeriv 2 (fun t : ℝ ↦ logPartition (p + t • h)) 0 =
      Var[directionStatistic h; gammaMeasure p.1 p.2]

theorem directional_variance_pos {p h : ℝ × ℝ} (hp : p ∈ UnivariateML.Gamma.domain)
    (hh : h ≠ 0) : 0 < Var[directionStatistic h; gammaMeasure p.1 p.2]

theorem directional_variance_eq {p : ℝ × ℝ} (hp : p ∈ UnivariateML.Gamma.domain)
    (h : ℝ × ℝ) :
    Var[directionStatistic h; gammaMeasure p.1 p.2] =
      deriv UnivariateML.Gamma.digamma p.1 * h.1 ^ 2 -
        2 * h.1 * h.2 / p.2 + p.1 * h.2 ^ 2 / p.2 ^ 2

theorem one_lt_shape_mul_digamma_deriv {p : ℝ × ℝ} (hp : p ∈ UnivariateML.Gamma.domain) :
    1 < p.1 * deriv UnivariateML.Gamma.digamma p.1

theorem partition_rootN_expansion {p : ℝ × ℝ} (hp : p ∈ UnivariateML.Gamma.domain)
    (h : ℝ × ℝ) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) *
      (logPartition (p + (Real.sqrt (n : ℝ))⁻¹ • h) - logPartition p -
        (Real.sqrt (n : ℝ))⁻¹ * ∫ x, directionStatistic h x ∂gammaMeasure p.1 p.2))
      atTop (𝓝 (Var[directionStatistic h; gammaMeasure p.1 p.2] / 2))

theorem logDensity_concave (x : ℝ) :
    ConcaveOn ℝ UnivariateML.Gamma.domain
      (fun p ↦ UnivariateML.Gamma.logDensity p.1 p.2 x)

theorem exists_mle_iff_nonconstant {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    (∃ p ∈ UnivariateML.Gamma.domain,
      IsMaxOn (fun q ↦ UnivariateML.Gamma.logLik x q.1 q.2) UnivariateML.Gamma.domain p) ↔
      ∃ i j, x i ≠ x j

theorem ae_exists_unique_mle {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {a r : ℝ} (ha : 0 < a) (hr : 0 < r)
    (sample : IIDSample P (gammaMeasure a r)) {n : ℕ} (hn : 2 ≤ n) :
    ∀ᵐ ω ∂P, ∃! p : ℝ × ℝ, p ∈ UnivariateML.Gamma.domain ∧
      IsMaxOn (fun q ↦ UnivariateML.Gamma.logLik (fun i : Fin n ↦ sample.obs i ω) q.1 q.2)
        UnivariateML.Gamma.domain p

@[expose] def parameter (p : E) (ha : 0 < p 0) (hr : 0 < p 1) : InteriorPoint E

@[expose] noncomputable def logDensity (x : ℝ) (p : E) : ℝ

@[expose] noncomputable def information (p : E) : Matrix (Fin 2) (Fin 2) ℝ

noncomputable def score (p : E) (x : ℝ) : E

theorem hasDerivAt_logDensity {p : E} (ha : 0 < p 0) (hr : 0 < p 1) (x : ℝ) (h : E) :
    HasDerivAt (fun t : ℝ ↦ logDensity x (p + t • h)) ⟪score p x, h⟫ 0

theorem regular {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : E} (ha : 0 < p 0) (hr : 0 < p 1)
    (sample : IIDSample P (gammaMeasure (p 0) (p 1))) :
    RegularConcaveLikelihood sample (parameter p ha hr) logDensity (score p) (information p)

theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : E} (ha : 0 < p 0) (hr : 0 < p 1)
    (sample : IIDSample P (gammaMeasure (p 0) (p 1))) (m : EstimatorSequence Ω E)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ (parameter p ha hr).domain ∧
      IsMaxOn (sampleLogLikelihood sample logDensity n ω) (parameter p ha hr).domain
        (m.estimate n ω))}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate p n ω -
      Matrix.toEuclideanCLM (𝕜 := ℝ) (information p)⁻¹ (normalizedScore sample (score p) n ω))
      atTop (fun _ ↦ 0) ∧ Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)

theorem exists_measurable_mle {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P]
    {p : E} (ha : 0 < p 0) (hr : 0 < p 1) (sample : IIDSample P (gammaMeasure (p 0) (p 1))) :
    ∃ m : EstimatorSequence Ω E, ∀ n ≥ 2, ∀ᵐ ω ∂P,
      m.estimate n ω ∈ (parameter p ha hr).domain ∧
      IsMaxOn (sampleLogLikelihood sample logDensity n ω) (parameter p ha hr).domain
        (m.estimate n ω)

theorem exists_efficient_mle {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P]
    {p : E} (ha : 0 < p 0) (hr : 0 < p 1) (sample : IIDSample P (gammaMeasure (p 0) (p 1))) :
    ∃ m : EstimatorSequence Ω E,
      (∀ n ≥ 2, ∀ᵐ ω ∂P, m.estimate n ω ∈ (parameter p ha hr).domain ∧
        IsMaxOn (sampleLogLikelihood sample logDensity n ω) (parameter p ha hr).domain
          (m.estimate n ω)) ∧
      Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```
