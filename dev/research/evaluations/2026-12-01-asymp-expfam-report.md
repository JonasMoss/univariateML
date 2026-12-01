# TASK-618 · Regular exponential-family asymptotics

The generic natural-coordinate theorem gives consistency and a centered
root-sample-size Gaussian limit with covariance equal to the inverse true
information. It applies to every measurable sequence whose probability of
failing to attain the likelihood maximum tends to zero. A separate theorem
proves that a global maximizer exists almost surely for all sufficiently large
sample sizes. The coordinate corollary pulls an arbitrary reported-coordinate
estimator back to the natural parameter domain and transports the limit with
the Jacobian. All five family targets and the lognormal stretch check in Lean.

## Route and derivatives

The model supplies a measurable sufficient statistic, a base measure, an
open convex natural domain, and a partition whose exponential density
integrates to one. Minimality at the truth is positive definiteness of the
statistic's covariance matrix. The implementation computes that matrix from
Mathlib's covariance bilinear form on the pushforward law of the statistic.
Each instance proves normalization and minimality for its own model.

For a fixed direction, the tilted moment-generating function is the
exponential of the partition difference on that line. The open domain gives
a neighborhood of zero on which the moment-generating function is finite.
`MGFAnalytic` gives square integrability and analytic directional cumulants,
and Taylor's theorem gives the pointwise root-sample-size expansion. The
first and second directional derivatives are the mean projection and its
variance. The latter is the quadratic form of the information matrix.
`RegularConcaveLikelihood.mle_limit` supplies the Gaussian limit, consistency,
and the inverse-information linear expansion. The route uses
one-dimensional differentiation throughout.

For eventual attainment, positive curvature and convexity give a strict
population likelihood gap on any sufficiently small sphere about the truth.
Compactness gives a positive minimum gap on that sphere. When the sample
statistic mean is close to its population value, the likelihood attains its
maximum in the interior of the corresponding closed ball. Concavity promotes
that local maximum to a global one. The strong law gives almost-sure eventual
attainment. The proof allows finite-sample nonexistence, including an all-zero
Poisson sample at a positive truth.

The map in the coordinate corollary points from natural to reported
coordinates. For its Jacobian matrix (A), the reported information is
((A^{-1})^\top I A^{-1}). The measurable right inverse on the reported
domain suffices to pull back the estimators. The criterion can differ by a
data-dependent term that is constant in the parameter.

## Public interface

The excerpts use the local notation of their modules. In particular, `V` is
`EuclideanSpace ℝ (Fin d)` in the generic modules, and `op` is
`Matrix.toEuclideanCLM`. The `Efficient` predicate includes positive
definiteness and the centered root-sample-size Gaussian limit with
inverse-information covariance.

### Natural coordinates

```lean
structure Model (X : Type*) [MeasurableSpace X] (d : ℕ) where
  base : Measure X
  statistic : X → EuclideanSpace ℝ (Fin d)
  measurable_statistic : Measurable statistic
  domain : Set (EuclideanSpace ℝ (Fin d))
  isOpen_domain : IsOpen domain
  convex_domain : Convex ℝ domain
  partition : EuclideanSpace ℝ (Fin d) → ℝ
  normalized : ∀ p ∈ domain,
    (∫⁻ x, ENNReal.ofReal (Real.exp (⟪statistic x, p⟫ - partition p)) ∂base) = 1

@[expose] def MinimalAt (p : V) : Prop := (F.information p).PosDef

theorem partition_derivatives {p : V} (hp : p ∈ F.domain) (h : V) :
    deriv (fun t : ℝ ↦ F.partition (p + t • h)) 0 =
      ⟪(∫ x, F.statistic x ∂F.law p), h⟫ ∧
    iteratedDeriv 2 (fun t : ℝ ↦ F.partition (p + t • h)) 0 =
      ⟪op (F.information p) h, h⟫

theorem regular {p : V} (hp : p ∈ F.domain) (hmin : F.MinimalAt p)
    {P : Measure Ω} [IsProbabilityMeasure P] (sample : IIDSample P (F.law p)) :
    RegularConcaveLikelihood sample (F.parameter p hp) F.logDensity (F.score p)
      (F.information p)

theorem mle_limit {p : V} (hp : p ∈ F.domain) (hmin : F.MinimalAt p)
    {P : Measure Ω} [IsProbabilityMeasure P] (sample : IIDSample P (F.law p))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample F.logDensity F.domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (F.information p)

theorem ae_eventually_exists_mle {p : V} (hp : p ∈ F.domain) (hmin : F.MinimalAt p)
    {P : Measure Ω} [IsProbabilityMeasure P] (sample : IIDSample P (F.law p)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      ∃ q ∈ F.domain, IsMaxOn (sampleLogLikelihood sample F.logDensity n ω) F.domain q
```

### Reported coordinates

```lean
theorem mle_limit_reparam (F : Model X d) {p : V} (hp : p ∈ F.domain)
    (hmin : F.MinimalAt p) {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P (F.law p)) {D : Set V} {φ ψ : V → V}
    (hφ : MapsTo φ F.domain D) (hψ : MapsTo ψ D F.domain)
    (hinv : ∀ y ∈ D, φ (ψ y) = y) (hmφ : Measurable φ) (hmψ : Measurable ψ)
    {A : Matrix (Fin d) (Fin d) ℝ} (hA : IsUnit A)
    (hd : HasFDerivAt φ (op A) p) {L : X → V → ℝ}
    (hL : ∀ n, ∀ᵐ ω ∂P, ∃ c : ℝ, EqOn
      (sampleLogLikelihood sample L n ω ∘ φ)
      (fun q ↦ sampleLogLikelihood sample F.logDensity n ω q + c) F.domain)
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample L D m) :
    Consistent P m.estimate (φ p) ∧
      Efficient P m.estimate (φ p) (Reparam.targetInformation A (F.information p))
```

### Instance comparisons

#### Gamma

```lean
theorem law_eq {p : V} (hp : 0 < p 0 ∧ 0 < p 1) :
    model.law p = gammaMeasure (p 0) (p 1)

theorem information_eq {p : V} (hp : 0 < p 0 ∧ 0 < p 1) :
    model.information p = information p

theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (hp : 0 < p 0 ∧ 0 < p 1) (sample : IIDSample P (gammaMeasure (p 0) (p 1)))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity (parameter p hp.1 hp.2).domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

#### Beta

```lean
theorem law_eq {p : V} (hp : 0 < p 0 ∧ 0 < p 1) :
    model.law p = betaMeasure (p 0) (p 1)

theorem information_eq {p : V} (hp : 0 < p 0 ∧ 0 < p 1) :
    model.information p = information p

theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (hp : 0 < p 0 ∧ 0 < p 1) (sample : IIDSample P (betaMeasure (p 0) (p 1)))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity (parameter p hp.1 hp.2).domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

#### InvGauss

```lean
theorem information_eq {p : V} (hp : p ∈ positiveQuadrant) :
    model.information p = naturalInformation p

theorem target_information_eq {p : V} (hp : p ∈ positiveQuadrant) :
    Reparam.targetInformation (meanShapeJacobian p) (model.information (toNatural p)) =
      information p

theorem mle_limit_mean_shape {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ positiveQuadrant)
    (sample : IIDSample P (model.law (toNatural p))) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity positiveQuadrant m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

#### Normal

```lean
noncomputable def information (v : ℝ) : Matrix (Fin 2) (Fin 2) ℝ :=
  Matrix.diagonal ![v⁻¹, (2 * v^2)⁻¹]

theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ domain)
    (sample : IIDSample P (gaussianReal (r 0) (Real.toNNReal (r 1))))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (information (r 1))
```

#### Poisson

```lean
theorem law_eq_rate {r : V} (hr : r ∈ rateDomain) :
    model.law (toNatural r) = poissonMeasure (Real.toNNReal (r 0))

theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ rateDomain) (sample : IIDSample P (poissonMeasure (Real.toNNReal (r 0))))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity rateDomain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (Matrix.diagonal (fun _ ↦ (r 0)⁻¹))
```

#### Lognormal

```lean
theorem law_map_coe_eq_withDensity {r : V} (hr : r ∈ Normal.domain) :
    (law r).map (fun y : Positive ↦ (y : ℝ)) =
      (volume.restrict Positive).withDensity
        (fun y ↦ ENNReal.ofReal (Real.exp (logDensity y r)))

theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ Normal.domain) (sample : IIDSample P (law r))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample (fun y : Positive ↦ logDensity y) Normal.domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (Normal.information (r 1))
```

### Change of observations

```lean
theorem map_withDensity_equiv (e : X ≃ᵐ Y) {f : X → ℝ≥0∞} (hf : Measurable f) :
    (ν.withDensity f).map e = (ν.map e).withDensity (f ∘ e.symm)

theorem isMaxOn_mapObservations_iff (sample : IIDSample P ν) (e : X ≃ᵐ Y)
    {L : X → Θ → ℝ} {K : Y → Θ → ℝ} {D : Set Θ} {c : Y → ℝ}
    (hK : ∀ x θ, θ ∈ D → K (e x) θ = L x θ + c (e x))
    (n : ℕ) (ω : Ω) {θ : Θ} (hθ : θ ∈ D) :
    IsMaxOn (sampleLogLikelihood (sample.mapObservations e.measurable) K n ω) D θ ↔
      IsMaxOn (sampleLogLikelihood sample L n ω) D θ

theorem maximizesInProbability_mapObservations_iff [MeasurableSpace Θ]
    (sample : IIDSample P ν) (e : X ≃ᵐ Y)
    {L : X → Θ → ℝ} {K : Y → Θ → ℝ} {D : Set Θ} {c : Y → ℝ}
    (hK : ∀ x θ, θ ∈ D → K (e x) θ = L x θ + c (e x))
    (m : EstimatorSequence Ω Θ) :
    MaximizesInProbability (sample.mapObservations e.measurable) K D m ↔
      MaximizesInProbability sample L D m
```

## Instance cost

Counts include imports, comments, and blank lines. The existing leaves also
contain finite-sample results and measurable selectors, so the comparison is
between files with different scopes.

| Family | New instance | Existing leaf |
| --- | ---: | ---: |
| Gamma | 141 | 784 |
| Beta | 141 | 776 |
| InvGauss | 142 | 1137 |
| Normal | 369 | — |
| Poisson | 206 | — |
| Lognormal | 108 | — |

Gamma and beta put the parameter-free shape factors into the carrier and
use the existing reported coefficients as natural coordinates for that
carrier. They compare the original likelihood and the carrier likelihood
through the sample sum of the log carrier factors. Inverse Gaussian factors out
(x^{-3/2}), checks its natural matrix, and uses the existing Jacobian to
check the mean–shape matrix. Normal centers its statistic at the true mean
before computing the Hessian and converts back to mean and variance. Poisson
uses counting measure weighted by (1/k!) and transforms the log rate back
to the rate. Lognormal transports the normal argmax sets through the
exponential bijection and verifies the standard Lebesgue density with the
one-dimensional change-of-variables theorem.

## Shared modules and scope

The cross-checks use `import all` for the existing family leaves to access
their density identities, information forms, or opaque measure definitions.
Exporting narrow density and information-form lemmas from the gamma and beta
leaves, and a public natural-law density identity from inverse Gaussian,
would remove that dependency on their implementation imports.

The coordinate result reuses `Reparam.efficient_map`. If other families need
to start with arbitrary reported-coordinate estimators, the pullback argument
and the allowance for additive criterion constants could move to
`Reparam.Concave`. The observation-map API could move to `Basic.Model`
once it has another consumer. The aggregate imports are left for integration.

Every moment identity, Taylor bound, and instance information formula
used by the results is proved. The partition theorem states directional
derivatives and their matrix representation. A separate Fréchet Hessian API,
finite-sample existence criteria, and measurable selection of a generic
maximizer are outside the proved interface.

## Verification

Each module was checked with the requested CPU wrapper and
`LEAN_NUM_THREADS=1`. The table records the clean individual checks using
`/usr/bin/time -f '%e s %M KB'`. Times are wall-clock seconds and memory is
peak resident set size in KB.

| Module | Seconds | Peak RSS (KB) |
| --- | ---: | ---: |
| `Basic` | 4.38 | 1,879,944 |
| `Coordinates` | 2.39 | 1,788,820 |
| `Gamma` | 2.27 | 1,817,096 |
| `Beta` | 2.32 | 1,815,480 |
| `InvGauss` | 2.19 | 1,808,368 |
| `Normal` | 4.29 | 1,868,468 |
| `Poisson` | 2.56 | 1,822,980 |
| `DataTransform` | 1.86 | 1,773,996 |
| `Lognormal` | 2.04 | 1,786,084 |

The slowest modules were `Basic` (4.38 s), `Normal` (4.29 s). The peak individual check was
`Basic` at 1,879,944 KB.

The integrated `lake build Asymptotics` with all nine modules temporarily
imported completed successfully (7,952 jobs, 22.04 s, 1,581,092 KB peak RSS).
The final repeat with the same temporary imports completed successfully in
3.13 s at 888,788 KB peak RSS. The temporary imports were removed, and
`git diff --exit-code dev/lean/Asymptotics.lean` returned zero.
