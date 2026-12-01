# Lean reparametrization and inverse Gaussian asymptotics

TASK-611 formalizes the delta method for measurable estimator sequences and the regular interior limit of the inverse Gaussian MLE with both mean and shape free. The mean–shape estimator exists measurably and attains the maximum almost surely at each sample size of at least two. It is consistent and has a centered Gaussian root-sample-size limit with covariance `diag(μ³/λ, 2λ²)`.

## Reparametrization

Maximizers transfer through any map onto the target parameter set, including when the likelihood identity holds only on the source parameter set. The delta method requires a measurable total map differentiable at the truth. Weak convergence makes the scaled errors bounded in probability and gives consistency. Together these control the scaled Fréchet remainder in probability. The continuous mapping theorem and Slutsky then give the transformed limit. The Gaussian specialization identifies the pushforward covariance as $D\Sigma D^\top$. The score chain rule identifies the target Fisher information by the directional variances of the transformed score, and `efficient_map` transfers the inverse-information limit for invertible $D$.

## Inverse Gaussian

The natural coefficients are $(a,b)=(\lambda/\mu^2,\lambda)$ on the positive quadrant, with inverse $(\sqrt{b/a},b)$. The log partition function is $\frac12\log(2\pi)-\frac12\log b-\sqrt{ab}$. Concavity follows from concavity of $\log b$ and of the geometric mean on the quadrant. The existing `UnivariateML.Family.ClosedForm` provides the full log likelihood, its optimizer, and the reciprocal-shape identity. The new law is the exponentiated singleton log likelihood on positive observations. Its normalization uses $x=t^{-2}$ and then a shifted-square Gaussian integral. The latter uses $t\mapsto ut-v/t$ and the symmetry under $t\mapsto v/(ut)$.

The exponential tilt identifies the first two directional derivatives of the log partition with the sufficient statistic's mean and variance. The centered statistic is the score. The natural Hessian quadratic is a sum of two squares with positive coefficients, so it is positive definite. Taylor's theorem yields the sample expansion with a deterministic remainder after removing the score. These are the hypotheses of `RegularConcaveLikelihood.mle_limit`, which invokes `concave_mle_limit`. The mean–shape result transfers the maximizing event and efficiency through the verified coordinate maps. The derivative in the original coordinates is also verified directly through the score chain rule. The information congruence reduces to $\operatorname{diag}(\lambda/\mu^3,1/(2\lambda^2))$.

Independent diffuse observations differ almost surely at indices zero and one. The closed-form estimator uses measurable versions of the observations and takes the value $(1,1)$ when its raw output leaves the positive quadrant. This gives a total measurable sequence and preserves both closed-form coefficients almost surely for every sample size at least two.

## Placement and scope

The reparametrization lemmas are independent of the convex route. `consistent_of_rootN_limit` and the tightness argument behind it belong in `Basic.Limit` if a second consumer needs them. The latter duplicates the private Portmanteau argument in `Convex.Likelihood`. The delta, Gaussian-map, optimizer, and Fisher chain rules fit the dedicated `Reparam` module. The Gamma and inverse Gaussian leaves use the same tilt-to-cumulant and Taylor patterns, which could become generic exponential-family lemmas if further leaves use them.

The family transfer theorem takes a measurable sequence valued in the positive quadrant everywhere. The constructed MLE supplies that condition by its total extension. The inverse Gaussian leaf proves consistency and efficiency in mean–shape coordinates. Its natural-coordinate linear expansion is available through the pilot theorem applied to `regular_natural`. The generic `concave_mle_map` wrapper gives an end-to-end transfer for a regular concave source model and a target likelihood agreeing almost surely on the source domain. Boundary points and non-concave arguments are outside the job's scope.

## Lean verification

The standalone checks ran from `dev/lean` with the CPU reservation wrapper, `nice -n 10`, and `LEAN_NUM_THREADS=1`. Times and maximum resident set sizes are from `/usr/bin/time -f '%e s %M KB'`. One Lean process ran at a time.

| Module | Wall time | Maximum RSS (KB) |
| --- | ---: | ---: |
| `Asymptotics.Reparam.Delta` | 10.77 s | 1,737,180 |
| `Asymptotics.Reparam.Concave` | 1.67 s | 1,662,984 |
| `Asymptotics.Families.InvGauss` | 21.41 s | 1,865,688 |

`InvGauss` was the slowest standalone check and had the highest measured RSS, approximately 1.78 GiB. The build checked the temporary root imports together. No proof placeholders are present in the new Lean files.

The final `lake build Asymptotics` succeeded without warnings with **7,850 jobs**, including cached dependencies. It took **17.48 s** and the wrapper reported **1,707,684 KB** maximum RSS. The temporary imports were removed and `git diff --exit-code dev/lean/Asymptotics.lean` passed. All requested targets are complete.

## Public interface

Public signatures are copied below. Proof and definition bodies are omitted.

### `Asymptotics.Reparam.Delta`

The general delta method uses normed real vector spaces E and F with Borel measurable spaces. The Gaussian results use `V = EuclideanSpace ℝ (Fin d)` and `op = Matrix.toEuclideanCLM (𝕜 := ℝ)`.

```lean
theorem isMaxOn_iff {E F : Type*} {s : Set E} {t : Set F} {φ : E → F}
    (hmap : MapsTo φ s t) (hφ : SurjOn φ s t) {L : F → ℝ} {x : E} :
    IsMaxOn (L ∘ φ) s x ↔ IsMaxOn L t (φ x)

theorem isMaxOn_iff_of_eqOn {E F : Type*} {s : Set E} {t : Set F} {φ : E → F}
    (hmap : MapsTo φ s t) (hφ : SurjOn φ s t) {L : F → ℝ} {K : E → ℝ}
    (hK : EqOn K (L ∘ φ) s) {x : E} (hx : x ∈ s) :
    IsMaxOn K s x ↔ IsMaxOn L t (φ x)

theorem consistent_of_rootN_limit {m : EstimatorSequence Ω E} {x : E} {Z : Ω' → E}
    (h : TendstoInDistribution (rootNError m.estimate x) atTop Z (fun _ ↦ P) Q) :
    Consistent P m.estimate x

theorem delta_remainder {m : EstimatorSequence Ω E} {x : E} {Z : Ω' → E}
    {φ : E → F} {D : E →L[ℝ] F} (hφ : HasFDerivAt φ D x)
    (h : TendstoInDistribution (rootNError m.estimate x) atTop Z (fun _ ↦ P) Q) :
    TendstoInMeasure P
      (fun n ω ↦ rootNError (fun k u ↦ φ (m.estimate k u)) (φ x) n ω -
        D (rootNError m.estimate x n ω)) atTop (fun _ ↦ 0)

theorem delta_method [SecondCountableTopology F] {m : EstimatorSequence Ω E} {x : E}
    {Z : Ω' → E} {φ : E → F} {D : E →L[ℝ] F} (hφ : HasFDerivAt φ D x)
    (hm : Measurable φ)
    (h : TendstoInDistribution (rootNError m.estimate x) atTop Z (fun _ ↦ P) Q) :
    TendstoInDistribution (rootNError (fun n ↦ φ ∘ m.estimate n) (φ x))
      atTop (D ∘ Z) (fun _ ↦ P) Q

theorem map_centeredGaussian {S : Matrix (Fin d) (Fin d) ℝ} (hS : S.PosSemidef)
    (A : Matrix (Fin d) (Fin d) ℝ) :
    (multivariateGaussian (0 : V) S).map (op A) =
      multivariateGaussian 0 (A * S * Aᵀ)

theorem delta_normal {m : EstimatorSequence Ω V} {x : V} {φ : V → V}
    {A S : Matrix (Fin d) (Fin d) ℝ} (hφ : HasFDerivAt φ (op A) x)
    (hm : Measurable φ) (hS : S.PosSemidef) (h : AsymptoticallyNormal P m.estimate x S) :
    AsymptoticallyNormal P (fun n ↦ φ ∘ m.estimate n) (φ x) (A * S * Aᵀ)

@[expose] noncomputable def targetInformation (A I : Matrix (Fin d) (Fin d) ℝ) :
    Matrix (Fin d) (Fin d) ℝ

theorem fisher_chain_rule {X : Type*} [MeasurableSpace X] {ν : Measure X}
    {L : X → V → ℝ} {score : X → V} {ψ : V → V} {y : V}
    {A I : Matrix (Fin d) (Fin d) ℝ}
    (hψ : HasFDerivAt ψ (op A⁻¹) y)
    (hL : ∀ x, HasFDerivAt (L x) (innerSL ℝ (score x)) (ψ y))
    (hvar : ∀ h, Var[fun x ↦ ⟪score x, h⟫; ν] = ⟪h, op I h⟫) :
    (∀ x, HasFDerivAt (L x ∘ ψ) (innerSL ℝ ((op A⁻¹).adjoint (score x))) y) ∧
      ∀ h, Var[fun x ↦ ⟪(op A⁻¹).adjoint (score x), h⟫; ν] =
        ⟪h, op (targetInformation A I) h⟫

theorem efficient_map {m : EstimatorSequence Ω V} {x : V} {φ : V → V}
    {A I : Matrix (Fin d) (Fin d) ℝ} (hφ : HasFDerivAt φ (op A) x)
    (hm : Measurable φ) (hA : IsUnit A) (h : Efficient P m.estimate x I) :
    Efficient P (fun n ↦ φ ∘ m.estimate n) (φ x) (targetInformation A I)
```

### `Asymptotics.Reparam.Concave`

Here `V = EuclideanSpace ℝ (Fin d)` and `op = Matrix.toEuclideanCLM (𝕜 := ℝ)`.

```lean
theorem concave_mle_map {sample : IIDSample P ν} {parameter : InteriorPoint V}
    {L K : X → V → ℝ} {score : X → V} {A I : Matrix (Fin d) (Fin d) ℝ}
    (H : RegularConcaveLikelihood sample parameter L score I)
    (m : EstimatorSequence Ω V) {φ : V → V} {s : Set V}
    (hmap : MapsTo φ parameter.domain s) (hsurj : SurjOn φ parameter.domain s)
    (hφ : HasFDerivAt φ (op A) parameter.truth) (hm : Measurable φ) (hA : IsUnit A)
    (hK : ∀ n, ∀ᵐ ω ∂P, EqOn (sampleLogLikelihood sample L n ω)
      (sampleLogLikelihood sample K n ω ∘ φ) parameter.domain)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ parameter.domain ∧
      IsMaxOn (sampleLogLikelihood sample L n ω) parameter.domain (m.estimate n ω))})
      atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | ¬ (φ (m.estimate n ω) ∈ s ∧
      IsMaxOn (sampleLogLikelihood sample K n ω) s (φ (m.estimate n ω)))}) atTop (𝓝 0) ∧
    Consistent P (fun n ↦ φ ∘ m.estimate n) (φ parameter.truth) ∧
      Efficient P (fun n ↦ φ ∘ m.estimate n) (φ parameter.truth) (targetInformation A I)
```

### `Asymptotics.Families.InvGauss`

Here `V = EuclideanSpace ℝ (Fin 2)` and `op = Matrix.toEuclideanCLM (𝕜 := ℝ)`. The coordinate order is mean then shape, or first then second natural coefficient.

```lean
@[expose] def positiveQuadrant : Set V

theorem isOpen_positiveQuadrant : IsOpen positiveQuadrant

theorem convex_positiveQuadrant : Convex ℝ positiveQuadrant

@[expose] noncomputable def toNatural (p : V) : V

@[expose] noncomputable def toMeanShape (p : V) : V

theorem toNatural_mapsTo : MapsTo toNatural positiveQuadrant positiveQuadrant

theorem toMeanShape_mapsTo : MapsTo toMeanShape positiveQuadrant positiveQuadrant

theorem toNatural_toMeanShape {p : V} (hp : p ∈ positiveQuadrant) :
    toNatural (toMeanShape p) = p

theorem toMeanShape_toNatural {p : V} (hp : p ∈ positiveQuadrant) :
    toMeanShape (toNatural p) = p

theorem measurable_toNatural : Measurable toNatural

theorem measurable_toMeanShape : Measurable toMeanShape

@[expose] noncomputable def logDensity (x : ℝ) (p : V) : ℝ

@[expose] noncomputable def logPartition (p : V) : ℝ

@[expose] noncomputable def naturalLogDensity (x : ℝ) (p : V) : ℝ

theorem logDensity_eq_natural {p : V} (hp : p ∈ positiveQuadrant) {x : ℝ} (hx : 0 < x) :
    logDensity x p = naturalLogDensity x (toNatural p)

theorem naturalLogDensity_concave (x : ℝ) : ConcaveOn ℝ positiveQuadrant (naturalLogDensity x)

noncomputable def naturalMeasure (p : V) : Measure ℝ

theorem isProbabilityMeasure_naturalMeasure {p : V} (hp : p ∈ positiveQuadrant) :
    IsProbabilityMeasure (naturalMeasure p)

noncomputable def measure (p : V) : Measure ℝ

theorem measure_eq_withDensity {p : V} (hp : p ∈ positiveQuadrant) :
    measure p = (volume.restrict (Ioi 0)).withDensity
      (fun x ↦ ENNReal.ofReal (Real.exp (logDensity x p)))

theorem isProbabilityMeasure_measure {p : V} (hp : p ∈ positiveQuadrant) :
    IsProbabilityMeasure (measure p)

@[expose] def parameter (p : V) (hp : p ∈ positiveQuadrant) : InteriorPoint V

theorem inverse_shape_gap_pos_iff {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) :
    0 < (∑ i, (x i)⁻¹) / n - (UnivariateML.InverseGaussian.mean x)⁻¹ ↔
      ∃ i j, x i ≠ x j

theorem exists_measurable_mle [IsProbabilityMeasure P] {p : V} (hp : p ∈ positiveQuadrant)
    (sample : IIDSample P (measure p)) :
    ∃ m : EstimatorSequence Ω V, (∀ n ω, m.estimate n ω ∈ positiveQuadrant) ∧
      ∀ n ≥ 2, ∀ᵐ ω ∂P,
      (let x := fun i : Fin n ↦ sample.obs i ω;
        m.estimate n ω 0 = UnivariateML.InverseGaussian.mean x ∧
        (m.estimate n ω 1)⁻¹ = (∑ i, (x i)⁻¹) / n -
          (UnivariateML.InverseGaussian.mean x)⁻¹) ∧
      m.estimate n ω ∈ positiveQuadrant ∧
      IsMaxOn (sampleLogLikelihood sample logDensity n ω) positiveQuadrant (m.estimate n ω)

@[expose] noncomputable def directionStatistic (h : V) (x : ℝ) : ℝ

theorem exponential_tilt {p h : V} {t : ℝ} (hz : p + t • h ∈ positiveQuadrant) :
    Integrable (fun x ↦ Real.exp (t * directionStatistic h x)) (naturalMeasure p) ∧
    (∫ x, Real.exp (t * directionStatistic h x) ∂naturalMeasure p) =
      Real.exp (logPartition (p + t • h) - logPartition p)

theorem directional_partition_moments {p : V} (hp : p ∈ positiveQuadrant) (h : V) :
    MemLp (directionStatistic h) 2 (naturalMeasure p) ∧
    deriv (fun t : ℝ ↦ logPartition (p + t • h)) 0 =
      (∫ x, directionStatistic h x ∂naturalMeasure p) ∧
    iteratedDeriv 2 (fun t : ℝ ↦ logPartition (p + t • h)) 0 =
      Var[directionStatistic h; naturalMeasure p]

@[expose] noncomputable def naturalInformation (p : V) : Matrix (Fin 2) (Fin 2) ℝ

theorem naturalInformation_posDef {p : V} (hp : p ∈ positiveQuadrant) :
    (naturalInformation p).PosDef

theorem directional_variance_eq {p : V} (hp : p ∈ positiveQuadrant) (h : V) :
    Var[directionStatistic h; naturalMeasure p] =
      ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) (naturalInformation p) h, h⟫

theorem partition_rootN_expansion {p : V} (hp : p ∈ positiveQuadrant) (h : V) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) *
      (logPartition (p + (Real.sqrt (n : ℝ))⁻¹ • h) - logPartition p -
        (Real.sqrt (n : ℝ))⁻¹ * ∫ x, directionStatistic h x ∂naturalMeasure p))
      atTop (𝓝 (Var[directionStatistic h; naturalMeasure p] / 2))

@[expose] noncomputable def naturalScore (p : V) (x : ℝ) : V

theorem hasDerivAt_naturalLogDensity {p : V} (hp : p ∈ positiveQuadrant) (x : ℝ) (h : V) :
    HasDerivAt (fun t : ℝ ↦ naturalLogDensity x (p + t • h)) ⟪naturalScore p x, h⟫ 0

theorem regular_natural [IsProbabilityMeasure P] {p : V} (hp : p ∈ positiveQuadrant)
    (sample : IIDSample P (naturalMeasure p)) :
    RegularConcaveLikelihood sample (parameter p hp) naturalLogDensity (naturalScore p)
      (naturalInformation p)

@[expose] noncomputable def information (p : V) : Matrix (Fin 2) (Fin 2) ℝ

@[expose] noncomputable def meanShapeJacobian (p : V) : Matrix (Fin 2) (Fin 2) ℝ

@[expose] noncomputable def naturalJacobian (p : V) : Matrix (Fin 2) (Fin 2) ℝ

theorem hasFDerivAt_toMeanShape {p : V} (hp : p ∈ positiveQuadrant) :
    HasFDerivAt toMeanShape (op (meanShapeJacobian p)) (toNatural p)

theorem meanShapeJacobian_inv {p : V} (hp : p ∈ positiveQuadrant) :
    (meanShapeJacobian p)⁻¹ = naturalJacobian p

theorem targetInformation_eq {p : V} (hp : p ∈ positiveQuadrant) :
    Reparam.targetInformation (meanShapeJacobian p) (naturalInformation (toNatural p)) =
      information p

theorem contDiffOn_toNatural : ContDiffOn ℝ 1 toNatural positiveQuadrant

theorem contDiffOn_toMeanShape : ContDiffOn ℝ 1 toMeanShape positiveQuadrant

theorem hasFDerivAt_toNatural {p : V} (hp : p ∈ positiveQuadrant) :
    HasFDerivAt toNatural (op (naturalJacobian p)) p

theorem hasFDerivAt_naturalLogDensity {p : V} (hp : p ∈ positiveQuadrant) (x : ℝ) :
    HasFDerivAt (naturalLogDensity x) (innerSL ℝ (naturalScore p x)) p

theorem fisher_information {p : V} (hp : p ∈ positiveQuadrant) :
    let score := fun x ↦ (op (naturalJacobian p)).adjoint (naturalScore (toNatural p) x)
    (∀ x > 0, HasFDerivAt (logDensity x) (innerSL ℝ (score x)) p) ∧
      ∀ h, Var[fun x ↦ ⟪score x, h⟫; measure p] = ⟪h, op (information p) h⟫

theorem meanShapeJacobian_isUnit {p : V} (hp : p ∈ positiveQuadrant) :
    IsUnit (meanShapeJacobian p)

theorem mle_limit [IsProbabilityMeasure P] {p : V} (hp : p ∈ positiveQuadrant)
    (sample : IIDSample P (measure p)) (m : EstimatorSequence Ω V)
    (hm : ∀ n ω, m.estimate n ω ∈ positiveQuadrant)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ IsMaxOn (sampleLogLikelihood sample logDensity n ω)
      positiveQuadrant (m.estimate n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)

theorem exists_efficient_mle [IsProbabilityMeasure P] {p : V} (hp : p ∈ positiveQuadrant)
    (sample : IIDSample P (measure p)) :
    ∃ m : EstimatorSequence Ω V,
      (∀ n ≥ 2, ∀ᵐ ω ∂P,
        (let x := fun i : Fin n ↦ sample.obs i ω
         m.estimate n ω 0 = UnivariateML.InverseGaussian.mean x ∧
         (m.estimate n ω 1)⁻¹ = (∑ i, (x i)⁻¹) / n -
          (UnivariateML.InverseGaussian.mean x)⁻¹) ∧
        m.estimate n ω ∈ positiveQuadrant ∧
        IsMaxOn (sampleLogLikelihood sample logDensity n ω) positiveQuadrant (m.estimate n ω)) ∧
      Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```
