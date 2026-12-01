# TASK-610 · Wald consistency, the local route and Cauchy location

The new Lean modules prove Wald consistency with a vanishing mean-log-likelihood
slack, a uniform strong law for the Hessian, and the inverse-information
expansion and Gaussian efficiency of consistent interior maximizers. The
known-scale Cauchy location example gives a Borel selector on every finite data
space. Every measurable sequence that globally maximizes with probability
tending to one is consistent and has limiting variance \(2\sigma^2\) on the
root-sample-size scale.

## Wald hypothesis and sources

Given an embedding of the parameter space into a compact space, each
compactification point other than the truth has an open neighbourhood and a
measurable, real-valued integrable upper envelope on the original parameters
in that neighbourhood. Its integral must be strictly below the true expected
log likelihood. An integrable neighbourhood supremum is one such envelope.
An integrable upper bound can also be obtained by flooring an extended-real
supremum at a finite level if its positive part is integrable and the floored
expectation is still strictly below the truth. The model log likelihoods and
the true expected log likelihood in this interface are real-valued.
`measurable_logEnvelope` proves measurability of the extended-real supremum
for measurable observation sections and continuous parameter sections by
Mathlib's countable-dense-subset argument. The consistency proof only needs the
chosen envelopes and the truth section to be measurable. Its probability
bounds apply to the measure of the failure events directly.

The finite-cover comparison follows Wald's *Note on the Consistency of the
Maximum Likelihood Estimate* (1949), Theorems 1–2, and Wolfowitz's *On Wald's
Proof of the Consistency of the Maximum Likelihood Estimate* (1949), p. 602.
Wald obtains neighbourhood gaps and a tail gap from density assumptions and
proves almost-sure consistency under a fixed likelihood-ratio lower bound.
Wolfowitz uses the finite cover to control the likelihood ratio exponentially
in probability. Here the gap is a model-specific hypothesis at each
compactification point. A finite subcover and Mathlib's strong law give an
almost-sure eventual uniform gap in mean log likelihood. The fit only has to
beat the likelihood at the true parameter up to a slack tending to zero in
probability, on an event of probability tending to one. This yields
consistency in probability.

For Cauchy location the compactification is `EReal`. The finite-point
gap follows from the strict log-ratio inequality and the normalized positive
densities. A deterministic bound on the score extends that gap to an open
neighbourhood. At either infinite endpoint, the log likelihood can be made
arbitrarily negative on a fixed observation interval of positive probability
while it retains a constant global upper bound. The proof uses the resulting
bounded two-level envelope. The leaf also proves that the density tends to
zero pointwise at both endpoints.

## Local route and Cauchy selection

The uniform Hessian law uses Mathlib's Banach-valued strong law on
`ContinuousMap K F` with the supremum norm. Measurability follows from
measurability of evaluations on the second-countable compact parameter
space. The norm envelope gives Bochner integrability, and evaluation commutes
with the integral. The argument replaces a separate dense-set strong law
and oscillation estimate.

For the expansion, the score equation holds on the event that the
maximizer is inside the local ball. The mean value inequality bounds the
error in the normalized score equation by a vanishing coefficient times the
norm of the root-sample-size error. Tightness of the normalized score
permits absorption of this bound, and Slutsky gives the limit.
`LocalLikelihood.efficient` uses the pilot's `iid_vector_clt` and
`Efficient` definitions. The equality between the expected negative
Hessian and the score covariance is explicit, since the stated derivative
and moment conditions alone do not prove the information identity.
The Cauchy leaf checks this equality by integration and uses Mathlib's scalar
CLT to express its law directly as `gaussianReal 0 (2 * σ ^ 2)`. After
standardization, the score is odd. Integrating the derivative of
\(u(1+u^2)^{-k}\) for \(k=1,2\) gives the two rational integrals used
for the variance and expected curvature. The score and curvature are
bounded in absolute value by \(1/\sigma\) and \(2/\sigma^2\), respectively.

For finite vectors, clamping locations to a data-dependent compact interval
can only increase the likelihood. Rescaling to a fixed compact interval
allows selection of the leftmost maximizer. The selector's sublevel sets are
closed because the graph of the maximizer set is closed and the parameter
projection is compact. The IID interface only gives almost-everywhere
measurable observations, so the sample estimator uses measurable versions
and attains almost surely at each size. The limit theorem covers any
measurable maximizing sequence. It makes no uniqueness assertion.

## Shared vocabulary

Move `empiricalMean`, `IIDSample.empiricalMean_tendsto_ae` and
`tendsto_measure_compl_of_ae_eventually` to a reusable Basic module if another
route needs them. The pilot's distribution-to-tightness argument and the
inverse-information Gaussian score calculation are now used in both the
convex and local routes. They are candidates for shared lemmas in
`Basic/Limit.lean`. The pilot's `sampleLogLikelihood` and `normalizedScore`
are also route-independent. Their definitions can move with compatibility
exports so that a local-route consumer does not have to import convex
maximization. The Wald condition, compact uniform law, and local likelihood
assumptions can stay in their new folders.

## Public interface

Signatures below use the section variables in the corresponding modules.
In `Local/Gaussian.lean`, `E` is `EuclideanSpace ℝ (Fin d)` and `operator`
is `Matrix.toEuclideanCLM` at those coordinates.

### `Asymptotics.Wald.Consistency`

```lean
@[expose] noncomputable def empiricalMean {Ω X F : Type*} [MeasurableSpace Ω]
    [MeasurableSpace X] [AddCommMonoid F] [SMul ℝ F] {P : Measure Ω} {ν : Measure X}
    (sample : IIDSample P ν) (f : X → F) (n : ℕ) (ω : Ω) : F

theorem IIDSample.empiricalMean_tendsto_ae {Ω X F : Type*} [MeasurableSpace Ω]
    [MeasurableSpace X] [NormedAddCommGroup F] [NormedSpace ℝ F] [CompleteSpace F]
    [MeasurableSpace F] [BorelSpace F] [SecondCountableTopology F]
    {P : Measure Ω} {ν : Measure X} (sample : IIDSample P ν)
    {f : X → F} (hm : Measurable f) (hi : Integrable f ν) :
    ∀ᵐ ω ∂P, Tendsto (fun n ↦ empiricalMean sample f n ω) atTop (𝓝 (∫ x, f x ∂ν))

theorem tendsto_measure_compl_of_ae_eventually {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsFiniteMeasure P] {G : ℕ → Set Ω}
    (hm : ∀ n, MeasurableSet (G n)) (h : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n) :
    Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0)

theorem measurable_logEnvelope {X Θ : Type*} [MeasurableSpace X]
    [TopologicalSpace Θ] [SecondCountableTopology Θ] (S : Set Θ)
    (ℓ : X → Θ → ℝ) (hm : ∀ θ ∈ S, Measurable (fun x ↦ ℓ x θ))
    (hc : ∀ x, ContinuousOn (ℓ x) S) :
    Measurable (fun x ↦ ⨆ θ : S, ((ℓ x θ : ℝ) : EReal))

structure WaldCondition {X Θ K : Type*} [MeasurableSpace X] [TopologicalSpace K]
    (ν : Measure X) (embed : Θ → K) (truth : Θ) (logDensity : X → Θ → ℝ) : Prop where
  measurable_truth : Measurable (fun x ↦ logDensity x truth)
  integrable_truth : Integrable (fun x ↦ logDensity x truth) ν
  separates : ∀ z ≠ embed truth, ∃ (U : Set K) (g : X → ℝ),
    IsOpen U ∧ z ∈ U ∧ Measurable g ∧ Integrable g ν ∧
    (∀ θ, embed θ ∈ U → ∀ x, logDensity x θ ≤ g x) ∧
    (∫ x, g x ∂ν) < ∫ x, logDensity x truth ∂ν

theorem WaldCondition.consistent {Ω X Θ K : Type*} [MeasurableSpace Ω]
    [MeasurableSpace X] [NormedAddCommGroup Θ] [NormedSpace ℝ Θ]
    [MeasurableSpace Θ] [BorelSpace Θ] [TopologicalSpace K] [CompactSpace K]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}
    {embed : Θ → K} (he : IsEmbedding embed) {truth : Θ} {logDensity : X → Θ → ℝ}
    (H : WaldCondition ν embed truth logDensity) (sample : IIDSample P ν)
    (m : EstimatorSequence Ω Θ) {slack : ℕ → Ω → ℝ}
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hmax : Tendsto (fun n ↦ P {ω |
      ¬ (empiricalMean sample (fun x ↦ logDensity x truth) n ω ≤
        empiricalMean sample (fun x ↦ logDensity x (m.estimate n ω)) n ω + slack n ω)})
      atTop (𝓝 0)) : Consistent P m.estimate truth
```

### `Asymptotics.Local.Uniform`

```lean
theorem IIDSample.uniform_strong_law (sample : IIDSample P ν)
    {f : X → K → F} (hc : ∀ x, Continuous (f x))
    (hm : ∀ t, Measurable (fun x ↦ f x t))
    {envelope : X → ℝ} (hi : Integrable envelope ν)
    (hbound : ∀ x t, ‖f x t‖ ≤ envelope x) :
    ∀ᵐ ω ∂P, ∀ ε > (0 : ℝ), ∀ᶠ n : ℕ in atTop, ∀ t : K,
      ‖(n : ℝ)⁻¹ • (∑ i ∈ Finset.range n, f (sample.obs i ω) t) -
        (∫ x, f x t ∂ν)‖ < ε
```

### `Asymptotics.Local.Likelihood`

```lean
structure LocalLikelihood (parameter : InteriorPoint E)
    (logDensity : X → E → ℝ) (gradient : X → E → E)
    (hessian : X → E → E →L[ℝ] E) where
  radius : ℝ
  radius_pos : 0 < radius
  ball_subset : Metric.closedBall parameter.truth radius ⊆ parameter.domain
  deriv_log : ∀ x θ, θ ∈ Metric.closedBall parameter.truth radius →
    HasFDerivAt (logDensity x) (innerSL ℝ (gradient x θ)) θ
  deriv_gradient : ∀ x θ, θ ∈ Metric.closedBall parameter.truth radius →
    HasFDerivAt (gradient x) (hessian x θ) θ
  continuous_hessian : ∀ x, ContinuousOn (hessian x) (Metric.closedBall parameter.truth radius)
  measurable_hessian : ∀ θ ∈ Metric.closedBall parameter.truth radius,
    Measurable (fun x ↦ hessian x θ)
  envelope : X → ℝ
  integrable_envelope : Integrable envelope ν
  bound : ∀ x θ, θ ∈ Metric.closedBall parameter.truth radius → ‖hessian x θ‖ ≤ envelope x

theorem LocalLikelihood.mle_limit {Ω' : Type*} [MeasurableSpace Ω']
    {Q : Measure Ω'} [IsProbabilityMeasure Q] {Z : Ω' → E}
    {p : InteriorPoint E} {ℓ : X → E → ℝ} {g : X → E → E}
    {H : X → E → E →L[ℝ] E} (h : LocalLikelihood (ν := ν) p ℓ g H)
    (sample : IIDSample P ν) (m : EstimatorSequence Ω E) (J : E ≃L[ℝ] E)
    (hmean : (∫ x, H x p.truth ∂ν) = -(J : E →L[ℝ] E))
    (hcons : Consistent P m.estimate p.truth)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ IsMaxOn
      (fun θ ↦ ∑ i ∈ Finset.range n, ℓ (sample.obs i ω) θ) p.domain (m.estimate n ω)})
      atTop (𝓝 0))
    (hCLT : TendstoInDistribution
      (fun (n : ℕ) ω ↦ J.symm ((Real.sqrt (n : ℝ))⁻¹ • ∑ i ∈ Finset.range n,
        g (sample.obs i ω) p.truth)) atTop Z (fun _ ↦ P) Q) :
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate p.truth n ω -
      J.symm ((Real.sqrt (n : ℝ))⁻¹ • ∑ i ∈ Finset.range n,
        g (sample.obs i ω) p.truth)) atTop (fun _ ↦ 0) ∧
    TendstoInDistribution (rootNError m.estimate p.truth) atTop Z (fun _ ↦ P) Q
```

### `Asymptotics.Local.Gaussian`

```lean
theorem LocalLikelihood.efficient {sample : IIDSample P ν} {p : InteriorPoint E}
    {ℓ : X → E → ℝ} {g : X → E → E} {H : X → E → E →L[ℝ] E}
    (h : LocalLikelihood (ν := ν) p ℓ g H) (m : EstimatorSequence Ω E)
    {J : Matrix (Fin d) (Fin d) ℝ} (hJ : J.PosDef)
    (hmean : (∫ x, H x p.truth ∂ν) = -operator J)
    (hscore : Measurable (fun x ↦ g x p.truth))
    (hsquare : ∀ t : E, MemLp (fun x ↦ ⟪g x p.truth, t⟫) 2 ν)
    (hcenter : ∀ t : E, (∫ x, ⟪g x p.truth, t⟫ ∂ν) = 0)
    (hvariance : ∀ t : E, Var[fun x ↦ ⟪g x p.truth, t⟫; ν] = ⟪operator J t, t⟫)
    (hcons : Consistent P m.estimate p.truth)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ IsMaxOn
      (fun θ ↦ ∑ i ∈ Finset.range n, ℓ (sample.obs i ω) θ) p.domain (m.estimate n ω)})
      atTop (𝓝 0)) :
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate p.truth n ω -
      operator J⁻¹ ((Real.sqrt (n : ℝ))⁻¹ • ∑ i ∈ Finset.range n, g (sample.obs i ω) p.truth))
      atTop (fun _ ↦ 0) ∧ Efficient P m.estimate p.truth J
```

### `Asymptotics.Families.CauchyLocation`

```lean
@[expose] noncomputable def logDensity (σ : ℝ≥0) (x μ : ℝ) : ℝ

@[expose] noncomputable def score (σ : ℝ≥0) (x μ : ℝ) : ℝ

@[expose] noncomputable def curvature (σ : ℝ≥0) (x μ : ℝ) : ℝ

@[expose] noncomputable def information (σ : ℝ≥0) : ℝ

theorem logDensity_eq (hσ : σ ≠ 0) (x μ : ℝ) :
    logDensity σ x μ = Real.log (cauchyPDFReal μ σ x)

theorem hasDerivAt_logDensity (hσ : σ ≠ 0) (x μ : ℝ) :
    HasDerivAt (logDensity σ x) (score σ x μ) μ

theorem hasDerivAt_score (hσ : σ ≠ 0) (x μ : ℝ) :
    HasDerivAt (score σ x) (curvature σ x μ) μ

theorem norm_score_le (hσ : σ ≠ 0) (x μ : ℝ) : ‖score σ x μ‖ ≤ (σ : ℝ)⁻¹

theorem norm_curvature_le (hσ : σ ≠ 0) (x μ : ℝ) :
    ‖curvature σ x μ‖ ≤ 2 / (σ : ℝ) ^ 2

theorem density_zero_at_endpoints (σ : ℝ≥0) (x : ℝ) :
    Tendsto (fun θ ↦ cauchyPDFReal θ σ x) atBot (𝓝 0) ∧
      Tendsto (fun θ ↦ cauchyPDFReal θ σ x) atTop (𝓝 0)

theorem waldCondition (hσ : σ ≠ 0) (μ : ℝ) :
    WaldCondition (cauchyMeasure μ σ) ((↑) : ℝ → EReal) μ (logDensity σ)

theorem consistent (hσ : σ ≠ 0) {μ : ℝ} (sample : IIDSample P (cauchyMeasure μ σ))
    (m : EstimatorSequence Ω ℝ)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ IsMaxOn
      (fun θ ↦ ∑ i ∈ Finset.range n, logDensity σ (sample.obs i ω) θ) univ
        (m.estimate n ω)}) atTop (𝓝 0)) : Consistent P m.estimate μ

theorem score_mean (hσ : σ ≠ 0) (μ : ℝ) :
    (∫ x, score σ x μ ∂cauchyMeasure μ σ) = 0

theorem score_variance (hσ : σ ≠ 0) (μ : ℝ) :
    Var[fun x ↦ score σ x μ; cauchyMeasure μ σ] = information σ

theorem curvature_mean (hσ : σ ≠ 0) (μ : ℝ) :
    (∫ x, curvature σ x μ ∂cauchyMeasure μ σ) = -information σ

theorem exists_measurable_argmax {n : ℕ} (hσ : σ ≠ 0) :
    ∃ a : (Fin n → ℝ) → ℝ, Measurable a ∧ ∀ x,
      IsMaxOn (fun θ ↦ ∑ i, logDensity σ (x i) θ) univ (a x)

theorem exists_measurable_mle (hσ : σ ≠ 0) {μ : ℝ}
    (sample : IIDSample P (cauchyMeasure μ σ)) :
    ∃ m : EstimatorSequence Ω ℝ, ∀ n, ∀ᵐ ω ∂P, IsMaxOn
      (fun θ ↦ ∑ i ∈ Finset.range n, logDensity σ (sample.obs i ω) θ) univ
        (m.estimate n ω)

theorem mle_limit (hσ : σ ≠ 0) {μ : ℝ}
    (sample : IIDSample P (cauchyMeasure μ σ)) (m : EstimatorSequence Ω ℝ)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ IsMaxOn
      (fun θ ↦ ∑ i ∈ Finset.range n, logDensity σ (sample.obs i ω) θ) univ
        (m.estimate n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate μ ∧
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate μ n ω -
      (2 * (σ : ℝ) ^ 2) * ((Real.sqrt (n : ℝ))⁻¹ *
        ∑ i ∈ Finset.range n, score σ (sample.obs i ω) μ)) atTop (fun _ ↦ 0) ∧
    TendstoInDistribution (rootNError m.estimate μ) atTop id (fun _ ↦ P)
      (gaussianReal 0 (2 * σ ^ 2))
```

## Verification

Each module was checked from `dev/lean/` in a separate Lean process. The
times are wall-clock seconds and peak resident memory as reported by
`/usr/bin/time -f '%e s %M KB'`, including the launcher.

| Module | Time (s) | Peak RSS (KB) |
|---|---:|---:|
| `Wald/Consistency.lean` | 2.67 | 1,690,432 |
| `Local/Uniform.lean` | 1.75 | 1,654,628 |
| `Local/Likelihood.lean` | 5.84 | 1,729,140 |
| `Local/Gaussian.lean` | 3.26 | 1,719,296 |
| `Families/CauchyLocation.lean` | 10.40 | 1,813,684 |

The Cauchy leaf had the longest check and highest peak RSS. It was followed
by `Local/Likelihood.lean` on both measures. The principal consistency,
uniform law, expansion, efficiency, Cauchy Wald, selection and limit
theorems report only `propext`, `Classical.choice` and `Quot.sound` under
`#print axioms`.

The first successful integrated `lake build Asymptotics` took 31.32 s with
1,647,196 KB peak RSS. The final incremental build, with all five modules
temporarily imported, completed successfully in 21.04 s with 1,631,360 KB
peak RSS and no warnings. These are build-command measurements. The
individual module timings above are the relevant per-process estimates for
parallel jobs. Both builds reused the Mathlib cache.

## Remaining work

The requested Lean proofs are complete. The coordinator can add the five
imports from the module headings above. The temporary imports were removed
after the final build and `git diff --exit-code dev/lean/Asymptotics.lean`
passed.
