# TASK-621 · Lindeberg CLT and uniform regular limits

## Results

| Target | Lean result |
| --- | --- |
| Vector row-i.i.d. Lindeberg CLT | Proved for finite rows and for the repository's infinite-stream sample representation |
| MLE along drifting natural parameters | Proved for a measurable estimator that attains the maximum with probability tending to one, with inverse information at the limit |
| Compact-uniform Wald coverage | Proved for one-parameter exponential families in natural coordinates and for Poisson in the dossier rate $\lambda$ |
| Likelihood-ratio stretch | Proved for Poisson in the dossier rate $\lambda$ |

For either interval, the limiting coverage is the standard normal mass of
$[-z,z]$. A cutoff chosen to give mass $1-\alpha$ gives the requested nominal
level. The likelihood-ratio cutoff is $z^2$. Lean states uniform convergence
using `TendstoUniformlyOn`. On a nonempty compact set, this is the convergence
to zero of the supremum of the absolute coverage errors.

## Array encoding and proof

A row has its own measurable space `Ω n` and probability measure `P n`.
`row_iid_fin_clt` takes observations indexed by `Fin n` and a reference
observation with the common row law. The first observation can serve as the
reference in each nonempty row, and the zero row has no effect on the limit.
`row_iid_clt` restricts a stream to its first `n` observations. The model
theorems take `sample : ∀ n, IIDSample (P n) (F.law (q n))` and a dependent
estimator `m : ∀ n, Ω n → V`. They impose no relation between original rows.

The CLT proves a quadratic characteristic-function expansion under projected
Lindeberg tails. For small arguments the exponential series bounds the
remainder by a cubic. For large imaginary arguments the exponential has
unit norm, which gives a quadratic bound. Splitting the integral at
$\delta\sqrt n$ and multiplying by $n$ gives a vanishing remainder.
Independence raises the single-observation characteristic function to
the row length. The covariance hypothesis uses quadratic forms in all
directions, which determines entrywise covariance by polarization.
The projected tail condition is implied by norm-based Lindeberg through
Cauchy–Schwarz, and uniform integrability of the squared row norm is a
sufficient norm-based condition.

The pinned Mathlib has the scalar fixed-law i.i.d. CLT, the independence
factorization, and Lévy continuity for varying measures. Its Cramér–Wold
wrapper fixes the row measure and space. The proof applies the projection
identity from that wrapper directly inside the varying-measure Lévy theorem.
The local source search found no triangular-array Lindeberg theorem in the pin.

For the model, finite sign tilts give an integrable exponential envelope of
the statistic norm at an interior truth. Exponential tilting and dominated
convergence then give score covariance convergence and the Lindeberg tail
limit along the moving truths. Directional Taylor expansion with a Lagrange
point gives the local log-partition remainder. The Lagrange point also drifts
to the limit, so its variance converges by the same moment theorem.
The proof pulls the rows onto Mathlib's countable product, preserving each
row law, to reuse the repository's fixed-measure convex argmin theorem and
Mathlib's fixed-measure Slutsky theorem. The final conclusion is transferred
back by equality of each pushforward law.

For coverage, compactness extracts a convergent sequence of parameters from
a subsequence of violating sample sizes. The proof fills other sample sizes
with the parameter limit. Portmanteau applies at the Gaussian continuity
sets. The generic Wald theorem uses inverse information at the fit, with a
positive fallback outside the regular interior so the event is total on
failed fits. The fallback is irrelevant asymptotically under the stated
maximization hypothesis.

The Poisson estimate is the sample mean including zero, as in the dossier.
Its optimality uses `UnivariateML.Discrete.Poisson.unique_mle`. The direct
moving-rate limit uses Mathlib's exact Poisson characteristic function and
has variance $\lambda_0$. The Poisson Wald proof rewrites the plug-in interval
event by completing a square. The LR proof uses the exact deviance
$2n[\hat\lambda\log(\hat\lambda/\lambda)-\hat\lambda+\lambda]$, with the
zero fitted rate interpreted by continuity. Its local quadratic coefficient
is obtained by Taylor expansion at zero, including a proof of the removable
singularity in the coefficient.

## Scope and integration

The generic statements concern the existing `Model` in its natural
parameter. The Poisson theorems use the dossier's reported rate. The
generic estimator hypothesis concerns the probability of failing to select
a maximizer. An estimator that supplies a measurable value on all rows
and selects a maximizer with the stated probability is covered by the
theorem. No moment, Taylor remainder, or Lindeberg conclusions for the
exponential-family score are assumed. The generic LR stretch for other
one-parameter families remains open in this job.

The new Lean modules are under `dev/lean/Asymptotics/Uniform/`. No shared
source change is needed. A dependent version of Mathlib's Cramér–Wold
wrapper or of the underlying fixed-measure argmin and Slutsky interfaces
could replace the local projection step or product coupling, respectively.
The temporary `Asymptotics.lean` imports are for verification. The
coordinator can add permanent umbrella imports at integration.

## Public interface

The statements below use each module's namespace and local notation.
In the generic family modules, `V` is `EuclideanSpace ℝ (Fin d)` or
`EuclideanSpace ℝ (Fin 1)` for Wald coverage. In the row modules, `P`
is the dependent family of row probability measures described above.

### Triangular CLT

[Source](../../lean/Asymptotics/Uniform/CLT.lean)

```lean
@[expose] def Lindeberg (Y : ∀ n, Ω n → ℝ) : Prop :=
  ∀ δ > 0, Tendsto (fun n ↦ ∫ x in {x | δ * √(n : ℝ) < |Y n x|},
    (Y n x)^2 ∂P n) atTop (𝓝 0)

@[expose] noncomputable def scale (n : ℕ) : ℝ := (√(n : ℝ))⁻¹

theorem tendsto_charFun_row_pow {Y : ∀ n, Ω n → ℝ}
    (h2 : ∀ n, MemLp (Y n) 2 (P n))
    (h0 : ∀ n, (∫ x, Y n x ∂P n) = 0)
    {v : ℝ} (hv : Tendsto (fun n ↦ ∫ x, Y n x ^ 2 ∂P n) atTop (𝓝 v))
    (hL : Lindeberg P Y) :
    Tendsto (fun n ↦ charFun ((P n).map (Y n)) (scale n) ^ n)
      atTop (𝓝 (Complex.exp (-(v : ℂ) / 2)))

theorem row_iid_fin_clt {d : ℕ}
    {Y : ∀ n, Fin n → Ω n → EuclideanSpace ℝ (Fin d)}
    {Z : ∀ n, Ω n → EuclideanSpace ℝ (Fin d)}
    {cov : Matrix (Fin d) (Fin d) ℝ} (hcov : cov.PosSemidef)
    (hind : ∀ n, iIndepFun (Y n) (P n))
    (hid : ∀ n i, IdentDistrib (Y n i) (Z n) (P n) (P n))
    (h2 : ∀ t n, MemLp (fun x ↦ ⟪Z n x, t⟫) 2 (P n))
    (h0 : ∀ t n, (∫ x, ⟪Z n x, t⟫ ∂P n) = 0)
    (hv : ∀ t, Tendsto (fun n ↦ ∫ x, ⟪Z n x, t⟫ ^ 2 ∂P n) atTop
      (𝓝 (WithLp.ofLp t ⬝ᵥ cov *ᵥ WithLp.ofLp t)))
    (hL : ∀ t, Lindeberg P (fun n x ↦ ⟪Z n x, t⟫)) :
    TendstoInDistribution
      (fun n x ↦ scale n • ∑ i, Y n i x) atTop id P
      (multivariateGaussian 0 cov)

theorem row_iid_clt {d : ℕ}
    {Y : ∀ n, ℕ → Ω n → EuclideanSpace ℝ (Fin d)}
    {cov : Matrix (Fin d) (Fin d) ℝ} (hcov : cov.PosSemidef)
    (hind : ∀ n, iIndepFun (Y n) (P n))
    (hid : ∀ n i, IdentDistrib (Y n i) (Y n 0) (P n) (P n))
    (h2 : ∀ t n, MemLp (fun x ↦ ⟪Y n 0 x, t⟫) 2 (P n))
    (h0 : ∀ t n, (∫ x, ⟪Y n 0 x, t⟫ ∂P n) = 0)
    (hv : ∀ t, Tendsto (fun n ↦ ∫ x, ⟪Y n 0 x, t⟫ ^ 2 ∂P n) atTop
      (𝓝 (WithLp.ofLp t ⬝ᵥ cov *ᵥ WithLp.ofLp t)))
    (hL : ∀ t, Lindeberg P (fun n x ↦ ⟪Y n 0 x, t⟫)) :
    TendstoInDistribution
      (fun n x ↦ scale n • ∑ i ∈ Finset.range n, Y n i x) atTop id P
      (multivariateGaussian 0 cov)
```

### Drifting exponential families

[Source](../../lean/Asymptotics/Uniform/ExpFamily.lean)

```lean
theorem mle_limit_drifting {q : ℕ → V} {p : V}
    (hp : p ∈ F.domain) (hq : Tendsto q atTop (𝓝 p)) (hqD : ∀ n, q n ∈ F.domain)
    (hmin : F.MinimalAt p) (sample : ∀ n, IIDSample (P n) (F.law (q n)))
    (m : ∀ n, Ω n → V) (hm : ∀ n, Measurable (m n))
    (hmax : Tendsto (fun n ↦ P n {x | ¬ (m n x ∈ F.domain ∧
      IsMaxOn (sampleLogLikelihood (sample n) F.logDensity n x) F.domain (m n x))})
      atTop (𝓝 0)) :
    TendstoInDistribution (fun (n : ℕ) x ↦ Real.sqrt (n : ℝ) • (m n x - q n))
      atTop id P (multivariateGaussian 0 (F.information p)⁻¹)
```

### Generic compact-uniform Wald coverage

[Source](../../lean/Asymptotics/Uniform/ExpWald.lean)

```lean
@[expose] noncomputable def waldVariance (p : V) : ℝ

theorem waldVariance_pos (p : V) : 0 < F.waldVariance p

theorem measurable_waldVariance : Measurable F.waldVariance

@[expose] def waldEvent (m : ∀ n, Ω n → V) (q : ℕ → V)
    (z : ℝ) (n : ℕ) : Set (Ω n) :=
  {x | |m n x 0 - q n 0| ≤ z * Real.sqrt (F.waldVariance (m n x) / n)}

theorem wald_coverage_drifting {q : ℕ → V} {p : V}
    (hp : p ∈ F.domain) (hq : Tendsto q atTop (𝓝 p)) (hqD : ∀ n, q n ∈ F.domain)
    (hmin : F.MinimalAt p) (sample : ∀ n, IIDSample (P n) (F.law (q n)))
    (m : ∀ n, Ω n → V) (hm : ∀ n, Measurable (m n))
    (hmax : Tendsto (fun n ↦ P n {x | ¬ (m n x ∈ F.domain ∧
      IsMaxOn (sampleLogLikelihood (sample n) F.logDensity n x) F.domain (m n x))})
      atTop (𝓝 0)) (z : ℝ) :
    Tendsto (fun n ↦ (P n).real (F.waldEvent m q z n)) atTop
      (𝓝 ((gaussianReal 0 1).real (Icc (-z) z)))

theorem wald_coverage_uniform
    (laws : V → ∀ n, Measure (Ω n)) [∀ r n, IsProbabilityMeasure (laws r n)]
    (samples : ∀ r n, IIDSample (laws r n) (F.law r))
    (m : V → ∀ n, Ω n → V) (hm : ∀ r n, Measurable (m r n))
    {K : Set V} (hK : IsCompact K) (hKD : K ⊆ F.domain) (hmin : ∀ p ∈ K, F.MinimalAt p)
    (hmax : ∀ (q : ℕ → V) (p : V), (∀ n, q n ∈ K) → p ∈ K → Tendsto q atTop (𝓝 p) →
      Tendsto (fun n ↦ laws (q n) n {x | ¬ (m (q n) n x ∈ F.domain ∧
        IsMaxOn (sampleLogLikelihood (samples (q n) n) F.logDensity n x) F.domain (m (q n) n x))})
        atTop (𝓝 0)) (z : ℝ) :
    TendstoUniformlyOn
      (fun n r ↦ (laws r n).real (F.waldEvent (m r) (fun _ ↦ r) z n))
      (fun _ ↦ (gaussianReal 0 1).real (Icc (-z) z)) atTop K
```

### Poisson rate and Wald coverage

[Source](../../lean/Asymptotics/Uniform/Poisson.lean)

```lean
@[expose] noncomputable def estimate {r : ℕ → ℝ≥0}
    (sample : ∀ n, IIDSample (P n) (poissonMeasure (r n))) (n : ℕ) (x : Ω n) : ℝ :=
  (∑ i ∈ Finset.range n, (sample n).obs i x : ℝ) / n

theorem estimate_isMaxOn {r : ℕ → ℝ≥0}
    (sample : ∀ n, IIDSample (P n) (poissonMeasure (r n))) (n : ℕ) (x : Ω n) :
    IsMaxOn (UnivariateML.Discrete.Poisson.likelihood (estimate sample n x))
      (Set.Ici 0) (estimate sample n x)

theorem mle_limit {r : ℕ → ℝ≥0}
    (sample : ∀ n, IIDSample (P n) (poissonMeasure (r n))) {r₀ : ℝ≥0}
    (hr : Tendsto r atTop (𝓝 r₀)) :
    TendstoInDistribution
      (fun (n : ℕ) x ↦ √(n : ℝ) * (estimate sample n x - r n)) atTop id P (gaussianReal 0 r₀)
```

### Poisson Wald intervals

[Source](../../lean/Asymptotics/Uniform/PoissonWald.lean)

```lean
@[expose] def waldEvent {r : ℕ → ℝ≥0}
    (sample : ∀ n, IIDSample (P n) (poissonMeasure (r n))) (z : ℝ) (n : ℕ) : Set (Ω n) :=
  {x | |estimate sample n x - r n| ≤ z * √(estimate sample n x / n)}

theorem wald_coverage_tendsto {r : ℕ → ℝ≥0}
    (sample : ∀ n, IIDSample (P n) (poissonMeasure (r n))) {r₀ : ℝ≥0}
    (hr : Tendsto r atTop (𝓝 r₀)) (hpos : ∀ n, 0 < r n) (hr₀ : 0 < r₀)
    {z : ℝ} (hz : 0 ≤ z) :
    Tendsto (fun n ↦ (P n).real (waldEvent sample z n)) atTop
      (𝓝 ((gaussianReal 0 1).real (Icc (-z) z)))

theorem wald_coverage_uniform
    (laws : ℝ≥0 → ∀ n, Measure (Ω n))
    [∀ r n, IsProbabilityMeasure (laws r n)]
    (samples : ∀ r n, IIDSample (laws r n) (poissonMeasure r))
    {K : Set ℝ≥0} (hK : IsCompact K) (hpos : K ⊆ Ioi 0)
    {z : ℝ} (hz : 0 ≤ z) :
    TendstoUniformlyOn
      (fun n r ↦ (laws r n).real (waldEvent (r := fun _ ↦ r) (samples r) z n))
      (fun _ ↦ (gaussianReal 0 1).real (Icc (-z) z)) atTop K
```

### Poisson likelihood-ratio intervals

[Source](../../lean/Asymptotics/Uniform/PoissonLR.lean)

```lean
@[expose] noncomputable def likelihoodRatio {r : ℕ → ℝ≥0}
    (sample : ∀ n, IIDSample (P n) (poissonMeasure (r n))) (n : ℕ) (x : Ω n) : ℝ :=
  2 * n * (estimate sample n x * Real.log (estimate sample n x / r n) -
    estimate sample n x + r n)

theorem lr_coverage_tendsto {r : ℕ → ℝ≥0}
    (sample : ∀ n, IIDSample (P n) (poissonMeasure (r n))) {r₀ : ℝ≥0}
    (hr : Tendsto r atTop (𝓝 r₀)) (hpos : ∀ n, 0 < r n) (hr₀ : 0 < r₀)
    {z : ℝ} (hz : 0 ≤ z) :
    Tendsto (fun n ↦ (P n).real {x | likelihoodRatio sample n x ≤ z^2}) atTop
      (𝓝 ((gaussianReal 0 1).real (Icc (-z) z)))

theorem lr_coverage_uniform
    (laws : ℝ≥0 → ∀ n, Measure (Ω n)) [∀ r n, IsProbabilityMeasure (laws r n)]
    (samples : ∀ r n, IIDSample (laws r n) (poissonMeasure r))
    {K : Set ℝ≥0} (hK : IsCompact K) (hpos : K ⊆ Ioi 0)
    {z : ℝ} (hz : 0 ≤ z) :
    TendstoUniformlyOn
      (fun n r ↦ (laws r n).real
        {x | likelihoodRatio (r := fun _ ↦ r) (samples r) n x ≤ z^2})
      (fun _ ↦ (gaussianReal 0 1).real (Icc (-z) z)) atTop K
```

### Moving-law moments and remainder

[Source](../../lean/Asymptotics/Uniform/ExpMoments.lean)

```lean
theorem exists_integrable_exp_norm {p : V} (hp : p ∈ F.domain) :
    ∃ a > 0, Integrable (fun x ↦ Real.exp (a * ‖F.statistic x‖)) (F.law p)

@[expose] noncomputable def relativeDensity (p q : V) (x : X) : ℝ :=
  Real.exp (F.logDensity x q - F.logDensity x p)

theorem measurable_relativeDensity (p q : V) : Measurable (F.relativeDensity p q)

theorem law_eq_withDensity (p q : V) :
    F.law q = (F.law p).withDensity (fun x ↦ ENNReal.ofReal (F.relativeDensity p q x))

theorem tendsto_integral_law {G : Type*} [NormedAddCommGroup G] [NormedSpace ℝ G]
    {p : V} (hp : p ∈ F.domain) {q : ℕ → V} (hq : Tendsto q atTop (𝓝 p))
    {g : ℕ → X → G} {f : X → G} (hg : ∀ n, AEStronglyMeasurable (g n) (F.law p))
    (hpt : ∀ x, Tendsto (fun n ↦ g n x) atTop (𝓝 (f x)))
    {C : ℝ} (hC : 0 ≤ C) (k : ℕ)
    (hpoly : ∀ᶠ n in atTop, ∀ x, ‖g n x‖ ≤ C * (1 + ‖F.statistic x‖ ^ k)) :
    Tendsto (fun n ↦ ∫ x, g n x ∂F.law (q n)) atTop (𝓝 (∫ x, f x ∂F.law p))

theorem statistic_mean_tendsto {p : V} (hp : p ∈ F.domain) {q : ℕ → V}
    (hq : Tendsto q atTop (𝓝 p)) :
    Tendsto (fun n ↦ ∫ x, F.statistic x ∂F.law (q n)) atTop
      (𝓝 (∫ x, F.statistic x ∂F.law p))

theorem score_second_moment_tendsto {p : V} (hp : p ∈ F.domain) {q : ℕ → V}
    (hq : Tendsto q atTop (𝓝 p)) (t : V) :
    Tendsto (fun n ↦ ∫ x, ⟪F.score (q n) x, t⟫^2 ∂F.law (q n)) atTop
      (𝓝 (∫ x, ⟪F.score p x, t⟫^2 ∂F.law p))

theorem score_lindeberg {p : V} (hp : p ∈ F.domain) {q : ℕ → V}
    (hq : Tendsto q atTop (𝓝 p)) (t : V) :
    Uniform.Lindeberg (fun n ↦ F.law (q n)) (fun n x ↦ ⟪F.score (q n) x, t⟫)

theorem normalized_score_limit {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    {q : ℕ → V} {p : V} (hp : p ∈ F.domain) (hq : Tendsto q atTop (𝓝 p))
    (hqD : ∀ n, q n ∈ F.domain) (hmin : F.MinimalAt p)
    (sample : ∀ n, IIDSample (P n) (F.law (q n))) :
    TendstoInDistribution (fun n ↦ normalizedScore (sample n) (F.score (q n)) n)
      atTop id P (multivariateGaussian 0 (F.information p))

theorem partition_rootN_expansion_drifting {p : V} (hp : p ∈ F.domain) {q : ℕ → V}
    (hq : Tendsto q atTop (𝓝 p)) (h : V) :
    Tendsto (fun (n : ℕ) ↦ (n : ℝ) * (F.partition (q n + Uniform.scale n • h) - F.partition (q n) -
      Uniform.scale n * ⟪∫ x, F.statistic x ∂F.law (q n), h⟫)) atTop
      (𝓝 (⟪Matrix.toEuclideanCLM (𝕜 := ℝ) (F.information p) h, h⟫ / 2))
```

### Weak convergence and coverage

[Source](../../lean/Asymptotics/Uniform/Coverage.lean)

```lean
theorem uniformOn_of_drifting {Θ : Type*} [TopologicalSpace Θ] [FirstCountableTopology Θ]
    {K : Set Θ} (hK : IsCompact K) {coverage : ℕ → Θ → ℝ} {c : ℝ}
    (h : ∀ (θ : ℕ → Θ) (p : Θ), (∀ n, θ n ∈ K) → p ∈ K →
      Tendsto θ atTop (𝓝 p) → Tendsto (fun n ↦ coverage n (θ n)) atTop (𝓝 c)) :
    TendstoUniformlyOn coverage (fun _ ↦ c) atTop K

theorem coverage_tendsto {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    {Z : ∀ n, Ω n → ℝ} {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (hZ : TendstoInDistribution Z atTop id P Q)
    {C : Set ℝ} (hC : MeasurableSet C) (hQ : Q (frontier C) = 0) :
    Tendsto (fun n ↦ (P n).real (Z n ⁻¹' C)) atTop (𝓝 (Q.real C))
```

### Row-dependent continuous mapping

[Source](../../lean/Asymptotics/Uniform/Mapping.lean)

```lean
theorem tendstoUniformlyOn_of_jointly_continuousAt {T E F : Type*}
    [MetricSpace T] [MetricSpace E] [MetricSpace F] {K : Set E} (hK : IsCompact K)
    {H : T → E → F} {a : ℕ → T} {p : T} (ha : Tendsto a atTop (𝓝 p))
    (hH : ∀ x ∈ K, ContinuousAt (fun u : T × E ↦ H u.1 u.2) (p, x)) :
    TendstoUniformlyOn (fun n ↦ H (a n)) (H p) atTop K

theorem continuous_comp_of_uniformOn_compacts {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    {Q : Measure E} [IsProbabilityMeasure Q] {X : ∀ n, Ω n → E}
    (hX : TendstoInDistribution X atTop id P Q)
    {g : ℕ → E → F} {f : E → F} (hf : Continuous f) (hg : ∀ n, Measurable (g n))
    (hunif : ∀ K : Set E, IsCompact K → TendstoUniformlyOn g f atTop K) :
    TendstoInDistribution (fun n ↦ g n ∘ X n) atTop f P Q
```

## Verification

Each module passed the prescribed command from `dev/lean/`, with one
Lean invocation at a time. The timings below are the final successful
standalone check of each module, measured with
`/usr/bin/time -f '%e s %M KB'`.

| Module | Wall time (s) | Peak RSS (KB) |
| --- | ---: | ---: |
| CLT | 6.00 | 1,826,440 |
| Coverage | 3.01 | 1,641,784 |
| Mapping | 4.73 | 1,675,992 |
| ExpMoments | 8.24 | 1,854,436 |
| ExpFamily | 8.40 | 1,847,756 |
| ExpWald | 4.01 | 1,807,244 |
| Poisson | 4.44 | 1,805,596 |
| PoissonWald | 4.66 | 1,802,348 |
| PoissonLR | 7.54 | 1,810,248 |

The slowest final standalone checks were `ExpFamily` and `ExpMoments`.
`ExpMoments` used the most memory in that set. The largest observed
standalone peak during iteration was 2,115,212 KB on a rejected
`ExpFamily` check.

`lake build Asymptotics` passed with all nine modules temporarily imported.
The first full integration took 43.82 s and reported peak RSS of
1,581,616 KB. The final incremental build after formatting passed with
8,268 jobs in 16.71 s and reported peak RSS of 1,580,480 KB. The log
replayed existing warnings from the discrete-family modules. The new
modules built without warnings in the final run.

The temporary imports were removed and
`git diff --exit-code dev/lean/Asymptotics.lean` passed. The new Lean source
contains no `sorry`, `admit`, `axiom`, or `native_decide`.
