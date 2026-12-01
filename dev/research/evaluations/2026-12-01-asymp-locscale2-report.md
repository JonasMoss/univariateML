# TASK-617 · Interior location-scale and log-location-scale asymptotics

The Lean theorems give consistency and the centered root-sample-size Gaussian limit with inverse Fisher information for every measurable estimator sequence that maximizes with probability tending to one. The family results cover logistic, maximum Gumbel, normal, Weibull, log-logistic, inverse Weibull, and lognormal. The scope is an interior truth with both model parameters free.

## Moment and remainder arguments

- The common score theorem applies to a \(C^2\) loss \(g\) with \(g''\geq 0\), \(g''(0)>0\), and integrable weight \(e^{-g(z)}(1+z^2)(1+g'(z)^2+|g''(z)|)\). The standardized directional score is \(a-(az+b)g'(z)\). Integrating the derivatives of \(e^{-g(z)}(az+b)\) and \(e^{-g(z)}(az+b)^2g'(z)\) gives centering and the curvature identity. The directional curvature \(a^2+g''(z)(az+b)^2\) is strictly positive at zero in each nonzero direction. Logistic, Gumbel, and normal use this theorem. [Moments.lean](../../lean/Asymptotics/LocScale/Moments.lean)
- A globally bounded \(g''\) and a finite fourth observation moment give the eventual scaled remainder envelope and square integrability of every row. The source log-scale term has a constant directional bound once the perturbed inverse scale stays above half its true value. Logistic and normal use this sufficient condition. [Taylor.lean](../../lean/Asymptotics/LocScale/Taylor.lean)
- The local version requires a bound on \(g''\) along each sufficiently short residual segment. The bound times the squared residual direction must be in \(L^2\). The proof replaces the finitely many rows outside \(L^2\) by zero for the independent-sum argument and uses eventual equality. This accommodates Gumbel, whose source formula evaluated at a negative perturbed inverse scale can grow too quickly in the exponential tail. For Gumbel the bound is a direction-dependent constant times \(1+e^{-2z}\). Its square times the affine residual's fourth power is integrable against the base density. [Taylor.lean](../../lean/Asymptotics/LocScale/Taylor.lean), [Gumbel.lean](../../lean/Asymptotics/LocScale/Gumbel.lean)
- For logistic the scale score variance is \((\pi^2+3)/9\). The proof obtains \(\int z^2 f(z)\,dz=\pi^2/3\) from the paired geometric series for the right tail and Mathlib's zeta value at two. The density satisfies \(f''=f-6f^2\). Integrating the derivative of \(z^2f'-2zf\) gives the weighted \(f^2\) integral, and expected curvature gives the scale score variance. [Logistic.lean](../../lean/Asymptotics/Families/Logistic.lean)

## Observation and parameter transformations

The observation map is \(y=\exp(sx)\), with \(s=1\) or \(-1\). Its inverse has absolute derivative \(1/y\). The pushed law has the induced density against Lebesgue measure on the positive half-line, and the additive \(-\log y\) term preserves the maximizing event. The chart from latent \((\mu,\sigma)\) to reported shape and physical scale is \((1/\sigma,\exp(s\mu))\). The information is the latent information conjugated by the inverse Jacobian. The total extension of the chart recovers the original estimates on failure events too. [LogLocScale/Model.lean](../../lean/Asymptotics/LogLocScale/Model.lean)

| Dossier | Reported coordinates | Source | Lean lines |
| --- | --- | --- | ---: |
| logis | location, scale | Logistic | 927 (+380 net) |
| gumbel | \(\mu,\sigma\) | Maximum Gumbel | 296 |
| norm | mean, sd | Normal | 97 |
| weibull | shape, scale | Maximum Gumbel on \(-\log X\), hence minimum Gumbel on \(\log X\) | 43 |
| llogis | shape, scale | Logistic on \(\log X\) | 56 |
| invweibull | shape, scale | Maximum Gumbel on \(\log X\) | 43 |
| lnorm | meanlog, sdlog | Normal on \(\log X\) | 41 |

Line counts are physical lines in each family module. The logistic count includes the finite-sample development from TASK-615. The log-family files each prove the dossier log-density formula as well as the limit.

## Scope decisions

**Fréchet.** The package's Fréchet family has shape \(\lambda\), physical scale \(\sigma\), and threshold \(\mu\). With the threshold fixed, \(X-\mu\) has exactly the two-parameter inverse Weibull law. With all three free, the map \(\log(X-\mu)\) depends on the estimated threshold and the support \(X>\mu\) moves. The all-free package fit also imposes \(\lambda\geq1\). The dossier records an unbounded likelihood when shape is unrestricted. An all-free Fréchet limit would require a separate treatment of the moving support and the estimator's global maximization. [Fréchet dossier](../../../univariateML-cpp/include/cppunivariate/distributions/frechet/README.md), [Inverse Weibull dossier](../../../univariateML-cpp/include/cppunivariate/distributions/invweibull/README.md)

**Laplace stretch.** The inverse-scale criterion is concave. Its location curvature comes from observations crossing the absolute-value kink, so the almost-everywhere pointwise second derivative misses that term. In source direction \((a,b)\) expressed on the standardized residual, the perturbation is \(z\mapsto(1+ta)z+tb\). For small \(t\), write \(c=1+ta>0\) and \(d=tb/c\). The kink remainder is \(c(|z+d|-|z|-d\,\operatorname{sgn}z)\). It has height \(O(|t|)\) and is supported on the interval between \(0\) and \(-d\). Its mean divided by \(t^2\) tends to \(f(0)b^2\) by continuity of the base density, and its second moment is \(O(|t|^3)\). Adding the smooth log-scale term gives the directional quadratic coefficient \((a^2+b^2)/2\) for standard Laplace, where \(f(0)=1/2\). This supplies the analytic route for the existing non-smooth Hjort–Pollard argument via remainder moments. The crossing-strip bounds and score identities remain to be formalized. [Laplace dossier](../../../univariateML-cpp/include/cppunivariate/distributions/laplace/README.md), [Expansion.lean](../../lean/Asymptotics/Convex/Expansion.lean)

## Shared integration

LocScale.Model factors out the envelope-to-moment limits and the final chart transfer from a regular source likelihood. LocScale.Moments provides the weighted integration-by-parts theorem and transports fourth moments. LocScale.Taylor provides both bounded and local second-derivative conditions. LogLocScale.Model uses the existing IIDSample.mapObservations and maximization equivalence from ExpFamily.DataTransform, and Reparam.efficient_map for the reported coordinates.

For integration, import Asymptotics.LocScale.Gumbel, Asymptotics.LocScale.Normal, and Asymptotics.LogLocScale.{Weibull,InvWeibull,LogLogistic,Lognormal} from Asymptotics.lean. Their imports pull in both shared additions.

## Public statements

The excerpts use the source files' local notation. In each file V is EuclideanSpace ℝ (Fin 2), and op is the real Euclidean continuous-linear-map representation of a matrix. The logistic notation loss denotes UnivariateML.LocScaleInstances.logisticLoss. The assertions below use the ambient sample-space and probability-measure instances declared in the source files.

### `LocScale/Model.lean`

```lean
theorem remainder_limits_of_envelope {ν : Measure ℝ} [IsProbabilityMeasure ν]
    {R : ℕ → ℝ → ℝ} {B K : ℝ → ℝ}
    (hB : MemLp B 2 ν) (hR : ∀ n, Measurable (R n))
    (hbound : ∀ᶠ n : ℕ in atTop, ∀ᵐ x ∂ν, ‖(n : ℝ) * R n x‖ ≤ B x)
    (hpoint : ∀ᵐ x ∂ν, Tendsto (fun n : ℕ ↦ (n : ℝ) * R n x) atTop (𝓝 (K x)))
    (hint : ∀ n, MemLp (R n) 2 ν) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) * ∫ x, R n x ∂ν) atTop (𝓝 (∫ x, K x ∂ν)) ∧
      Tendsto (fun n : ℕ ↦ (n : ℝ) * Var[R n; ν]) atTop (𝓝 0)

theorem mle_limit_of_regular {g : ℝ → ℝ} {p : V} (hp : p ∈ domain)
    (sample : IIDSample P (law g p))
    (hregular : RegularConcaveLikelihood sample (sourcePoint (toSource p) (toSource_mapsTo hp))
      (sourceLogDensity g) (sourceScore g (toSource p)) (sourceInformation g p))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample (logDensity g) domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information g p)
```

### `LocScale/Moments.lean`

```lean
theorem affine_sq_memLp_of_fourth_moment {g : ℝ → ℝ} {p : V} (hp : p ∈ domain)
    (hg : Continuous g) [IsProbabilityMeasure (law g p)]
    (h₄ : Integrable (fun z ↦ baseDensity g z * z ^ 4)) (a b : ℝ) :
    MemLp (fun x : ℝ ↦ (a * x - b) ^ 2) 2 (law g p)

theorem scoreMoments_and_curvature {g : ℝ → ℝ} (hg : ContDiff ℝ 2 g)
    {p : V} (hp : p ∈ domain)
    (hW : Integrable (fun z ↦ baseDensity g z *
      ((1 + z ^ 2) * (1 + deriv g z ^ 2 + |deriv (deriv g) z|))))
    (hnn : ∀ z, 0 ≤ deriv (deriv g) z) (hpos : 0 < deriv (deriv g) 0) :
    ScoreMoments (law g p) (sourceScore g (toSource p)) (sourceInformation g p) ∧
      ∀ v, (∫ x, sourceCurvature g (toSource p) v x ∂law g p) =
        ⟪op (sourceInformation g p) v, v⟫
```

### `LocScale/Taylor.lean`

```lean
theorem remainderMoments_of_bounded_second_deriv {g : ℝ → ℝ} (hg : ContDiff ℝ 2 g)
    {p : V} (hp : p ∈ domain) [IsProbabilityMeasure (law g p)] {C : ℝ}
    (hC : ∀ z, |deriv (deriv g) z| ≤ C)
    (hm : ∀ a b : ℝ, MemLp (fun x : ℝ ↦ (a * x - b) ^ 2) 2 (law g p))
    (hcurvature : ∀ v, (∫ x, sourceCurvature g (toSource p) v x ∂law g p) =
      ⟪op (sourceInformation g p) v, v⟫) :
    RemainderMoments g p

theorem regular_of_local_envelope {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {g : ℝ → ℝ} {p : V}
    (hp : p ∈ domain) (hg : ContDiff ℝ 2 g) (hconvex : ConvexOn ℝ univ g)
    (sample : IIDSample P (law g p)) [IsProbabilityMeasure (law g p)]
    (hs : ScoreMoments (law g p) (sourceScore g (toSource p)) (sourceInformation g p))
    {B : V → ℝ → ℝ} (hB : ∀ v, MemLp (B v) 2 (law g p))
    (hbound : ∀ (v : V), ∀ᶠ n : ℕ in atTop, ∀ᵐ x ∂law g p,
      ‖(n : ℝ) * likelihoodRemainder (sourceLogDensity g) (sourceScore g (toSource p))
        (toSource p) ((Real.sqrt (n : ℝ))⁻¹ • v) x‖ ≤ B v x)
    (hcurvature : ∀ v, (∫ x, sourceCurvature g (toSource p) v x ∂law g p) =
      ⟪op (sourceInformation g p) v, v⟫) :
    RegularConcaveLikelihood sample (sourcePoint (toSource p) (toSource_mapsTo hp))
      (sourceLogDensity g) (sourceScore g (toSource p)) (sourceInformation g p)

theorem regular_of_local_second_deriv {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {g : ℝ → ℝ} {p : V}
    (hp : p ∈ domain) (hg : ContDiff ℝ 2 g) (hconvex : ConvexOn ℝ univ g)
    (sample : IIDSample P (law g p)) [IsProbabilityMeasure (law g p)]
    (hs : ScoreMoments (law g p) (sourceScore g (toSource p)) (sourceInformation g p))
    {H : V → ℝ → ℝ} {δ : V → ℝ} (hδ : ∀ v, 0 < δ v)
    (hH : ∀ v, MemLp (fun x ↦ H v x * (v 0 * x - v 1) ^ 2) 2 (law g p))
    (hbound : ∀ (v : V) (x t : ℝ), |t| ≤ δ v →
      ∀ z ∈ uIoo ((toSource p) 0 * x - (toSource p) 1)
        ((toSource p) 0 * x - (toSource p) 1 + t * (v 0 * x - v 1)),
        |deriv (deriv g) z| ≤ H v x)
    (hcurvature : ∀ v, (∫ x, sourceCurvature g (toSource p) v x ∂law g p) =
      ⟪op (sourceInformation g p) v, v⟫) :
    RegularConcaveLikelihood sample (sourcePoint (toSource p) (toSource_mapsTo hp))
      (sourceLogDensity g) (sourceScore g (toSource p)) (sourceInformation g p)
```

### `Families/Logistic.lean`

```lean
theorem integral_standard_second_moment : (∫ z, density z * z ^ 2) = π ^ 2 / 3

theorem integral_scale_score_sq :
    (∫ z, density z * (z * deriv loss z - 1) ^ 2) = (π ^ 2 + 3) / 9

theorem scoreMoments {p : V} (hp : p ∈ LocScale.domain) :
    ScoreMoments (LocScale.law loss p) (LocScale.sourceScore loss (LocScale.toSource p))
      (LocScale.sourceInformation loss p)

theorem integral_sourceCurvature_eq_information {p : V} (hp : p ∈ LocScale.domain) (v : V) :
    (∫ x, LocScale.sourceCurvature loss (LocScale.toSource p) v x ∂LocScale.law loss p) =
      ⟪Matrix.toEuclideanCLM (𝕜

theorem remainderMoments {p : V} (hp : p ∈ LocScale.domain) :
    LocScale.RemainderMoments loss p

theorem mle_limit {p : V} (hp : p ∈ LocScale.domain)
    (sample : IIDSample P (LocScale.law loss p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample (LocScale.logDensity loss) LocScale.domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (LocScale.information loss p)
```

### `LocScale/Gumbel.lean`

```lean
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (hp : p ∈ LocScale.domain) (sample : IIDSample P (LocScale.law loss p))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample (LocScale.logDensity loss) LocScale.domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (LocScale.information loss p)
```

### `LocScale/Normal.lean`

```lean
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (hp : p ∈ domain) (sample : IIDSample P (law loss p))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample (logDensity loss) domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information loss p)
```

### `LogLocScale/Model.lean`

```lean
theorem law_map_coe_eq_withDensity (g : ℝ → ℝ) (reflected : Bool) (p : V) :
    (law g reflected p).map (fun y : Positive ↦ (y : ℝ)) =
      (volume.restrict (Ioi (0 : ℝ))).withDensity
        (fun y ↦ ENNReal.ofReal (Real.exp
          (LocScale.logDensity g (sign reflected * Real.log y) p - Real.log y)))

theorem mle_limit_of_source {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {g : ℝ → ℝ} {p : V} (reflected : Bool)
    (hsource : ∀ (s : IIDSample P (LocScale.law g p)) (m : EstimatorSequence Ω V),
      MaximizesInProbability s (LocScale.logDensity g) LocScale.domain m →
      Consistent P m.estimate p ∧ Efficient P m.estimate p (LocScale.information g p))
    (sample : IIDSample P (law g reflected p)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample (logDensity g reflected) LocScale.domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (LocScale.information g p)

theorem shapeScaleLogDensity_eq (g : ℝ → ℝ) (reflected : Bool) (y : Positive)
    {r : V} (hr : r ∈ shapeScaleDomain) :
    shapeScaleLogDensity g reflected y r = Real.log (r 0) -
      g (sign reflected * (r 0 * Real.log ((y : ℝ) / r 1))) - Real.log (y : ℝ)

theorem mle_limit_shapeScale {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {g : ℝ → ℝ} (reflected : Bool)
    {r : V} (hr : r ∈ shapeScaleDomain)
    (hsource : ∀ (s : IIDSample P (LocScale.law g (toLatent reflected r)))
        (m : EstimatorSequence Ω V),
      MaximizesInProbability s (LocScale.logDensity g) LocScale.domain m →
      Consistent P m.estimate (toLatent reflected r) ∧
        Efficient P m.estimate (toLatent reflected r)
          (LocScale.information g (toLatent reflected r)))
    (sample : IIDSample P (shapeScaleLaw g reflected r)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample (shapeScaleLogDensity g reflected) shapeScaleDomain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (shapeScaleInformation g reflected r)
```

### `LogLocScale/Weibull.lean`

```lean
theorem logDensity_eq (y : Positive) {r : V} (hr : r ∈ shapeScaleDomain) :
    logDensity y r = Real.log (r 0) - Real.log (y : ℝ) +
      r 0 * Real.log ((y : ℝ) / r 1) - ((y : ℝ) / r 1) ^ (r 0)

theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ shapeScaleDomain) (sample : IIDSample P (law r))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity shapeScaleDomain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (information r)
```

### `LogLocScale/LogLogistic.lean`

```lean
theorem logDensity_eq (y : Positive) {r : V} (hr : r ∈ shapeScaleDomain) :
    logDensity y r = Real.log (r 0) - Real.log (y : ℝ) +
      r 0 * Real.log ((y : ℝ) / r 1) -
        2 * Real.log (1 + ((y : ℝ) / r 1) ^ (r 0))

theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ shapeScaleDomain) (sample : IIDSample P (law r))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity shapeScaleDomain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (information r)
```

### `LogLocScale/InvWeibull.lean`

```lean
theorem logDensity_eq (y : Positive) {r : V} (hr : r ∈ shapeScaleDomain) :
    logDensity y r = Real.log (r 0) - Real.log (y : ℝ) -
      r 0 * Real.log ((y : ℝ) / r 1) - ((y : ℝ) / r 1) ^ (-r 0)

theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ shapeScaleDomain) (sample : IIDSample P (law r))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity shapeScaleDomain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (information r)
```

### `LogLocScale/Lognormal.lean`

```lean
theorem logDensity_eq (y : Positive) (p : V) :
    logDensity y p = -Real.log (y : ℝ) - Real.log (p 1) -
      ((Real.log (y : ℝ) - p 0) / p 1) ^ 2 / 2 - Real.log (Real.sqrt (2 * Real.pi))

theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (hp : p ∈ LocScale.domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity LocScale.domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

## Verification and resource use

Standalone checks ran sequentially from the Lean project with the requested CPU wrapper, nice level 10, and LEAN_NUM_THREADS=1. Wall time and peak RSS were measured by /usr/bin/time.

| Standalone module | Wall time | Peak RSS |
| --- | ---: | ---: |
| LocScale/Model | 3.19 s | 1,885,568 KB |
| LocScale/Taylor | 2.81 s | 1,871,180 KB |
| LocScale/Moments | 6.85 s | 1,956,108 KB |
| Families/Logistic | 8.02 s | 1,963,600 KB |
| LocScale/Gumbel | 5.64 s | 1,920,896 KB |
| LocScale/Normal | 1.73 s | 1,810,508 KB |
| LogLocScale/Model | 2.88 s | 1,858,136 KB |
| LogLocScale/Weibull | 1.65 s | 1,788,196 KB |
| LogLocScale/LogLogistic | 1.72 s | 1,789,388 KB |
| LogLocScale/InvWeibull | 2.33 s | 1,787,308 KB |
| LogLocScale/Lognormal | 2.19 s | 1,788,488 KB |

Logistic was the slowest final standalone check and had the highest final standalone RSS. The slowest standalone iteration was an early logistic series proof at 33.93 s. A separate logistic iteration peaked at 2,190,416 KB.

The final integrated Lean build succeeded with 8,044 jobs in 5.19 s at 1,595,048 KB peak RSS. The preceding integration build, which rebuilt the changed modules and the root, succeeded in 45.57 s at 1,681,436 KB peak RSS. All six temporary imports were removed and git diff --exit-code dev/lean/Asymptotics.lean passed. The checked family statements have no proof placeholders or unproved score or remainder hypotheses.
