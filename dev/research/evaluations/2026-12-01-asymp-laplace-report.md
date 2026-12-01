# TASK-622 · Non-smooth Laplace asymptotics

The joint interior theorem applies to every measurable estimator sequence whose probability of failing to maximize tends to zero. Its conclusion is consistency and a centered root-sample-size Gaussian limit with covariance \(b^2 I_2\), in dossier order \((\mu,b)\). The quantifier includes every measurable choice from the sample median interval for even samples. With location held at its true value, the scale MLE is consistent and its root-sample-size limit has variance \(b^2\). [Laplace.lean](../../lean/Asymptotics/NonSmooth/Laplace.lean), [Laplace dossier](../../../univariateML-cpp/include/cppunivariate/distributions/laplace/README.md)

## Hypotheses and proof

- `NonSmoothConcaveLikelihood` retains concavity and `ScoreMoments`, including positive definite information, a measurable centered score, and the variance identity for each projection. It asks for measurable, square-integrable single-observation remainders and two deterministic limits for each fixed direction \(h\). The mean multiplied by \(n\) tends to \(h^\top J h/2\) and the variance multiplied by \(n\) tends to zero. `RegularConcaveLikelihood` asks for the resulting sample-level pointwise convergence in probability. `toRegular` proves that condition by independent summation and Chebyshev's inequality. Neither structure assumes differentiability of the individual criteria. [Likelihood.lean](../../lean/Asymptotics/NonSmooth/Likelihood.lean), [Expansion.lean](../../lean/Asymptotics/Convex/Expansion.lean), [Gaussian.lean](../../lean/Asymptotics/Convex/Gaussian.lean)
- In source coordinates \((\eta,\nu)=(1/b,\mu/b)\), write \(a=bh_0\), \(v=\mu h_0-h_1\), \(c=1+ta\), and \(d=tv/c\). For \(c>0\), the negative log-likelihood remainder is \(ta-\log c+cK(Z,d)\), where \(Z=(X-\mu)/b\) and \(K(z,d)=|z+d|-|z|-d\operatorname{sgn}z\). The kink remainder is nonnegative, bounded above by \(2|d|\), and vanishes whenever \(|z|>|d|\). Integration on the crossing interval gives \(\mathbb E K(Z,d)=|d|+e^{-|d|}-1\). Consequently the remainder variance is bounded by \(2c^2|d|(|d|+e^{-|d|}-1)\). Ordinary scalar Taylor limits for the exact mean terms give the quadratic coefficient \((a^2+v^2)/2\) and the variance limit along \(t=n^{-1/2}\). [Laplace.lean](../../lean/Asymptotics/NonSmooth/Laplace.lean)
- Under the standard Laplace law, \(1-|Z|\) and \(\operatorname{sgn}Z\) have zero means, unit variances, and zero covariance. The absolute moments are \(\mathbb E|Z|^k=k!\), and the mixed moment vanishes by reflection. The source score projection is \(a(1-|Z|)-v\operatorname{sgn}Z\), so its variance supplies the same quadratic form as the remainder. The chart transfers the MLE limit to the dossier parametrization and gives Fisher information \(b^{-2} I_2\). [Laplace.lean](../../lean/Asymptotics/NonSmooth/Laplace.lean), [Model.lean](../../lean/Asymptotics/LocScale/Model.lean)
- With location held, the proof uses the finite-sample characterization of the maximizing scale as the sample mean of absolute deviations. A zero deviation gives an unbounded likelihood. The absolute deviation has mean \(b\) and variance \(b^2\). The scalar IID CLT and the vanishing probability of maximization failure give the conclusion for every measurable maximizing sequence. [Laplace.lean](../../lean/Asymptotics/NonSmooth/Laplace.lean), [Family/Laplace.lean](../../lean/UnivariateML/Family/Laplace.lean)

## Scope

All three targets have Lean proofs, including the family-specific score and remainder moments. The results take a measurable estimator sequence as input. The joint proof uses the existing location-scale chart transfer. The held-location proof uses the exact finite-sample maximizer and a scalar CLT. Both routes fit within the existing shared APIs. The coordinator can import `Asymptotics.NonSmooth.Laplace` from the umbrella module, which also imports the generic interface.

## Public statements

In the generic statements, `E = EuclideanSpace ℝ (Fin d)` and `operator = Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ)`. In the Laplace statements, `V = EuclideanSpace ℝ (Fin 2)`. Its coordinates are `p 0 = μ` and `p 1 = b`.

```lean
structure NonSmoothConcaveLikelihood (parameter : InteriorPoint E) (logDensity : X → E → ℝ)
    (score : X → E) (J : Matrix (Fin d) (Fin d) ℝ) : Prop
    extends ScoreMoments ν score J where
  concave : ∀ x, ConcaveOn ℝ parameter.domain (logDensity x)
  measurable_remainder : ∀ (h : E) (n : ℕ), Measurable
    (likelihoodRemainder logDensity score parameter.truth
      ((Real.sqrt (n : ℝ))⁻¹ • h))
  remainder_memLp : ∀ (h : E) (n : ℕ), MemLp
    (likelihoodRemainder logDensity score parameter.truth
      ((Real.sqrt (n : ℝ))⁻¹ • h)) 2 ν
  mean_limit : ∀ h : E, Tendsto (fun n : ℕ ↦ (n : ℝ) *
    ∫ x, likelihoodRemainder logDensity score parameter.truth
      ((Real.sqrt (n : ℝ))⁻¹ • h) x ∂ν)
    atTop (𝓝 (⟪operator J h, h⟫ / 2))
  variance_limit : ∀ h : E, Tendsto (fun n : ℕ ↦ (n : ℝ) *
    Var[likelihoodRemainder logDensity score parameter.truth
      ((Real.sqrt (n : ℝ))⁻¹ • h); ν]) atTop (𝓝 0)
```

```lean
theorem NonSmoothConcaveLikelihood.toRegular
    {parameter : InteriorPoint E} {logDensity : X → E → ℝ} {score : X → E}
    {J : Matrix (Fin d) (Fin d) ℝ}
    (H : NonSmoothConcaveLikelihood (ν := ν) parameter logDensity score J)
    (sample : IIDSample P ν) :
    RegularConcaveLikelihood sample parameter logDensity score J
```

```lean
theorem NonSmoothConcaveLikelihood.mle_limit
    {sample : IIDSample P ν} {parameter : InteriorPoint E}
    {logDensity : X → E → ℝ} {score : X → E} {J : Matrix (Fin d) (Fin d) ℝ}
    (H : NonSmoothConcaveLikelihood (ν := ν) parameter logDensity score J)
    (m : EstimatorSequence Ω E)
    (hmax : MaximizesInProbability sample logDensity parameter.domain m) :
    TendstoInMeasure P
      (fun n ω ↦ rootNError m.estimate parameter.truth n ω -
        operator J⁻¹ (normalizedScore sample score n ω)) atTop (fun _ ↦ 0) ∧
      Consistent P m.estimate parameter.truth ∧ Efficient P m.estimate parameter.truth J
```

```lean
theorem integral_kink (d : ℝ) :
    (∫ z : ℝ, (exp (-|z|) / 2) * kink z d) = |d| + exp (-|d|) - 1
```

```lean
theorem integral_remainder {p h : V} (hp : p ∈ LocScale.domain) {t : ℝ}
    (hc : 0 < relativeScale p h t) :
    (∫ x, likelihoodRemainder (LocScale.sourceLogDensity loss)
      (LocScale.sourceScore loss (LocScale.toSource p)) (LocScale.toSource p)
      (t • h) x ∂LocScale.law loss p) =
      smoothRemainder p h t + relativeScale p h t *
        (|shift p h t| + Real.exp (-|shift p h t|) - 1)
```

```lean
theorem variance_remainder_le {p h : V} (hp : p ∈ LocScale.domain) {t : ℝ}
    (hc : 0 < relativeScale p h t) :
    Var[likelihoodRemainder (LocScale.sourceLogDensity loss)
      (LocScale.sourceScore loss (LocScale.toSource p)) (LocScale.toSource p)
      (t • h); LocScale.law loss p] ≤
      relativeScale p h t ^ 2 * (2 * |shift p h t|) *
        (|shift p h t| + Real.exp (-|shift p h t|) - 1)
```

```lean
theorem isProbabilityMeasure_law {p : V} (hp : p ∈ LocScale.domain) :
    IsProbabilityMeasure (LocScale.law loss p)

theorem logDensity_eq {p : V} (hp : p ∈ LocScale.domain) (x : ℝ) :
    LocScale.logDensity loss x p = UnivariateML.Laplace.logDensity (p 0) (p 1) x
```

```lean
@[expose] noncomputable def information (p : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  Matrix.diagonal (fun _ ↦ (p 1 ^ 2)⁻¹)

theorem information_eq {p : V} (hp : p ∈ LocScale.domain) :
    LocScale.information loss p = information p
```

```lean
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (hp : p ∈ LocScale.domain) (sample : IIDSample P (LocScale.law loss p))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample
      (fun x q ↦ UnivariateML.Laplace.logDensity (q 0) (q 1) x) LocScale.domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

```lean
theorem heldLocation_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ LocScale.domain)
    (sample : IIDSample P (LocScale.law loss p)) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample (fun x b ↦ UnivariateML.Laplace.logDensity (p 0) b x)
      (Ioi 0) m) :
    Consistent P m.estimate (p 1) ∧
      TendstoInDistribution (rootNError m.estimate (p 1)) atTop id (fun _ ↦ P)
        (gaussianReal 0 (p 1 ^ 2).toNNReal)
```

## Lean verification

Each check used the CPU wrapper, niceness 10, and `LEAN_NUM_THREADS=1`. Elapsed time and peak RSS come from `/usr/bin/time -f '%e s %M KB'`.

| Check | Elapsed | Peak RSS |
| --- | ---: | ---: |
| `lake env lean Asymptotics/NonSmooth/Laplace.lean` | 25.38 s | 1,910,544 KB |
| `lake env lean Asymptotics/NonSmooth/Likelihood.lean` | 11.63 s | 1,763,852 KB |
| `lake build Asymptotics` | 51.41 s | 1,625,812 KB |

`Laplace.lean` was the slower standalone module and had the highest measured peak RSS. The umbrella build succeeded with 8,258 jobs and replayed existing lint warnings in unrelated modules. The temporary umbrella import was removed, and `git diff --exit-code dev/lean/Asymptotics.lean` passed. Both new modules contain complete proofs.
