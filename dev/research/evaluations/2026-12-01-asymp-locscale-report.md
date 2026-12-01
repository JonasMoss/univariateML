# TASK-615 · Interior asymptotics for location-scale models

The Lean development proves inverse-scale concavity, the coordinate transfer, the pointwise Taylor limit for a smooth base loss, and measurable joint logistic MLE existence for sample sizes at least two. The generic limit takes one-observation moment conditions. The logistic limit remains conditional on verification of those moments.

## Route

Write $g=-\log f$, with the base density $f=\exp(-g)$ normalized to integrate to one. The source parameter is $(\eta,\xi)=(1/\sigma,\mu/\sigma)$. The log density at $x$ is $\log\eta-g(\eta x-\xi)$. The concavity proof reuses `UnivariateML.LocationScale.concave_inverseLogLik` for a single observation. Convexity of $g$ suffices for the transfer theorem. The logistic leaf proves strict convexity separately.

Burridge studies the inverse-scale transformation for grouped and censored location-scale regression. Pratt studies concavity of the log likelihood in a related regression setting. The complete-data Lean argument uses the affine residual and concavity of the logarithm on positive inverse scales. [Burridge (1981)](https://doi.org/10.1111/j.2517-6161.1981.tb01146.x), [Pratt (1981)](https://doi.org/10.1080/01621459.1981.10477613)

The source score is $(1/\eta-xg'(z),g'(z))$ at $z=\eta x-\xi$. The negative directional log-likelihood curvature is $(v_0/\eta)^2+g''(z)(v_0x-v_1)^2$. The Taylor module derives the observationwise root-$n$ remainder limit from $C^2$ smoothness. Given an eventual $L^2$ envelope for the scaled remainder and the expected curvature identity, dominated convergence gives the mean limit and a variance bound of order $1/n$ for the sum. The route uses the concave MLE theorem and the delta method for $(\xi/\eta,1/\eta)$.

The target score is $(g'(z),zg'(z)-1)/\sigma$ at $z=(x-\mu)/\sigma$. The Fisher variance theorem derives its directional variance from the source score variance and the explicit inverse Jacobian. The chart maps retain the other coordinate at zero scale so that the transfer applies to every measurable sequence maximizing in probability, including sequences with off-domain values on failure events.

The finite-sample logistic maximum and uniqueness come from `UnivariateML.LocScaleInstances.logistic_existsUnique_mle`. The selector is measurable by projecting the closed maximizing graph over a countable compact exhaustion of the positive-scale domain. The logistic law is nonatomic, so the first two independent observations are distinct almost surely. The selector uses $(0,1)$ on constant data, including the singleton case.

## Main public statements

Below, `V` denotes `EuclideanSpace ℝ (Fin 2)`, `op` denotes `Matrix.toEuclideanCLM (𝕜 := ℝ)`, and the logistic notation `loss` denotes `UnivariateML.LocScaleInstances.logisticLoss`. See [Model.lean](../../lean/Asymptotics/LocScale/Model.lean), [Taylor.lean](../../lean/Asymptotics/LocScale/Taylor.lean), and [Logistic.lean](../../lean/Asymptotics/Families/Logistic.lean).

### `LocScale/Model.lean`

```lean
theorem sourceLogDensity_concave {g : ℝ → ℝ} (hg : ConvexOn ℝ univ g) (x : ℝ) :
    ConcaveOn ℝ sourceDomain (sourceLogDensity g x)

theorem integral_standardized {g : ℝ → ℝ} {p : V} (hp : p ∈ domain)
    (hg : Continuous g) (F : ℝ → ℝ) :
    (∫ x, F ((x - p 0) / p 1) ∂law g p) =
      ∫ z, Real.exp (-g z) * F z

theorem fisher_information {g : ℝ → ℝ} {p : V} (hp : p ∈ domain)
    (hs : ScoreMoments (law g p) (sourceScore g (toSource p)) (sourceInformation g p))
    (v : V) :
    Var[fun x ↦ ⟪score g p x, v⟫; law g p] = ⟪op (information g p) v, v⟫

theorem regular {g : ℝ → ℝ} {p : V} (hp : p ∈ domain)
    (hg : ConvexOn ℝ univ g) (sample : IIDSample P (law g p))
    (hs : ScoreMoments (law g p) (sourceScore g (toSource p)) (sourceInformation g p))
    (hr : RemainderMoments g p) :
    RegularConcaveLikelihood sample (sourcePoint (toSource p) (toSource_mapsTo hp))
      (sourceLogDensity g) (sourceScore g (toSource p)) (sourceInformation g p) where
  toScoreMoments

theorem mle_limit {g : ℝ → ℝ} {p : V} (hp : p ∈ domain)
    (hg : ConvexOn ℝ univ g) (sample : IIDSample P (law g p))
    (hs : ScoreMoments (law g p) (sourceScore g (toSource p)) (sourceInformation g p))
    (hr : RemainderMoments g p) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample (logDensity g) domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information g p)

```

### `LocScale/Taylor.lean`

```lean
theorem rootN_remainder_tendsto {g : ℝ → ℝ} (hg : ContDiff ℝ 2 g)
    {q : V} (hq : q ∈ sourceDomain) (v : V) (x : ℝ) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) * likelihoodRemainder (sourceLogDensity g)
      (sourceScore g q) q ((Real.sqrt (n : ℝ))⁻¹ • v) x)
      atTop (𝓝 (sourceCurvature g q v x / 2))

theorem remainderMoments_of_curvature {g : ℝ → ℝ} (hg : ContDiff ℝ 2 g)
    {p : V} (hp : p ∈ domain) [IsProbabilityMeasure (law g p)] {B : V → ℝ → ℝ}
    (hB : ∀ v, MemLp (B v) 2 (law g p))
    (hbound : ∀ (v : V), ∀ᶠ n : ℕ in atTop, ∀ᵐ x ∂law g p,
      ‖(n : ℝ) * likelihoodRemainder (sourceLogDensity g) (sourceScore g (toSource p))
        (toSource p) ((Real.sqrt (n : ℝ))⁻¹ • v) x‖ ≤ B v x)
    (hcurvature : ∀ v, (∫ x, sourceCurvature g (toSource p) v x ∂law g p) =
      ⟪op (sourceInformation g p) v, v⟫)
    (hint : ∀ (v : V) (n : ℕ), MemLp
      (likelihoodRemainder (sourceLogDensity g) (sourceScore g (toSource p)) (toSource p)
        ((Real.sqrt (n : ℝ))⁻¹ • v)) 2 (law g p)) :
    RemainderMoments g p

```

### `Families/Logistic.lean`

```lean
theorem isProbabilityMeasure_law {p : V} (hp : p ∈ LocScale.domain) :
    IsProbabilityMeasure (LocScale.law loss p)

theorem integral_location_score_sq : (∫ z, density z * (deriv loss z) ^ 2) = 1 / 3

theorem integral_location_scale_score :
    (∫ z, density z * (deriv loss z * (z * deriv loss z - 1))) = 0

theorem existsUnique_mle_nonconstant {n : ℕ} {x : Fin n → ℝ}
    (hx : UnivariateML.LocationScale.Nonconstant x) :
    ∃! p, p ∈ LocScale.domain ∧
      IsMaxOn (finLogLikelihood (LocScale.logDensity loss) x) LocScale.domain p

theorem exists_mle_iff_nonconstant {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} :
    (∃ p ∈ LocScale.domain, IsMaxOn (finLogLikelihood (LocScale.logDensity loss) x)
      LocScale.domain p) ↔ UnivariateML.LocationScale.Nonconstant x

theorem integral_location_score : (∫ z, density z * deriv loss z) = 0

theorem integral_scale_score : (∫ z, density z * (z * deriv loss z - 1)) = 0

theorem integrable_abs_pow_mul_density (k : ℕ) :
    Integrable (fun z ↦ |z| ^ k * density z)

theorem exists_maximizesInProbability {p : V} (hp : p ∈ LocScale.domain)
    (sample : IIDSample P (LocScale.law loss p)) :
    ∃ m : EstimatorSequence Ω V,
      MaximizesInProbability sample (LocScale.logDensity loss) LocScale.domain m

theorem exists_measurable_mle {p : V} (hp : p ∈ LocScale.domain)
    (sample : IIDSample P (LocScale.law loss p)) :
    ∃ m : EstimatorSequence Ω V, (∀ n ω, m.estimate n ω ∈ LocScale.domain) ∧
      ∀ n ≥ 2, ∀ᵐ ω ∂P,
        IsMaxOn (sampleLogLikelihood sample (LocScale.logDensity loss) n ω)
          LocScale.domain (m.estimate n ω)

theorem mle_limit_of_moments {p : V} (hp : p ∈ LocScale.domain)
    (sample : IIDSample P (LocScale.law loss p))
    (hs : ScoreMoments (LocScale.law loss p) (LocScale.sourceScore loss (LocScale.toSource p))
      (LocScale.sourceInformation loss p))
    (hr : LocScale.RemainderMoments loss p) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample (LocScale.logDensity loss) LocScale.domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (LocScale.information loss p)

```

## Remaining proof obligations

- The generic path still asks for `ScoreMoments`, an expected-curvature identity, an eventual $L^2$ envelope for the scaled directional remainder, and square integrability of each row's remainder. The pointwise Taylor limit and the conversion of these conditions into the stochastic expansion are proved. A sufficient local envelope to investigate is $M(z)=(1+z^2)\sup_{|a-1|+|b|\le\delta}|g''(az+b)|$ with $M\in L^2(f)$ for some $\delta>0$. Transferring this bound through the one-dimensional Taylor theorem would remove the assumption on the scaled remainders themselves. A base-density condition package that discharges all of these fields is still missing. A route to the integration identities is to differentiate $f$, $zf$, and the directional likelihood derivatives, then integrate by parts with weighted tail control.
- For logistic the CDF derivative and normalization, centering of both standardized scores, all integer absolute moments of the density, the location score second moment $1/3$, and the zero cross moment are proved. The scale score second moment $(\pi^2+3)/9$ is still unevaluated in Lean. If $f$ is the standard logistic density, then $g''=2f$. The expected-curvature identity would reduce the scale calculation to $1+2\int z^2f(z)^2\,dz$. One route uses $f''=f-6f^2$, integration by parts, and the second moment $\int z^2f(z)\,dz=\pi^2/3$.
- The logistic source score covariance and positive definiteness, expected curvature identity, and remainder envelope still need proofs before `mle_limit_of_moments` yields the unconditional result. The Taylor limit itself is proved for logistic. The normal and Gumbel leaves were deferred.

## Shared modules

The integration requires importing `Asymptotics.Families.Logistic` from `Asymptotics.lean`. That import transitively includes both location-scale modules. There are no required changes to shared theorem statements. The finite-sample selector is in the logistic leaf because the shared argmax helper is for a real-valued parameter. A compact exhaustion lemma for a unique maximizer in a finite-dimensional domain could be factored out if another leaf can reuse it.

## Verification and resource use

Standalone Lean checks used the requested wrapper, `nice -n 10`, and `LEAN_NUM_THREADS=1` from `dev/lean`. Wall time and peak RSS come from `/usr/bin/time -f '%e s %M KB'`.

| Successful standalone check | Wall time | Peak RSS |
| --- | ---: | ---: |
| `Asymptotics/LocScale/Model.lean` | 4.08 s | 1,764,824 KB |
| `Asymptotics/LocScale/Taylor.lean` | 2.73 s | 1,710,860 KB |
| `Asymptotics/Families/Logistic.lean` | 5.39 s | 1,750,796 KB |

Logistic took the longest in the final standalone checks and reached 15.90 s in an earlier successful iteration. Model had the highest final standalone RSS. The highest RSS across iterations was 1,769,664 KB in an earlier Model check.

The final `lake build Asymptotics` with the new modules temporarily imported succeeded with 7,896 jobs in 8.14 s at 1,569,504 KB peak RSS. An earlier integrated build that rebuilt the root completed in 16.17 s. Both temporary imports were removed after the final build, and `git diff --exit-code dev/lean/Asymptotics.lean` passed. The three new modules contain no proof placeholders.
