# Asymptotics consolidation

TASK-612, branch `codex/asymp-tidy`.

## Shared modules and routes

- `Basic.Model` now owns `sampleLogLikelihood` and `normalizedScore` from
  `Convex.Likelihood`, and `empiricalMean` from `Wald.Consistency`.
  The range sums are canonical for an `IIDSample`. The `Fin n` forms and
  `sampleLogLikelihood_eq_fin` and `normalizedScore_eq_fin` give the
  finite-data vocabulary. `MaximizesInProbability` names the shared event
  condition with domain membership.
- `Basic.Argmax` generalizes Cauchy's private
  `measurable_maximizer_on_unit_interval` to
  `exists_measurable_argmax_on_compact` on a nonempty compact subset of the
  real line. `IIDSample.exists_measurable_mle_of_fin` lifts finite-data
  selectors to estimators using measurable versions of the observations.
- `Basic.Empirical` takes `IIDSample.empiricalMean_tendsto_ae` and
  `tendsto_measure_compl_of_ae_eventually` from `Wald.Consistency`.
  The compact uniform law uses the shared strong law in the space of
  continuous functions. `WaldCondition.consistent_of_isMaxOn` isolates
  the zero-slack specialization previously proved in the Cauchy leaf.
- `Basic.Limit` takes `BoundedInProbability` from `Convex.Argmin` and
  combines the three Portmanteau tail arguments in `exists_eventually_norm_tail`.
  `consistent_of_rootN_limit` moves from `Reparam.Delta`, which exports
  the old qualified name. The concave and local proofs share
  `limit_of_sub_tendstoInMeasure`, a Slutsky specialization for the
  difference between an estimator and its linear approximation.
- `Basic.Gaussian` owns `ScoreMoments.inverse_information_clt`. It uses
  the existing `iid_vector_clt` and replaces the repeated Gaussian
  projection calculation in `Convex.Gaussian` and `Local.Gaussian`.
  The private matrix inner-product symmetry proofs became
  `information_inner_comm`.

| Route hypothesis structure | Entry theorem | Family consumer |
| --- | --- | --- |
| `RegularConcaveLikelihood` | `RegularConcaveLikelihood.mle_limit` | Gamma |
| `WaldLocalLikelihood` | `WaldLocalLikelihood.mle_limit` | Cauchy location |
| `Reparam.ReparametrizedLikelihood` | `Reparam.ReparametrizedLikelihood.mle_limit` | Inverse Gaussian |

The structures start with sample, interior parameter, log density, score
at the truth, and information. The local route accepts the inverse-information
score limit as a field, retaining the scalar Gaussian law in the Cauchy result.
The coordinate-change route applies the concave theorem to the natural-coordinate
estimator and transfers the limit to mean–shape coordinates. The new named
`Gamma.score_variance` extracts the existing Fisher identity from the
concave field proof. `CauchyLocation.score_variance` and
`InvGauss.fisher_information` provide the corresponding identities in the
other leaves.

## Changed public statements

The table lists the changed fragments. All surrounding quantifiers and
conclusions are retained. In this table `S(ℓ)` denotes
`fun θ ↦ ∑ i ∈ Finset.range n, ℓ (sample.obs i ω) θ`, and `U(g)` denotes
`(Real.sqrt (n : ℝ))⁻¹ • ∑ i ∈ Finset.range n, g (sample.obs i ω)`.

| Declaration | Before | After |
| --- | --- | --- |
| `sampleLogLikelihood` | Parameter type from the finite-dimensional inner-product-space section | Arbitrary parameter type `Θ`, with the same range sum |
| `normalizedScore` | Score space from the inner-product-space section | Normed real vector space, with the same normalized range sum |
| `ConcaveLikelihoodLocal.pointwise` | Linear correction `⟪U(score), h⟫` | `⟪normalizedScore sample score n ω, h⟫` |
| `RegularConcaveLikelihood` | Flat `concave`, `posDef`, `measurable_score`, `square_integrable`, `centered`, `variance`, and `pointwise` fields | Extends `ScoreMoments ν score J` with `concave` and `pointwise`. The five former moment fields are inherited. The generated constructor takes the moment record followed by the two route fields. |
| `RegularConcaveLikelihood.mle_limit` | `hmax : Tendsto (fun n ↦ P {ω \| ¬ (m.estimate n ω ∈ parameter.domain ∧ IsMaxOn (sampleLogLikelihood sample logDensity n ω) parameter.domain (m.estimate n ω))}) atTop (𝓝 0)` | `hmax : MaximizesInProbability sample logDensity parameter.domain m`, which unfolds to the old hypothesis |
| `IIDSample.uniform_strong_law` | Mean term `(n : ℝ)⁻¹ • ∑ i ∈ Finset.range n, f (sample.obs i ω) t` | `empiricalMean sample (fun x ↦ f x t) n ω` |
| `LocalLikelihood.mle_limit` | `IsMaxOn (S(ℓ))` and `J.symm (U(fun x ↦ g x p.truth))` in the score limit hypothesis and conclusion | `IsMaxOn (sampleLogLikelihood sample ℓ n ω)` and `J.symm (normalizedScore sample (fun x ↦ g x p.truth) n ω)` |
| `LocalLikelihood.efficient` | `IsMaxOn (S(ℓ))` and `operator J⁻¹ (U(fun x ↦ g x p.truth))` in the conclusion | `IsMaxOn (sampleLogLikelihood sample ℓ n ω)` and `operator J⁻¹ (normalizedScore sample (fun x ↦ g x p.truth) n ω)` |
| `CauchyLocation.exists_measurable_argmax` | `IsMaxOn (fun θ ↦ ∑ i, logDensity σ (x i) θ)` | `IsMaxOn (finLogLikelihood (logDensity σ) x)` |
| `CauchyLocation.consistent`, `CauchyLocation.exists_measurable_mle`, `CauchyLocation.mle_limit` | `IsMaxOn (S(logDensity σ))` | `IsMaxOn (sampleLogLikelihood sample (logDensity σ) n ω)` |
| `CauchyLocation.mle_limit` | Linear term `(2 * (σ : ℝ) ^ 2) * ((Real.sqrt (n : ℝ))⁻¹ * ∑ i ∈ Finset.range n, score σ (sample.obs i ω) μ)` | `(2 * (σ : ℝ) ^ 2) * normalizedScore sample (fun x ↦ score σ x μ) n ω` |

The statements of `Gamma.exists_efficient_mle`, `Gamma.mle_limit`,
`InvGauss.exists_efficient_mle`, and `InvGauss.mle_limit` already used the
canonical likelihood and score and are textually unchanged.
`CauchyLocation.mle_limit` retains its original consistency, linearization,
and real Gaussian conclusions. In particular, the original membership
hypothesis in the inverse-Gaussian theorem is retained.

## Lean verification

All 21 source checks passed. Each ran from `dev/lean/` through
`/tmp/umvl-cpu/run`, with `nice -n 10` and `LEAN_NUM_THREADS=1`, using
`lake env lean` and `/usr/bin/time -f '%e s %M KB'`. Checks ran in
sequence. The slowest and highest-memory module was `Families/InvGauss`
at 12.23 s and 1,872,348 KB. The next slowest were
`Families/CauchyLocation` at 8.01 s, `Local/Likelihood` at 7.81 s,
and `Families/Gamma` at 5.02 s.

| Module | Elapsed (s) | Peak RSS (KB) |
| --- | ---: | ---: |
| `Asymptotics/Basic/Argmax.lean` | 1.71 | 1,655,584 |
| `Asymptotics/Basic/Empirical.lean` | 1.85 | 1,653,712 |
| `Asymptotics/Basic/Gaussian.lean` | 3.93 | 1,701,536 |
| `Asymptotics/Basic/Limit.lean` | 2.29 | 1,677,036 |
| `Asymptotics/Basic/Model.lean` | 2.06 | 1,654,424 |
| `Asymptotics/Convex/Argmin.lean` | 2.65 | 1,689,472 |
| `Asymptotics/Convex/Expansion.lean` | 2.32 | 1,668,828 |
| `Asymptotics/Convex/Gaussian.lean` | 3.12 | 1,693,496 |
| `Asymptotics/Convex/Likelihood.lean` | 3.61 | 1,681,072 |
| `Asymptotics/Convex/Quadratic.lean` | 2.69 | 1,689,604 |
| `Asymptotics/Convex/Uniform.lean` | 2.29 | 1,513,992 |
| `Asymptotics/Families/CauchyLocation.lean` | 8.01 | 1,806,240 |
| `Asymptotics/Families/Gamma.lean` | 5.02 | 1,772,248 |
| `Asymptotics/Families/InvGauss.lean` | 12.23 | 1,872,348 |
| `Asymptotics/Local/Gaussian.lean` | 2.88 | 1,688,020 |
| `Asymptotics/Local/Likelihood.lean` | 7.81 | 1,738,328 |
| `Asymptotics/Local/Uniform.lean` | 2.21 | 1,655,636 |
| `Asymptotics/Reparam/Concave.lean` | 2.21 | 1,674,160 |
| `Asymptotics/Reparam/Delta.lean` | 4.26 | 1,739,040 |
| `Asymptotics/Wald/Consistency.lean` | 3.83 | 1,685,240 |
| `Asymptotics.lean` | 1.82 | 1,639,096 |

A separate Lean check applied the Cauchy limit theorem at its exact old
type and resolved the old `Reparam.consistent_of_rootN_limit` name.
For all five final family theorems, `#print axioms` listed only
`propext`, `Classical.choice`, and `Quot.sound`. This separate
aggregate-import audit took 7.64 s and peaked at 3,870,920 KB.

The build that rebuilt the changed Asymptotics modules took 63.98 s.
The final prescribed `lake build Asymptotics` succeeded in 3.10 s
with a measured peak of 886,900 KB on the current artifacts. Lake reported
`Build completed successfully (7884 jobs).` Mathlib stayed cached.
