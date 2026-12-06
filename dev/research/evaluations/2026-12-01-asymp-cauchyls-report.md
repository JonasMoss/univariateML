# Block Wald consistency and the joint Cauchy MLE

TASK-616, branch `codex/asymp-cauchyls`.

## Block Wald consistency

Each point of the compactification away from the truth has a neighbourhood with an integrable upper envelope for the block log likelihood. The upper bound holds uniformly over the parameters in the neighbourhood on one full-measure set of tuples. Its expectation must be below the expected log likelihood of a block at the truth. For an integrable single-observation log likelihood, this threshold is $k$ times its expectation under the IID product law.

For each residue $r = n \bmod k$, write $n = k + r + mk$. After the first $k+r$ observations, the $m$ blocks are disjoint and their envelope averages satisfy the strong law. On the fixed prefix of length $k+r$, use all cyclic translates of one block. Every translate has distinct indices and hence the IID product law. Each observation occurs exactly $k$ times, so dividing the sum of the translated envelope bounds by $k$ bounds the whole prefix uniformly over the neighbourhood. The prefix contributes a finite random constant for each residue while the expected loss accumulates linearly in $m$. A finite compact cover gives eventual separation outside every neighbourhood of the truth. Maximization with probability tending to one then gives consistency for the full sequence of sample sizes.

## Cauchy location and scale

Write $q_{\mu,\sigma}(x)=((x-\mu)^2+\sigma^2)/\sigma$. For $\sigma>0$ the product of two such denominators is

$$
q_{\mu,\sigma}(x)q_{\mu,\sigma}(y)
=(x-y)^2+\left(\frac{\sigma^2+(x-\mu)(y-\mu)}{\sigma}\right)^2.
$$

Consequently the pair log likelihood is bounded above almost surely by $-2\log\pi+2\max(0,-\log|x-y|)$. The logarithmic spike is integrable under the product law because the Cauchy density is bounded and the logarithm is locally integrable at zero. The Cauchy law gives null singletons, so pair ties and observations hitting a specified boundary location each have probability zero.

The compactification uses the product of two extended real lines. For infinite location, $q_{\mu,\sigma}(x)\ge |x-\mu|$. For infinite positive scale, $q_{\mu,\sigma}(x)\ge\sigma$. At finite location and nonpositive scale, almost every pair stays a positive distance from that boundary location, so $q$ grows at least as a fixed positive multiple of $1/\sigma$ near the collapse. These estimates give a pair log likelihood tending to $-\infty$ at each boundary point, for almost every pair at that point. At interior alternatives, the expected log likelihood is strictly smaller by the inequality $\log t\le t-1$ and identifiability. Shrinking neighbourhoods, flooring their suprema at an integrable function, and applying dominated convergence gives the required strict mean gap at both interior and boundary points.

The derivative proof uses ordinary Euclidean coordinates $(\mu,\sigma)$. The score has norm $1/\sigma$. The Hessian has a deterministic bound on the closed ball with radius half the true scale. The location-score mean and variance and the location-curvature mean come from `CauchyLocation`. The squared score norm and Hessian trace give the remaining diagonal second moments. Reflection about $\mu$ gives the off-diagonal zeros. The scale score mean uses $S_\sigma=1/\sigma-\sigma(S_\mu^2-H_{\mu\mu})$. The score covariance and negative expected Hessian both equal $(2\sigma^2)^{-1}I_2$. The local Gaussian route gives consistency and a centered root-sample-size limit with covariance $2\sigma^2 I_2$ at every interior truth.

## Existence and measurable selection

The atlas theorem gives an attained, unique joint maximum under the strict half-mass condition. Injective data with at least three observations satisfy that condition. On these data the measurable supremum makes the graph of the maximizer Borel. The graph projection to the data space is injective, so its inverse yields a measurable selector, with an arbitrary extension elsewhere. IID Cauchy observations are pairwise distinct almost surely. The estimator sequence therefore maximizes almost surely at every size starting from three.

## Integration

The block proof reuses the measurable supremum and eventual-event lemmas from the existing Wald and empirical modules. It supplies a separate finite-cover argument because the existing Wald condition uses pointwise single-observation bounds and has no remainder term. The Cauchy proof uses `LocalLikelihood.efficient` with consistency supplied by the block theorem.

The coordinator can add `Asymptotics.Wald.Blocks`, `Asymptotics.Wald.BlocksEnvelope`, and `Asymptotics.Families.CauchyLocScale` to the aggregate imports. The new modules require no changes to shared definitions. A future refactor could share the finite-cover argument or the lift of measurable selectors defined on full-measure data sets.

## Public interface

### `Wald/Blocks.lean`

```lean
theorem IIDSample.tupleLaw (sample : IIDSample P ν) {k : ℕ}
    {index : Fin k → ℕ} (hi : Function.Injective index) :
    HasLaw (fun ω j ↦ sample.obs (index j) ω) (Measure.pi fun _ : Fin k ↦ ν) P

theorem IIDSample.blockMean_tendsto_ae (sample : IIDSample P ν) {k : ℕ}
    (r : ℕ) {g : (Fin k → X) → ℝ} (hg : Measurable g)
    (hi : Integrable g (Measure.pi fun _ : Fin k ↦ ν)) :
    ∀ᵐ ω ∂P, Tendsto
      (fun m : ℕ ↦ (m : ℝ)⁻¹ * ∑ i ∈ Finset.range m, g (blockObs sample k r i ω))
      atTop (𝓝 (∫ x, g x ∂(Measure.pi fun _ : Fin k ↦ ν)))

structure BlockWaldCondition {Θ K : Type*} [TopologicalSpace K]
    (ν : Measure X) (k : ℕ) (embed : Θ → K) (domain : Set Θ) (truth : Θ)
    (ℓ : X → Θ → ℝ) : Prop where
  measurable : ∀ θ ∈ domain, Measurable (fun x ↦ ℓ x θ)
  integrable_truth : Integrable (fun x ↦ finLogLikelihood ℓ x truth)
    (Measure.pi fun _ : Fin k ↦ ν)
  separates : ∀ z ≠ embed truth, ∃ (U : Set K) (g : (Fin k → X) → ℝ),
    IsOpen U ∧ z ∈ U ∧ Measurable g ∧ Integrable g (Measure.pi fun _ : Fin k ↦ ν) ∧
    (∀ᵐ x ∂(Measure.pi fun _ : Fin k ↦ ν),
      ∀ θ ∈ domain ∩ embed ⁻¹' U, finLogLikelihood ℓ x θ ≤ g x) ∧
    (∫ x, g x ∂(Measure.pi fun _ : Fin k ↦ ν)) <
      ∫ x, finLogLikelihood ℓ x truth ∂(Measure.pi fun _ : Fin k ↦ ν)

theorem BlockWaldCondition.consistent {Θ K : Type*}
    [NormedAddCommGroup Θ] [NormedSpace ℝ Θ] [MeasurableSpace Θ] [BorelSpace Θ]
    [SecondCountableTopology Θ] [TopologicalSpace K] [CompactSpace K]
    {k : ℕ} (hk : 0 < k) {embed : Θ → K} {domain : Set Θ} {truth : Θ}
    {ℓ : X → Θ → ℝ} (H : BlockWaldCondition ν k embed domain truth ℓ)
    (hopen : ∀ ε > (0 : ℝ), ∃ V : Set K, IsOpen V ∧ embed truth ∈ V ∧
      domain ∩ embed ⁻¹' V ⊆ Metric.ball truth ε)
    (htruth : truth ∈ domain) (hc : ∀ x, ContinuousOn (ℓ x) domain)
    (sample : IIDSample P ν) (m : EstimatorSequence Ω Θ)
    (hmax : MaximizesInProbability sample ℓ domain m) : Consistent P m.estimate truth
```

### `Wald/BlocksEnvelope.lean`

```lean
theorem exists_integrable_neighborhood_envelope
    {X Θ K : Type*} [MeasurableSpace X] [TopologicalSpace Θ]
    [SecondCountableTopology Θ] [TopologicalSpace K] [FirstCountableTopology K]
    {ν : Measure X} {z : K} {domain : Set Θ} {embed : Θ → K} {L : X → Θ → ℝ}
    {floor upper : X → ℝ} {target : ℝ}
    (hm : ∀ θ ∈ domain, Measurable (fun x ↦ L x θ))
    (hc : ∀ x, ContinuousOn (L x) domain)
    (hf : Measurable floor) (hfi : Integrable floor ν) (hui : Integrable upper ν)
    (hbound : ∀ᵐ x ∂ν, ∀ θ ∈ domain, L x θ ≤ upper x)
    (hlimit : ∀ᵐ x ∂ν, ∀ ε > (0 : ℝ), ∃ W ∈ 𝓝 z,
      ∀ θ ∈ domain ∩ embed ⁻¹' W, L x θ ≤ floor x + ε)
    (hgap : (∫ x, floor x ∂ν) < target) :
    ∃ (U : Set K) (g : X → ℝ), IsOpen U ∧ z ∈ U ∧ Measurable g ∧ Integrable g ν ∧
      (∀ᵐ x ∂ν, ∀ θ ∈ domain ∩ embed ⁻¹' U, L x θ ≤ g x) ∧
      (∫ x, g x ∂ν) < target
```

### `Families/CauchyLocScale.lean`

```lean
theorem logDensity_eq_log_pdf (hp : p ∈ domain) (x : ℝ) :
    logDensity x p = Real.log (cauchyPDFReal (p 0) (Real.toNNReal (p 1)) x)

theorem pairLogLikelihood_le (hp : p ∈ domain) {a b : ℝ} (hab : a ≠ b) :
    logDensity a p + logDensity b p ≤ -2 * Real.log Real.pi - Real.log ((a - b)^2)

theorem integral_logDensity_lt (hp : p ∈ domain) {w : Parameter} (hw : w ∈ domain)
    (hne : w ≠ p) :
    (∫ x, logDensity x w ∂law p) < ∫ x, logDensity x p ∂law p

theorem hasFDerivAt_logDensity (hp : p ∈ domain) (x : ℝ) :
    HasFDerivAt (logDensity x) (innerSL ℝ (score x p)) p

theorem hasFDerivAt_score (hp : p ∈ domain) (x : ℝ) :
    HasFDerivAt (score x) (hessian x p) p

theorem blockWald (hp : p ∈ domain) :
    BlockWaldCondition (law p) 2 compactify domain p logDensity

theorem consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (hp : p ∈ domain) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p

theorem mean_hessian (hp : p ∈ domain) :
    (∫ x, hessian x p ∂law p) = -op (information p)

theorem score_variance (hp : p ∈ domain) (v : Parameter) :
    Var[fun x ↦ ⟪score x p, v⟫_ℝ; law p] = ⟪op (information p) v, v⟫_ℝ

theorem information_inv (hp : p ∈ domain) :
    (information p)⁻¹ = Matrix.diagonal (fun _ ↦ 2 * (p 1)^2)

theorem jointMLE {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (hx : ∀ a, 2 * UnivariateML.Cauchy.multiplicity x a < n) :
    ∃! p : Parameter, p ∈ domain ∧ IsMaxOn (finLogLikelihood logDensity x) domain p

theorem exists_measurable_argmax {n : ℕ} (hn : 3 ≤ n) :
    ∃ m : (Fin n → ℝ) → Parameter, Measurable m ∧
      ∀ x, Function.Injective x →
        m x ∈ domain ∧ IsMaxOn (finLogLikelihood logDensity x) domain (m x)

theorem exists_measurable_mle {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (hp : p ∈ domain) (sample : IIDSample P (law p)) :
    ∃ m : EstimatorSequence Ω Parameter, ∀ n ≥ 3, ∀ᵐ ω ∂P,
      m.estimate n ω ∈ domain ∧
        IsMaxOn (sampleLogLikelihood sample logDensity n ω) domain (m.estimate n ω)

theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (hp : p ∈ domain) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

## Final validation

All commands ran from `dev/lean`. Each command held its own
`/tmp/umvl-cpu/run4` reservation and completed before the next command
started. Within the reservation the command used
`nice -n 10 env LEAN_NUM_THREADS=1 /usr/bin/time -f '%e s %M KB'`.
The timings exclude the wait for the CPU reservation.

| Lake command | Wall time | Peak RSS |
| --- | ---: | ---: |
| `lake env lean Asymptotics/Wald/Blocks.lean` | 2.45 s | 1,712,748 KB |
| `lake env lean Asymptotics/Wald/BlocksEnvelope.lean` | 2.05 s | 1,675,044 KB |
| `lake build Asymptotics.Wald.Blocks` | 4.67 s | 1,539,416 KB |
| `lake env lean Asymptotics/Families/CauchyLocScale.lean` | 13.91 s | 2,029,336 KB |
| `lake build Asymptotics` | 17.65 s | 1,727,928 KB |
| `lake env lean /tmp/cauchyls-audit.lean` | 2.10 s | 3,879,632 KB |

The slowest standalone module was `CauchyLocScale.lean` at 13.91 s and
2,029,336 KB. The axiom audit reached 3,879,632 KB. The aggregate build
completed successfully (7896 jobs) with
the three new modules temporarily imported. The aggregate source was restored
and `git diff --exit-code -- dev/lean/Asymptotics.lean` passed.

The external Lean check instantiates the information and the Gaussian limit at
standard Cauchy. Its axiom audit covers the block consistency theorem, envelope
construction, Cauchy Wald condition, Fisher identities, finite-sample and
measurable existence, and the final limit. The reported dependencies are
`propext`, `Classical.choice`, and `Quot.sound`. The proof sources contain
no placeholders. The requested mathematics and validation are complete.

### Reproduce the external Lean check

Save this source as /tmp/cauchyls-audit.lean and run the audit command above.

```lean
import Asymptotics.Families.CauchyLocScale

open Asymptotics Asymptotics.CauchyLocScale
open Set Filter MeasureTheory ProbabilityTheory

#print axioms BlockWaldCondition.consistent
#print axioms exists_integrable_neighborhood_envelope
#print axioms CauchyLocScale.blockWald
#print axioms CauchyLocScale.mean_hessian
#print axioms CauchyLocScale.score_variance
#print axioms CauchyLocScale.information_inv
#print axioms CauchyLocScale.jointMLE
#print axioms CauchyLocScale.exists_measurable_mle
#print axioms CauchyLocScale.mle_limit

private noncomputable def standard : Parameter := WithLp.toLp 2 ![0, 1]

example : (information standard)⁻¹ = Matrix.diagonal (fun _ ↦ (2 : ℝ)) := by
  have hp : standard ∈ domain := by norm_num [domain, standard]
  rw [information_inv hp]
  simp [standard]

example {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P (law standard)) (m : EstimatorSequence Ω Parameter)
    (h : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate standard ∧ AsymptoticallyNormal P m.estimate standard
      (Matrix.diagonal (fun _ ↦ (2 : ℝ))) := by
  have hp : standard ∈ domain := by norm_num [domain, standard]
  obtain ⟨hc, _, hn⟩ := mle_limit hp sample m h
  refine ⟨hc, ?_⟩
  convert hn using 1
  rw [information_inv hp]
  simp [standard]
```
