module

public import Asymptotics.Basic.PathwiseTransfer
public import Asymptotics.Basic.MovingCoupling
public import Asymptotics.Face.BoundProbability
import Mathlib.Tactic

/-!
# A pathwise distributional limit under countably many high-probability conditions

For each subsequence, first choose a diagonal along which progressively
more conditions hold with high probability. A further subsequence then
satisfies every fixed condition eventually almost surely. This reduces
the transfer to a deterministic stability statement along convergent
subsequences of the comparison statistic.

## Deviations

The comparison space must have compact closed balls. The conditions
need not be measurable, since failure probabilities are outer measures.
-/

set_option linter.style.header false

public section

open MeasureTheory ProbabilityTheory Set Filter Topology
open scoped ENNReal

namespace Asymptotics.Face

variable {Ω Ξ E W : Type*} [MeasurableSpace Ω] [MeasurableSpace Ξ]
  {P : Measure Ω} {Q : Measure Ξ} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
  [NormedAddCommGroup E] [ProperSpace E] [MeasurableSpace E] [BorelSpace E]
  [NormedAddCommGroup W] [MeasurableSpace W] [BorelSpace W] [SecondCountableTopology W]

omit [IsProbabilityMeasure P] in
/-- Every divergent sequence of indices admits a further choice of
indices satisfying each fixed condition eventually almost surely. -/
theorem diagonal_highProbability {D : ℕ → ℕ × Ω → Prop}
    (hd : ∀ k, ∀ᶠ i in highProbability P, D k i)
    {u : ℕ → ℕ} (hu : Tendsto u atTop atTop) :
    ∃ v : ℕ → ℕ, Tendsto v atTop atTop ∧
      ∀ᵐ ω ∂P, ∀ k, ∀ᶠ j in atTop, D k (u (v j), ω) := by
  let B (j n : ℕ) (ω : Ω) := ∀ k ∈ Iic j, D k (u n, ω)
  let δ (j : ℕ) := ENNReal.ofReal (1 / ((j:ℝ) + 1))
  have hδ : Tendsto δ atTop (𝓝 0) := by
    simpa only [ENNReal.ofReal_zero] using
      (ENNReal.tendsto_ofReal (tendsto_one_div_add_atTop_nhds_zero_nat (𝕜:=ℝ)))
  have hc (j : ℕ) : ∃ n ≥ j, P {ω | ¬ B j n ω} < δ j := by
    have hf := (eventually_all_finite (finite_Iic j) (l:=highProbability P) (p:=D)).mpr
      (fun k _ ↦ hd k)
    have h : Tendsto (fun n ↦ P {ω | ¬ B j n ω}) atTop (𝓝 0) :=
      (highProbability_iff.mp hf).comp hu
    have hpos : 0 < δ j := ENNReal.ofReal_pos.mpr (by positivity)
    exact ((eventually_ge_atTop j).and (h.eventually (gt_mem_nhds hpos))).exists
  choose f hf hb using hc
  have hf' := tendsto_atTop_mono hf tendsto_id
  have hlim : Tendsto (fun j ↦ P {ω | ¬ B j (f j) ω}) atTop (𝓝 0) :=
    tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hδ
      (fun _ ↦ bot_le) (fun j ↦ (hb j).le)
  obtain ⟨g, hg, he⟩ := MovingCoupling.eventual_subsequence (D:=fun j ↦ B j (f j)) hlim
  refine ⟨f ∘ g, hf'.comp hg.tendsto_atTop, ?_⟩
  filter_upwards [he] with ω hω k
  filter_upwards [hω, hg.tendsto_atTop.eventually (eventually_ge_atTop k)] with j hj hkj
  exact hj k hkj

/-- Transfer a weak limit using pathwise stability subject to countably
many conditions, each having vanishing outer failure probability. -/
theorem path_limit {X : ℕ → Ω → E} {Y : Ξ → E} {A : ℕ → Ω → W} {g : E → W}
    (ht : TendstoInDistribution X atTop Y (fun _ ↦ P) Q) (hg : Continuous g)
    (hm : ∀ n, Measurable (X n)) (ha : ∀ n, Measurable (A n))
    {D : ℕ → ℕ × Ω → Prop} (hd : ∀ k, ∀ᶠ i in highProbability P, D k i)
    (h : ∀ᵐ ω ∂P, ∀ N : ℕ → ℕ, Tendsto N atTop atTop →
      (∀ k, ∀ᶠ j in atTop, D k (N j, ω)) → ∀ x,
      Tendsto (fun j ↦ X (N j) ω) atTop (𝓝 x) →
      Tendsto (fun j ↦ A (N j) ω) atTop (𝓝 (g x))) :
    TendstoInDistribution A atTop (g ∘ Y) (fun _ ↦ P) Q := by
  refine ⟨fun n ↦ (ha n).aemeasurable, (ht.continuous_comp hg).aemeasurable_limit,
    tendsto_of_subseq_tendsto ?_⟩
  intro u hu
  obtain ⟨v, hv, he⟩ := diagonal_highProbability hd hu
  have hN := hu.comp hv
  have ht' : TendstoInDistribution (X ∘ u ∘ v) atTop Y (fun _ ↦ P) Q :=
    ⟨fun n ↦ ht.forall_aemeasurable _, ht.aemeasurable_limit, ht.tendsto.comp hN⟩
  refine ⟨v, (limit_of_pathwise_subsequences hg ht' (fun n ↦ hm (u (v n)))
    (fun n ↦ ha (u (v n))) ?_).tendsto⟩
  filter_upwards [he,h] with ω hω hs l hl
  exact hs (u ∘ v ∘ l) (hN.comp hl.tendsto_atTop)
    (fun k ↦ hl.tendsto_atTop.eventually (hω k))

end Asymptotics.Face
