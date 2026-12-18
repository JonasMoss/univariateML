module

public import Asymptotics.Families.TukeyAliasComparisons
public import Asymptotics.Families.TukeyAliasTransfer
import all Asymptotics.Families.TukeyLambdaHeld
import all Asymptotics.Families.TukeyAliasScore
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact uniform selection simultaneously at all global Tukey fits

## Deviations

The global fit is over the principal branch with shape and scale free.
No selection among the maximizers is needed to identify the branch.
Agreement on the branch does not imply uniqueness of the whole fit.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular.Alias
open Threshold TukeyUniformShapeScore

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {μ σ l : ℝ} {k : ℕ}

theorem Comparison.sign {n : ℕ} {s z a d δ : ℝ} (hn : 0 < n)
    (hc : Comparison z a (localShape n s) d)
    (hi : a < information) (ha : a < δ) (he : a < δ ^ 2 / information)
    (hz : δ < |z|) (hd : 0 < δ) : s = 1 ↔ z ≤ 0 := by
  rcases lt_or_gt_of_ne (abs_pos.mp (hd.trans hz)).symm with h|h
  · rw [abs_of_pos h] at hz
    have hu : a < height z := by
      rw [height, max_eq_left h.le]
      exact he.trans (div_lt_div_of_pos_right (by nlinarith) info_pos)
    exact iff_of_false (fun hs ↦ by simpa [localShape, hs] using hc.nonzero hu) h.not_ge
  rw [abs_of_neg h] at hz
  have hv := hc.zero hi (by linarith)
  have hp : 0 < √(n:ℝ) := by positivity
  exact iff_of_true (sub_eq_zero.mp ((mul_eq_zero.mp hv).resolve_left hp.ne')).symm h.le

variable (hσ : 0 < σ) (hl : l = 1 ∨ l = 2) (X : IIDSample P (boundedQuantileLaw μ σ l))
    (e : Fin k ↪ Fin 3) (he : 1 ∈ range e) (he' : 2 ∈ range e)

include he he' in
/-- With high probability there is a global fit, and every global fit
chooses the uniform branch precisely when the inward score is nonpositive. -/
theorem all_decide :
    let U := unitSample hσ hl X
    let W := fun n ω ↦ wins e μ (σ / l) (fun i ↦ X.obs i ω) n
    Tendsto (fun n ↦ P {ω | ¬ ((∃ q, W n ω q) ∧
      ∀ q, W n ω q → (q 2 = 1 ↔ normalizedScore U score n ω ≤ 0))}) atTop (𝓝 0) := by
  intro U W
  obtain ⟨a, ha, hc⟩ := comparisons hσ hl X e he he'
  refine tendsto_order.mpr ⟨fun η hη ↦ (not_lt_of_ge bot_le hη).elim, ?_⟩
  intro η hη
  have hp : 0 < η/2 := ENNReal.div_pos hη.ne' (by norm_num)
  obtain ⟨δ, hd, ht⟩ := Face.ExactSelection.small_strip (clt U) (measure_singleton _) hp
  filter_upwards [ht, hc.eventually (gt_mem_nhds hp), eventually_gt_atTop 0,
    ha.eventually (gt_mem_nhds info_pos), ha.eventually (gt_mem_nhds hd),
    ha.eventually (gt_mem_nhds (div_pos (pow_pos hd 2) info_pos))] with n hn h hn' hi hd' he''
  refine lt_of_le_of_lt ?_ (show _ < η by
    simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hn h)
  apply le_trans _ (measure_union_le _ _)
  apply measure_mono
  intro ω hw
  by_contra hout
  obtain ⟨hz, hgood⟩ := not_or.mp hout
  obtain ⟨hex, c, r, _, _, hfit⟩ := not_not.mp hgood
  apply hw
  refine ⟨hex, fun q hq ↦ ?_⟩
  obtain ⟨L, _, hq'⟩ := hfit q hq
  exact hq'.sign hn' hi hd' he'' (lt_of_not_ge hz) hd

include hσ hl he he' in
theorem uniform_probability :
    let W := fun n ω ↦ wins e μ (σ / l) (fun i ↦ X.obs i ω) n
    Tendsto (fun n ↦ P {ω | (∃ q, W n ω q) ∧ ∀ q, W n ω q → q 2 = 1})
      atTop (𝓝 (1/2)) := by
  intro W
  apply Face.ExactSelection.gaussian_probability (Real.toNNReal_pos.mpr info_pos).ne'
    (clt (unitSample hσ hl X))
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
    (all_decide hσ hl X e he he') (fun _ ↦ bot_le) fun n ↦ ?_
  apply measure_mono
  intro ω hw hg
  obtain ⟨hex, hfit⟩ := hg
  apply hw
  exact ⟨fun h ↦ by
    obtain ⟨q,hq⟩ := hex
    exact (hfit q hq).mp (h.2 q hq), fun hz ↦ ⟨hex, fun q hq ↦ (hfit q hq).mpr hz⟩⟩

def successful (e : Fin k ↪ Fin 3) (X : IIDSample P (boundedQuantileLaw μ σ l))
    (q : ℕ → Ω → V) :=
  Tendsto (fun n ↦ P {ω | ¬ wins e μ (σ / l) (fun i ↦ X.obs i ω) n (q n ω)}) atTop (𝓝 0)

omit [IsProbabilityMeasure P] in
theorem slice_success {m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k))}
    (hm : Frechet.ExtendedMaximizes X (fun x z ↦ logE x (slice e (principal μ (σ / l)) z))
      (slice e (principal μ (σ / l)) ⁻¹' trialDomain e) m) :
    successful e X (fun n ω ↦ slice e (principal μ (σ / l)) (m.estimate n ω)) := by
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hm
    (fun _ ↦ bot_le) fun n ↦ ?_
  apply measure_mono
  intro ω hw hg
  apply hw
  refine ⟨⟨hg.1, _, rfl⟩, ?_⟩
  rintro _ ⟨hz, z, rfl⟩
  exact hg.2 hz

include hσ hl he he' in
/-- The exact decision probability for any rule returning a global maximum
with probability tending to one. -/
theorem selected_probability {q : ℕ → Ω → V} (hq : successful e X q) :
    Tendsto (fun n ↦ P {ω | q n ω 2 = 1}) atTop (𝓝 (1/2)) := by
  apply Face.ExactSelection.gaussian_probability (Real.toNNReal_pos.mpr info_pos).ne'
    (clt (unitSample hσ hl X))
  unfold successful at hq
  have ht := (all_decide hσ hl X e he he').add hq
  rw [zero_add] at ht
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds ht
    (fun _ ↦ bot_le) fun n ↦ ?_
  apply le_trans _ (measure_union_le _ _)
  apply measure_mono
  intro ω hw
  by_contra h
  obtain ⟨hg, hq'⟩ := not_or.mp h
  exact hw ((not_not.mp hg).2 _ (not_not.mp hq'))

end Asymptotics.TukeyLambdaRegular.Alias
end
end
