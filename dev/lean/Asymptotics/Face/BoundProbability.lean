module

public import Asymptotics.Basic.Limit

set_option linter.style.header false

/-!
# Combining events of probability tending to one

On pairs of sample sizes and outcomes, the high-probability filter
allows finite intersections of events with vanishing failure probability.
A relative error bound on these events gives an absolute approximation
in probability whenever the reference sequence is bounded in probability.

## Deviations

The failure sets need not be measurable. We use their outer measure
throughout. This filter expresses convergence in probability and gives
no assertion of eventual success along almost every sample path.
-/

@[expose] public section

open Set Filter Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics.Face

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

/-- The outer measure of failure tends to zero as sample size increases. -/
noncomputable def highProbability (P : Measure Ω) : Filter (ℕ × Ω) where
  sets := {S | Tendsto (fun n ↦ P {ω | (n, ω) ∉ S}) atTop (𝓝 0)}
  univ_sets := by simp
  sets_of_superset := by
    intro S T hS hST
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hS
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono fun ω hω hs ↦ hω (hST hs)
  inter_sets := by
    intro S T hS hT
    change Tendsto (fun n ↦ P {ω | (n, ω) ∉ S}) atTop (𝓝 0) at hS
    change Tendsto (fun n ↦ P {ω | (n, ω) ∉ T}) atTop (𝓝 0) at hT
    have h := hS.add hT
    rw [zero_add] at h
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ le_trans (measure_mono ?_) (measure_union_le _ _)
    intro ω hω
    exact not_and_or.mp hω

theorem highProbability_iff {Q : ℕ × Ω → Prop} :
    (∀ᶠ nw in highProbability P, Q nw) ↔
      Tendsto (fun n ↦ P {ω | ¬ Q (n, ω)}) atTop (𝓝 0) := Iff.rfl

theorem highProbability_atTop {p : ℕ → Prop} (P : Measure Ω) (h : ∀ᶠ n in atTop, p n) :
    ∀ᶠ nw in highProbability P, p nw.1 := by
  rw [highProbability_iff]
  apply tendsto_const_nhds.congr'
  filter_upwards [h] with n hn
  simp [hn]

theorem relative_tendsto {E : Type*} [NormedAddCommGroup E] {x b : ℕ → Ω → E}
    (hb : BoundedInProbability P b)
    (h : ∀ δ > (0 : ℝ), Tendsto (fun n ↦ P {ω | ¬ ‖x n ω - b n ω‖ ≤ δ * ‖b n ω‖})
      atTop (𝓝 0)) :
    TendstoInMeasure P (fun n ω ↦ x n ω - b n ω) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun _ hq ↦ Eventually.of_forall fun _ ↦ hq.trans_le bot_le, ?_⟩
  intro η hη
  have hη' : 0 < η / 2 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
  obtain ⟨R, hR, ht⟩ := hb _ hη'
  let δ := ε / (R + 1)
  have hδ : 0 < δ := by unfold δ; positivity
  filter_upwards [ht, (h δ hδ).eventually (Iio_mem_nhds hη')] with n hn he
  refine lt_of_le_of_lt (le_trans (measure_mono ?_) (measure_union_le _ _))
    ((ENNReal.add_lt_add hn he).trans_le (ENNReal.add_halves η).le)
  intro ω hw
  by_contra hm
  simp only [mem_union, mem_ofPred_eq, not_or, not_lt, not_not] at hm
  have hd : δ * (R + 1) = ε := div_mul_cancel₀ _ (by positivity)
  have hf := hm.2.trans_lt (mul_lt_mul_of_pos_left (hm.1.trans_lt (lt_add_one _)) hδ)
  rw [hd] at hf
  exact hf.not_ge (by simpa using hw)

end Asymptotics.Face

end
