module

public import Asymptotics.Families.FKMLBothData
public import Asymptotics.Families.FKMLBothTrial
import all Asymptotics.Families.FKMLBothClose
import all Asymptotics.Families.FKMLShiftCompare
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Comparing both FKML shapes with the fast-shape reference

## Deviations
Issue #114. The uniform bound is an explicit input. Location and
scale stay at truth. Only the reference shift and the projected slow
score must lie in bounded windows.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {q : Chart} {a b : Option ℝ} {Q B : ℕ → Ω → Chart}

/-- The reference shape error is bounded by the reference shift. Its
quadratic cost therefore vanishes when the fast shape exceeds one half. -/
theorem both_compare (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hd : side d a b = none) (hs : side d b a = some (orient d q).2.2)
    (hf : HeldFit s hq q.1.1 (some q.1.2) none none Q)
    (hfB : HeldFit s hq q.1.1 (some q.1.2) a b B)
    (h : BoundBoth (fromSide s d) (orient d q)) :
    CompareBoth s d q Q B := by
  obtain ⟨c, hc, hbound⟩ := h
  refine ⟨c, hc, ?_⟩
  intro R hR ε hε
  let η := min ε (ε / 2 / R ^ 2)
  have hη : 0 < η := by unfold η; positivity
  have h₁ : η ≤ ε := min_le_left _ _
  have h₂ : η * R ^ 2 ≤ ε / 2 :=
    (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
  obtain ⟨δ, hδ, K, hK, hcost⟩ := hbound (2 * R) (by positivity) η hη
  have hk : q ∈ holds (some q.1.1) (some q.1.2) none none := by simp [holds, allowed]
  let z := orient d q
  filter_upwards [hf, both_stationary s d hq ht hr hd hs hfB, Strong.held_mle hq (observed s hq),
    hcost, both_trial_data s d hq ht hr hd hs hf hfB hR]
    with w hfit hbase hstrong hcw hw
  have hconv := (hstrong _ _ _ _ hk).2 (fun n ↦ Q n w) hfit
  have hm : Tendsto (fun n ↦ |(orient d (Q n w)).2.1 - z.2.1|) atTop (𝓝 0) := by
    have h₀ : Continuous (fun v : Chart ↦ (orient d v).2.1) := by
      cases d <;> simp only [orient, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
    simpa [z, Function.comp_def] using
      (((h₀.tendsto q).comp hconv).sub_const (orient d q).2.1).abs
  have hx : Tendsto (fun n ↦ |(orient d (Q n w)).2.2 - z.2.2|) atTop (𝓝 0) := by
    have h₀ : Continuous (fun v : Chart ↦ (orient d v).2.2) := by
      cases d <;> simp only [orient, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
    simpa [z, Function.comp_def] using
      (((h₀.tendsto q).comp hconv).sub_const (orient d q).2.2).abs
  filter_upwards [hbase, hcw, hw, hm.eventually (ge_mem_nhds hδ),
    hx.eventually (ge_mem_nhds hδ), rates (R := R) ht.1 hK hε hδ, eventually_gt_atTop 0]
    with n hb hn hn' hm' hx' hrate hn0 hB hY
  have hg := hn' hB hY
  unfold scaledShift at hB
  have hb₀ := reference_shape_bound hb.1 hb.2.1 hB
  let b₀ := (orient d (B n w)).2.1 - z.2.1
  have ht0 : 0 < z.2.1 := by unfold z; linarith [ht.1]
  have hshift : |(n : ℝ) ^ z.2.1 * -(z.2.1 * b₀)| ≤ R := by
    rw [mul_neg, abs_neg, mul_left_comm, abs_mul, abs_of_pos ht0]
    exact (mul_le_of_le_one_left (abs_nonneg _) ht.2.le).trans hb₀
  obtain ⟨hbr, hbδ, hyδ, hbk⟩ := hrate _ _ hshift hY
  have hsqrt := sqrt_pos.mpr (Nat.cast_pos.mpr hn0 : (0 : ℝ) < n)
  have heq := mul_div_cancel₀ (targetLS s d q n w) hsqrt.ne'
  have hfit' := hn _ _ _ _ hm' hbδ hx' hyδ hbr (by rw [heq]; linarith only [hR, hY]) hg
  rw [heq] at hfit'
  exact hfit'.trans (charge_cost hn0 hη h₁ h₂ hbk hY)

end Asymptotics.FKMLMixed
