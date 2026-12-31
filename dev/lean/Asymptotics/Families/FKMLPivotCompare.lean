module

public import Asymptotics.Families.FKMLPivotTrial
public import Asymptotics.Families.FKMLPivotClose
import all Asymptotics.Families.FKMLShiftCompare
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Comparing the free fast shape to a reference endpoint

## Deviations
Issue #114. The slow shape is held fixed. The proof assumes a uniform
bound for the likelihood comparison on windows with relative clearance
at the reference endpoint.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {q : Chart} {Q B : ℕ → Ω → Chart}

private theorem all_clear (s : IIDSample P unitLaw) (d : Bool)
    {n : ℕ} {w : Ω} {R b : ℝ} (hR : 0 < R) (hn : 0 < n)
    (hw : ∀ i, s.obs i w ∈ Ioo (0 : ℝ) 1)
    (hc : |minLS s d q n w| ≤ R * (minLS s d q n w + (n : ℝ) ^ (orient d q).2.1 * b)) :
    let z := orient d q
    ∀ i < n, (1 + R)⁻¹ * gap z.2.1 z.2.2 ((fromSide s d).obs i w) ≤
        gap z.2.1 z.2.2 ((fromSide s d).obs i w) + b := by
  intro z i hi
  let g := gap z.2.1 z.2.2 ((fromSide s d).obs i w)
  let a := (n : ℝ) ^ z.2.1
  let M := minLS s d q n w
  have ha : 0 < a := rpow_pos_of_pos (Nat.cast_pos.mpr hn) _
  have h : M ≤ a * g := by
    apply mul_le_mul_of_nonneg_left _ ha.le
    have hle : Threshold.sampleMin (gaps s d q) n w ≤ (gaps s d q).obs i w := by
      rw [Threshold.sampleMin, dite_eq_left (Finset.nonempty_range_iff.mpr hn.ne')]
      exact Finset.inf'_le _ (Finset.mem_range.mpr hi)
    rw [gaps_obs s d hw] at hle
    unfold g z
    rw [fromSide_obs s d hw]
    exact hle
  have h' : 0 ≤ M + a * b := nonneg_of_mul_nonneg_right ((abs_nonneg _).trans hc) hR
  change (1 + R)⁻¹ * g ≤ g + b
  rw [inv_mul_le_iff₀ (by positivity)]
  apply le_of_mul_le_mul_left _ ha
  change |M| ≤ R * (M + a * b) at hc
  linarith only [h', (le_abs_self _).trans hc, mul_le_mul_of_nonneg_left h hR.le]

variable [IsProbabilityMeasure P]

/-- Consistency localizes the joint fit. The bounded endpoint error at
the reference makes its quadratic contribution negligible. -/
theorem pivot_compare (s : IIDSample P unitLaw) (d k : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hf : PivotFit s hq d k Q) (hfB : PivotBase s hq k B)
    (h : PivotBound k (fromSide s d) (orient d q)) :
    pivotCompare s d q k Q B := by
  intro R hR
  obtain ⟨c, hc, hbound⟩ := h R hR
  refine ⟨c, hc, ?_⟩
  intro ε hε
  let η := min ε (ε / 2 / R ^ 2)
  have hη : 0 < η := by unfold η; positivity
  have h₁ : η ≤ ε := min_le_left _ _
  have h₂ : η * R ^ 2 ≤ ε / 2 :=
    (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
  obtain ⟨δ, hδ, K, hK, hcost⟩ := hbound η hη
  let z := orient d q
  have ht0 : 0 < z.2.1 := by unfold z; linarith [ht.1]
  filter_upwards [sample_interior s,pivot_coordinates s d k hq ht0 hf,hcost,
    pivot_trial_data s d k hq ht hr hf hfB hR] with w hwi hconv hcw hw
  have hx : Tendsto (fun n ↦ |(orient d (Q n w)).2.1 - z.2.1|) atTop (𝓝 0) := by
    simpa [z] using (hconv.2.2.sub_const z.2.1).abs
  filter_upwards [hcw, hw, hconv.2.1.eventually (ge_mem_nhds hδ),
    hx.eventually (ge_mem_nhds hδ), rates (R := R) ht.1 hK hε hδ, eventually_gt_atTop 0]
    with n hn hn' hm' hx' hrate hn0 hB hY hclear
  have hg := hn' hB hY
  let b := shift z (orient d (B n w))
  have hshift : |(n : ℝ) ^ z.2.1 * -(z.2.1 * b)| ≤ R := by
    rw [mul_neg, abs_neg, mul_left_comm, abs_mul, abs_of_pos ht0]
    exact (mul_le_of_le_one_left (abs_nonneg _) ht.2.le).trans hB
  obtain ⟨_, hbδ, hyδ, hbk⟩ := hrate _ _ hshift hY
  have hs := sqrt_pos.mpr (Nat.cast_pos.mpr hn0 : (0 : ℝ) < n)
  have heq := mul_div_cancel₀ (pivotTarget s d q k n w) hs.ne'
  have hclear' := all_clear s d (b := b) hR hn0 hwi hclear
  have hfit' := hn _ _ _ _ hm' hbδ hx' hyδ hB (by rw [heq]; exact hY) hclear' hg
  rw [heq] at hfit'
  exact hfit'.trans (charge_cost hn0 hη h₁ h₂ hbk hY)

end Asymptotics.FKMLMixed
