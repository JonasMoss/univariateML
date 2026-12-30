module

public import Asymptotics.Families.FKMLContactPerturbed
public import Asymptotics.Families.FKMLContactClearanceSpacing
public import Asymptotics.Families.FKMLContactGapVectorSample
import all Asymptotics.Families.FKMLContactGapVectorSample
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Regular contact samples with only the minimum replaced

All nonminimal distances are kept. Their inverse sum implies an
eventual probability floor for each. Only the minimum gets the
artificial clearance used by the likelihood expansion.

## Deviations
This construction is deterministic on the separated sample event.
The fitted endpoint must lie between the comparison edge and the minimum.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLContact.Vector RealInnerProductSpace
open Clearance (Separated)
namespace RegularFace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

variable {n j : ℕ} {w : Ω} {e : ℝ}

private theorem lower_gap :
    ∀ᶠ n : ℕ in atTop, 3 * (n : ℝ) ^ (-2 : ℝ) ≤
      ((n : ℝ) * (n : ℝ) ^ (2 / 5 : ℝ))⁻¹ := by
  have hh := (tendsto_rpow_atTop (by norm_num : (0 : ℝ) < 3 / 5)).comp
    (tendsto_natCast_atTop_atTop (R := ℝ))
  filter_upwards [hh.eventually (eventually_ge_atTop 3), eventually_gt_atTop 0] with n hn hn'
  have hn₀ : 0 < (n : ℝ) := by positivity
  apply (mul_le_mul_of_nonneg_right hn (by positivity : 0 ≤ (n : ℝ) ^ (-2 : ℝ))).trans
  rw [Function.comp_apply, ← rpow_add hn₀, show (n : ℝ) * (n : ℝ) ^ (2 / 5 : ℝ) = (n : ℝ) ^ (1 + 2 / 5 : ℝ) by rw [rpow_add hn₀, rpow_one], ← rpow_neg hn₀.le]
  norm_num

private theorem gap_lower (h : Separated s n w t j)
    {i : ℕ} (hi : i < n) (hne : i ≠ j) :
    ((n : ℝ) * (n : ℝ) ^ (2 / 5 : ℝ))⁻¹ ≤
      (leftGaps s 1 t).obs i w - sampleMin (leftGaps s 1 t) n w := by
  let y := fun i ↦ (leftGaps s 1 t).obs i w
  have hi' := Finset.mem_erase.mpr ⟨hne, Finset.mem_range.mpr hi⟩
  have hp (k : ℕ) (h' : k ∈ (Finset.range n).erase j) : 0 < y k - y j :=
    sub_pos.mpr (h.2.2.1 k h').1
  have hs := (Finset.single_le_sum (f := fun k ↦ (y k - y j)⁻¹)
    (fun k h' ↦ (inv_pos.mpr (hp k h')).le) hi').trans h.2.2.2
  rw [← h.2.1]
  simpa only [one_div, inv_inv] using one_div_le_one_div_of_le (inv_pos.mpr (hp i hi')) hs

def adjusted (t : ℝ) (n : ℕ) (w : Ω) (j : ℕ) (e : ℝ) (i : ℕ) :=
  if i = j then fixedEdge s t n w else e

theorem clamped (ht : t ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ j, Separated s n w t j →
    0 ≤ fixedEdge s t n w → ∀ e ∈ Icc (fixedEdge s t n w) (sampleMin (leftGaps s 1 t) n w),
    ∃ u : ℕ → ℝ, Regular.Perturbed (fun i ↦ s.obs i w) u t (sampleMin (leftGaps s 1 t) n w) n ∧
      (∀ i < n, (n : ℝ) ^ (-2 : ℝ) ≤ u i) ∧
      ∀ i < n, gap 1 t (u i) = (leftGaps s 1 t).obs i w - adjusted s t n w j e i := by
  filter_upwards [sample_interior s] with w hp
  filter_upwards [margin_lower, lower_gap, eventually_gt_atTop 0] with n hm hl hn j hj hf e he
  let y := fun i ↦ (leftGaps s 1 t).obs i w
  let m := sampleMin (leftGaps s 1 t) n w
  let r := adjusted s t n w j e
  have hr (i : ℕ) : r i ∈ Icc 0 m := by
    unfold r adjusted
    split
    · exact ⟨hf, he.1.trans he.2⟩
    exact ⟨hf.trans he.1, he.2⟩
  have hy (i : ℕ) : y i = gap 1 t (s.obs i w) := by
    simp only [y, leftGaps, inside, ite_eq_left (hp i)]
  have hg (i : ℕ) (hi : i < n) : 3 * (n : ℝ) ^ (-2 : ℝ) ≤ y i - r i := by
    by_cases hh : i = j
    · subst i
      simp only [r, adjusted, ↓reduceIte, y, hj.2.1, fixedEdge, sub_sub_cancel]
      exact hm
    exact (hl.trans (gap_lower s hj hi hh)).trans (sub_le_sub_left (hr i).2 _)
  have hu (i : ℕ) (hi : i < n) := shifted_prob_exists t (hp i) (hr i).1
    (show r i ≤ gap 1 t (s.obs i w) by
      rw [← hy]; exact sub_nonneg.mp ((by positivity : 0 ≤ 3 * (n : ℝ) ^ (-2 : ℝ)).trans (hg i hi)))
  choose! u hv using hu
  refine ⟨u, ?_, ?_, fun i hi ↦ (hv i hi).2.1.trans (by rw [← hy])⟩
  · intro i hi
    obtain ⟨hu', heq, hle, hd⟩ := hv i hi
    exact ⟨hp i, hu', ⟨r i, hr i, heq, hd⟩, hle, hd.trans (hr i).2⟩
  intro i hi
  have hu' := (hv i hi).1
  have h₁ := hg i hi
  rw [hy, ← (hv i hi).2.1, gap, rpow_one, one_mul] at h₁
  have h₂ := (FKMLWindows.opposite_bounds ht.1 (by linarith [ht.2]) hu'.1 hu'.2).2
  by_cases hsmall : u i ≤ 1 / 2
  · have h₃ : u i / (1 - u i) ≤ 2 * u i := by
      rw [div_le_iff₀ (sub_pos.mpr hu'.2)]
      nlinarith [hu'.1]
    linarith only [h₁, h₂, h₃]
  linarith [(margin_mem hn).2]

end RegularFace
end Asymptotics.FKMLContact
