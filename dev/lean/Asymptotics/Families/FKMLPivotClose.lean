module

public import Asymptotics.Families.FKMLPivotData
import all Asymptotics.Families.FKMLShiftClose
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint mixed FKML errors with the fast shape free

## Deviations
Issue #114. The slow shape is fixed. The argument assumes a comparison
with a reference that varies only location or scale.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {q : Chart} {Q B : ℕ → Ω → Chart}

/-- A single smallest gap forces agreement at the fractional rate once
the joint comparison makes the sum of charges small. -/
theorem pivot_close_of_compare (s : IIDSample P unitLaw) (d k : Bool)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hc : pivotCompare s d q k Q B) : pivotClose s d q k Q B := by
  intro R hR ε hε
  let ρ := min (1 / 2 : ℝ) (min ε (ε / (6 * R)))
  have hk : 0 < ρ := by unfold ρ; positivity
  have hk₁ : ρ ≤ 1 / 2 := min_le_left _ _
  have hke : ρ ≤ ε := (min_le_right _ _).trans (min_le_left _ _)
  have hk₂ : 6 * R * ρ ≤ ε := by
    rw [mul_comm, ← le_div_iff₀ (by positivity)]
    exact (min_le_right _ _).trans (min_le_right _ _)
  obtain ⟨c, hc, hcomp⟩ := hc R hR
  obtain ⟨η, hη, hab⟩ := absorb_contrast (R := R) hc hk
  filter_upwards [sample_interior s, hcomp η hη] with w hw hwc
  filter_upwards [eventually_gt_atTop (0 : ℕ), hwc] with n hn hnc hB hY hM hclear
  let x := orient d q
  let t := x.2.1
  let r := x.2.2
  let m := shift x (orient d (Q n w))
  let b₀ := shift x (orient d (B n w))
  let p := fun i ↦ (fromSide s d).obs i w
  let C := fun i ↦ charge t r (p i) m b₀
  have hC (i : ℕ) : 0 ≤ C i := sq_nonneg _
  obtain ⟨hslow, hsmall⟩ := hab _ _ _ hY (Finset.sum_nonneg (s := Finset.range n)
    (fun i _ ↦ hC i)) (hnc hB hY hclear)
  refine ⟨?_, hslow.trans_le hke⟩
  obtain ⟨i, hi, he⟩ := Finset.exists_mem_eq_inf'
    (Finset.nonempty_range_iff.mpr hn.ne') (fun i ↦ (gaps s d q).obs i w)
  have hcharge := (Finset.single_le_sum (f := C) (fun j _ ↦ hC j) hi).trans_lt hsmall
  have hmin : Threshold.sampleMin (gaps s d q) n w = gap t r (p i) := by
    have he' : Threshold.sampleMin (gaps s d q) n w = (gaps s d q).obs i w := by
      simpa [Threshold.sampleMin, hn.ne'] using he
    rw [he', gaps_obs s d hw]
    unfold t r x p
    rw [fromSide_obs s d hw]
  have ht0 : 0 < t := by unfold t x; linarith [ht.1]
  have hp : p i ∈ Ioo (0 : ℝ) 1 := by
    unfold p
    rw [fromSide_obs s d hw]
    exact mark_mem d (hw i)
  have hr' : r ∈ Icc (-1 : ℝ) 1 := ⟨hr.1, by unfold r x; linarith [hr.2]⟩
  have hg := (rpow_pos_of_pos hp.1 t).trans_le (power_le_gap ht0 hr' ⟨hp.1.le, hp.2⟩)
  have hn' : 0 < (n : ℝ) ^ t := rpow_pos_of_pos (Nat.cast_pos.mpr hn) _
  have hG : (n : ℝ) ^ t * gap t r (p i) ≤ R := by
    unfold minLS at hM
    rw [hmin] at hM
    exact (le_abs_self _).trans hM
  change |(n : ℝ) ^ t * b₀| ≤ R at hB
  rw [abs_mul, abs_of_pos hn'] at hB
  change |(n : ℝ) ^ t * m - (n : ℝ) ^ t * b₀| < ε
  rw [← mul_sub, abs_mul, abs_of_pos hn']
  exact absorb_gap hn' hg hk hk₁ hk₂ hG hB hcharge

end Asymptotics.FKMLMixed
