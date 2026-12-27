module

public import Asymptotics.Families.FKMLStretchData
import all Asymptotics.Families.FKMLShiftClose
import all Asymptotics.Families.FKMLMixedHeld
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint mixed FKML errors with scale and slow shape free

## Deviations
Issue #114. Location and the fast shape are held at truth. The
proof assumes CompareSS for a scale-only reference and the joint fit.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {q : Chart} {a b : Option ℝ} {Q B : ℕ → Ω → Chart}

private theorem stretch_shift (d : Bool) (hq : q ∈ domain)
    (ht : 0 < (orient d q).2.1) (hd : side d a b = some (orient d q).2.1)
    {z : Chart} (hz : z ∈ holds (some q.1.1) none a b) :
    shift (orient d q) (orient d z) = z.1.2 / q.1.2 - 1 := by
  have hσ (v : Chart) : (orient d v).1.2 = v.1.2 := by cases d <;> rfl
  have h := (fixed_holds d).mpr hz
  rw [hd] at h
  have ht' : (orient d z).2.1 = (orient d q).2.1 := h.2.1
  have hm : z.1.1 = q.1.1 := hz.1.1
  have hm' : (orient d z).1.1 = (orient d q).1.1 := by cases d <;> simp [orient, hm]
  have hs := hq.1
  rw [shift, lower, lower, unit, hσ, hσ, ht', hm']
  field_simp
  ring

/-- A small combined contrast forces agreement with the reference at
the fractional rate and with the projected score at the root-n rate. -/
theorem stretch_close_of_compare (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hd : side d a b = some (orient d q).2.1)
    (hf : HeldFit s hq q.1.1 none a b Q)
    (hfB : HeldFit s hq q.1.1 none (some q.2.1) (some q.2.2) B)
    (hc : CompareSS s d q Q B) : CloseLS s d q Q B := by
  intro R hR ε hε
  let k := min (1 / 2 : ℝ) (min ε (ε / (6 * R)))
  have hk : 0 < k := by unfold k; positivity
  have hk₁ : k ≤ 1 / 2 := min_le_left _ _
  have hke : k ≤ ε := (min_le_right _ _).trans (min_le_left _ _)
  have hk₂ : 6 * R * k ≤ ε := by
    rw [mul_comm, ← le_div_iff₀ (by positivity)]
    exact (min_le_right _ _).trans (min_le_right _ _)
  obtain ⟨c, hc, hcomp⟩ := hc
  obtain ⟨η, hη, hab⟩ := absorb_contrast (R := R) hc hk
  filter_upwards [sample_interior s, hf, hfB, hcomp R hR η hη] with w hw hwQ hwB hwc
  filter_upwards [eventually_gt_atTop (0 : ℕ), hwQ, hwB, hwc] with n hn hnQ hnB hnc hB hY hM
  let x := orient d q
  let t := x.2.1
  let r := x.2.2
  let m := (Q n w).1.2 / q.1.2 - 1
  let b₀ := (B n w).1.2 / q.1.2 - 1
  let p := fun i ↦ (fromSide s d).obs i w
  let C := fun i ↦ charge t r (p i) m b₀
  have hC (i : ℕ) : 0 ≤ C i := sq_nonneg _
  obtain ⟨hslow, hsmall⟩ := hab _ _ _ hY (Finset.sum_nonneg (s := Finset.range n)
    (fun i _ ↦ hC i)) (hnc hB hY)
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
  have hside : side d (some q.2.1) (some q.2.2) = some (orient d q).2.1 := by
    cases d <;> rfl
  have hsQ : shift x (orient d (Q n w)) = m := stretch_shift d hq ht0 hd hnQ.1.2
  have hsB : shift x (orient d (B n w)) = b₀ := stretch_shift d hq ht0 hside hnB.1.2
  change |(n : ℝ) ^ t * shift x (orient d (B n w))| ≤ R at hB
  rw [hsB, abs_mul, abs_of_pos hn'] at hB
  change |(n : ℝ) ^ t * shift x (orient d (Q n w)) -
    (n : ℝ) ^ t * shift x (orient d (B n w))| < ε
  rw [hsQ, hsB, ← mul_sub, abs_mul, abs_of_pos hn']
  exact absorb_gap hn' hg hk hk₁ hk₂ hG hB hcharge

end Asymptotics.FKMLMixed
