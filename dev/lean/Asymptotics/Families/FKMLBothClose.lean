module

public import Asymptotics.Families.FKMLBothData
public import Asymptotics.Families.FKMLBothStationary
import all Asymptotics.Families.FKMLShiftClose
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint mixed FKML errors with both shapes free

## Deviations
Issue #114. Location and scale are held at truth. The proof assumes
CompareBoth and uses consistency to convert shape differences into
differences of endpoint shifts.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {q : Chart} {a b : Option ℝ} {Q B : ℕ → Ω → Chart}

private theorem reference_shape_bound {t u z A R : ℝ} (hu : u ∈ Ioo (0 : ℝ) 1)
    (he : u - t = -z * u) (hb : |A * z| ≤ R) : |A * (u - t)| ≤ R := by
  rw [he, ← mul_assoc, mul_neg, abs_mul, abs_neg, abs_of_pos hu.1]
  exact (mul_le_of_le_one_right (abs_nonneg _) hu.2.le).trans hb

private theorem shape_to_shift {t u v x y : ℝ}
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hu : 1 / 2 < u) (hv : 1 / 2 < v)
    (hx : u - t = -x * u) (hy : v - t = -y * v) :
    |x - y| ≤ 4 * |(u - t) - (v - t)| := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hu0 : 0 < u := by linarith
  have hv0 : 0 < v := by linarith
  have he : (x - y) * (u * v) = -((u - t) - (v - t)) * t := by
    linarith only [congrArg (fun a ↦ a * v) hx, congrArg (fun a ↦ a * u) hy]
  have hmul : 1 / 2 * (1 / 2) ≤ u * v := by gcongr
  have hh := congrArg abs he
  rw [abs_mul, abs_of_pos (mul_pos hu0 hv0), abs_mul, abs_neg, abs_of_pos ht0] at hh
  linarith only [hh, mul_le_mul_of_nonneg_left hmul (abs_nonneg (x - y)),
    mul_le_of_le_one_right (abs_nonneg ((u - t) - (v - t))) ht.2.le]

/-- A small combined contrast forces agreement with the reference at
the fractional rate and with the projected score at the root-n rate. -/
theorem both_close_of_compare (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hd : side d a b = none) (hs : side d b a = some (orient d q).2.2)
    (hf : HeldFit s hq q.1.1 (some q.1.2) none none Q)
    (hfB : HeldFit s hq q.1.1 (some q.1.2) a b B)
    (hc : CompareBoth s d q Q B) : CloseLS s d q Q B := by
  intro R hR ε hε
  let k := min (1 / 2 : ℝ) (min ε (ε / 4 / (6 * R)))
  have hk : 0 < k := by unfold k; positivity
  have hk₁ : k ≤ 1 / 2 := min_le_left _ _
  have hke : k ≤ ε := (min_le_right _ _).trans (min_le_left _ _)
  have hk₂ : 6 * R * k ≤ ε / 4 := by
    rw [mul_comm, ← le_div_iff₀ (by positivity)]
    exact (min_le_right _ _).trans (min_le_right _ _)
  obtain ⟨c, hc, hcomp⟩ := hc
  obtain ⟨η, hη, hab⟩ := absorb_contrast (R := R) hc hk
  have hkQ : q ∈ holds (some q.1.1) (some q.1.2) none none := by simp [holds, allowed]
  have hkB : q ∈ holds (some q.1.1) (some q.1.2) a b := by
    cases d <;> simp [side, orient] at hd hs <;> simp [hd, hs, holds, allowed]
  filter_upwards [sample_interior s, hf, hfB, hcomp R hR η hη,
    both_stationary s d hq ht hr hd hs hfB,
    Strong.held_mle hq (observed s hq)] with w hw hwQ hwB hwc hwstat hwstrong
  have hc₀ : Continuous (fun z : Chart ↦ (orient d z).2.1) := by
    cases d <;> simp only [orient, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  have hQ := (hc₀.tendsto q).comp ((hwstrong _ _ _ _ hkQ).2 (fun n ↦ Q n w) hwQ)
  have hB₀ := (hc₀.tendsto q).comp ((hwstrong _ _ _ _ hkB).2 (fun n ↦ B n w) hwB)
  filter_upwards [eventually_gt_atTop (0 : ℕ), hwQ, hwc, hwstat, hQ.eventually_const_lt ht.1,
    hB₀.eventually_const_lt ht.1] with n hn hnQ hnc hstat htQ htB hB hY hM
  let x := orient d q
  let t := x.2.1
  let r := x.2.2
  let m := (orient d (Q n w)).2.1 - t
  let b₀ := (orient d (B n w)).2.1 - t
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
  have hβ : (n : ℝ) ^ t * |b₀| ≤ R := by
    unfold scaledShift at hB
    rw [← abs_of_pos hn', ← abs_mul]
    exact reference_shape_bound hstat.1 hstat.2.1 hB
  have hδ : (n : ℝ) ^ t * |m - b₀| < ε / 4 :=
    absorb_gap hn' hg hk hk₁ hk₂ hG hβ hcharge
  have he : (Q n w).1 = q.1 := Prod.ext hnQ.1.2.1.1 hnQ.1.2.1.2
  have hsQ := fast_shape_shift d hq ht0 (lt_trans (by norm_num) htQ) he
  have hlim := shape_to_shift ht htQ htB hsQ hstat.2.1
  change |(n : ℝ) ^ t * shift x (orient d (Q n w)) -
    (n : ℝ) ^ t * shift x (orient d (B n w))| < ε
  rw [← mul_sub, abs_mul, abs_of_pos hn']
  exact (mul_le_mul_of_nonneg_left hlim hn'.le).trans_lt (by
    rw [mul_left_comm]
    exact (lt_div_iff₀' (by norm_num)).mp hδ)

end Asymptotics.FKMLMixed
