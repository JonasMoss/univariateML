module

public import Asymptotics.Families.FKMLPivotPointBasic
public import Asymptotics.Families.FKMLPivotCost
public import Asymptotics.Families.FKMLPivotLeft
public import Asymptotics.Families.FKMLPivotReference
import all Asymptotics.Families.FKMLShiftPoint
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A uniform pointwise comparison along FKML fast-shape tangents

## Deviations
Issue #114. The left penalty requires clearance at the reference. The right endpoint
uses the full ambient Taylor estimate. At the left endpoint the nonlinear
nuisance correction needs only an integrable envelope.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {t m x y : ℝ}

private theorem pivot_sq (k : Bool) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hm : |m| ≤ 1 / 4) (hx : |x| ≤ 1 / 4) :
    ‖pivotStep k t m x‖ ^ 2 ≤ 200 * (m ^ 2 + x ^ 2) := by
  have h := pow_le_pow_left₀ (norm_nonneg _) (pivotStep_norm k ht hm hx) 2
  linarith only [h, sq_nonneg (|m| - |x|), sq_abs m, sq_abs x]

private theorem correction_lower (k : Bool) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hx : |x| ≤ 1 / 4) (hy : |y| ≤ 1 / 4) (s : ℝ) :
    -((pivotB k t x - pivotB k t y) * s) ≤ 16 * |s| * (x ^ 2 + y ^ 2) := by
  apply (neg_le_abs _).trans
  rw [abs_mul]
  have h := (abs_sub _ _).trans (add_le_add (pivotB_bound k ht hx) (pivotB_bound k ht hy))
  exact (mul_le_mul_of_nonneg_right h (abs_nonneg _)).trans_eq (by ring)

theorem pivot_point (k : Bool) (hq : q ∈ domain) (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (j : ℝ) (hj : j ∈ Ioc (0 : ℝ) 1) :
    PivotPoint k q j := by
  obtain ⟨c, hc, K, hmK, hiK, hnK, L, hL, hleft⟩ := pivot_left k hq ht hr j hj
  obtain ⟨W, B, hw, hw', hm, hi, hn, U, hU, h⟩ := right_bounds_all hq.1 ht hr
  obtain ⟨hmS, hiS⟩ := pivot_ref_integrable k ht hr
  let S := pivotRef k q.2.1 q.2.2
  let F := fun p ↦ 2 * K p + 16 * |S p| + 200 * B p
  refine ⟨c, hc, min L (min U (1 / 20)), lt_min hL (lt_min hU (by norm_num)), W, F,
    hw, hw', ?_, ((hiK.const_mul 2).add (hiS.abs.const_mul 16)).add (hi.const_mul 200), ?_, ?_⟩
  · unfold F S
    fun_prop
  · intro p
    unfold F
    have := hnK p
    have := hn p
    positivity
  intro d hd hda p hp u hu m b x y hm hb hx hy hgap hclear hpos hz hf hw₁
  have small {v : ℝ} (hv : |v| ≤ min L (min U (1 / 20))) : |v| ≤ 1 / 20 :=
    (le_min_iff.mp (le_min_iff.mp hv).2).2
  have small' {v : ℝ} (hv : |v| ≤ min L (min U (1 / 20))) : |v| ≤ 1 / 4 :=
    (small hv).trans (by norm_num)
  have hdl := (le_min_iff.mp hda).1
  have hdu := (le_min_iff.mp (le_min_iff.mp hda).2).1
  let D := m ^ 2 + b ^ 2 + x ^ 2 + y ^ 2
  have hD : 0 ≤ D := by unfold D; positivity
  have hB := hn p
  have hK := hnK p
  have hK' : 2 * K p + 16 * |S p| ≤ F p := le_add_of_nonneg_right (by positivity)
  have hB' : 200 * B p ≤ F p := le_add_of_nonneg_left (by positivity)
  by_cases hp' : p < d
  · have ho : p ∉ core d := fun h ↦ hp'.not_ge h.1
    have h₁ := (hleft p ⟨hp.1, hp'.trans_le hdl⟩ u hu m b x (le_min_iff.mp hm).1
      (le_min_iff.mp hb).1 (le_min_iff.mp hx).1 hgap hclear hpos).1
    have h₂ := (hleft p ⟨hp.1, hp'.trans_le hdl⟩ u hu m b y (le_min_iff.mp hm).1
      (le_min_iff.mp hb).1 (le_min_iff.mp hy).1 hgap hclear hpos).2
    simp only [pivotChange, pivotCut, indicator_of_notMem ho, outside,
      indicator_of_mem (mem_compl ho), pivotDiff, ite_eq_right hp'.not_ge]
    have hr' := mul_le_mul_of_nonneg_right hK' hD
    unfold D S at hr'
    linarith only [h₁, h₂, hr', show 0 ≤ K p * m ^ 2 by positivity,
      show 0 ≤ K p * x ^ 2 by positivity, show 0 ≤ K p * y ^ 2 by positivity,
      correction_lower k ht (small' hx) (small' hy) (pivotRef k q.2.1 q.2.2 p),
      show 0 ≤ (m ^ 2 + b ^ 2) * |pivotRef k q.2.1 q.2.2 p| by positivity,
      show 0 ≤ c * (2 / d ^ 2) * (m ^ 2 + b ^ 2) by positivity]
  have hdp := le_of_not_gt hp'
  have hcharge := mul_le_mul_of_nonneg_left (charge_away ht hr hp hd hdp m b) hc.le
  have hdif := pivot_net_bound k ht p u m b x y (by linarith [small hm]) (by linarith [small hb])
  simp only [pivotChange, pivotDiff, ite_eq_left hdp]
  by_cases ho : p ∈ core d
  · simp only [pivotCut, indicator_of_mem ho, outside,
      indicator_of_notMem (notMem_compl_iff.mpr ho)]
    linarith only [hcharge, hdif]
  have hpd : 1 - p < U := lt_of_lt_of_le
    (by by_contra! hge; exact ho ⟨hdp, by linarith⟩) hdu
  have h₁ := (h p hp hpd _).2 ((pivotStep_norm k ht (small' hm) (small' hx)).trans
    (by linarith [small hm, small hx])) hz hf
  have h₂ := (abs_le.mp ((h p hp hpd _).1 hw₁)).1
  simp only [pivotCut, indicator_of_notMem ho, outside, indicator_of_mem (mem_compl ho)]
  have hr' := mul_le_mul_of_nonneg_right hB' hD
  unfold D at hr'
  linarith only [hcharge, hdif, h₁, h₂, hr',
    mul_le_mul_of_nonneg_right (pivot_sq k ht (small' hm) (small' hx)) hB,
    mul_le_mul_of_nonneg_right (pivot_sq k ht (small' hb) (small' hy)) hB]

end Asymptotics.FKMLMixed
