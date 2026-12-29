module

public import Asymptotics.Families.FKMLMultiChartNet
public import Asymptotics.Families.FKMLPivotPointBasic
public import Asymptotics.Families.FKMLPivotReference
import all Asymptotics.Families.FKMLShiftPoint
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Pointwise comparison for the mixed FKML chart

## Deviations
Issue #114. The fast-end estimate is isolated in MultiLeft. The slow
end uses the ambient Taylor inequality. The comparison works uniformly
over all central directions compatible with the location restriction.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

def multiCut (k : Bool) (q : Chart) (d m : ℝ) (v : V) (p : ℝ) :=
  (core d).indicator (FKMLRegular.residual q (multiStep k q.2.1 m (v 0) (v 1) (v 2))) p

def MultiLeft (k : Bool) (q : Chart) (c : ℝ) : Prop :=
    ∃ A > (0 : ℝ), ∃ K : ℝ → ℝ, Measurable K ∧ Integrable K unitLaw ∧ (∀ p, 0 ≤ K p) ∧
    ∃ d > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) d, ∀ u ∈ Ioo (0 : ℝ) 1,
      ∀ (m b : ℝ) (x : V), |m| ≤ d → |b| ≤ d → ‖x‖ ≤ d →
      gap q.2.1 q.2.2 u = pivotGap k (gap q.2.1 q.2.2 p) b →
      c * gap q.2.1 q.2.2 p ≤ gap q.2.1 q.2.2 p + b →
      0 < gap q.2.1 q.2.2 p + m →
      (k = true → q.2.1 * x 0 = x 1) → q.2.2 + x 2 ∈ Icc (-1 : ℝ) 1 →
      multiNet k q p u m b x + A * charge q.2.1 q.2.2 p m b ≤ K p * (m ^ 2 + b ^ 2 + ‖x‖ ^ 2) ∧
      -multiNet k q p u b b x ≤ K p * (b ^ 2 + ‖x‖ ^ 2)

def multiChange (k : Bool) (q : Chart) (p u m b : ℝ) (x y : V) (c d : ℝ) :=
  multiNet k q p u m b x - multiNet k q p u b b y -
    8 * (m ^ 2 + b ^ 2) * |pivotRef k q.2.1 q.2.2 p| -
    (multiB k q.2.1 x - multiB k q.2.1 y) * pivotRef k q.2.1 q.2.2 p +
    c * charge q.2.1 q.2.2 p m b -
    (multiCut k q d m x p - multiCut k q d b y p)

def MultiPoint (k : Bool) (q : Chart) (j : ℝ) : Prop :=
    ∃ c > (0 : ℝ), ∃ a > (0 : ℝ), ∃ W F : ℝ → ℝ, Measurable W ∧ MemLp W 2 unitLaw ∧
      Measurable F ∧ Integrable F unitLaw ∧ (∀ p, 0 ≤ F p) ∧
      ∀ d > (0 : ℝ), d ≤ a → ∀ p ∈ Ioo (0 : ℝ) 1, ∀ u ∈ Ioo (0 : ℝ) 1,
      ∀ (m b : ℝ) (x y : V), |m| ≤ a → |b| ≤ a → ‖x‖ ≤ a → ‖y‖ ≤ a →
      gap q.2.1 q.2.2 u = pivotGap k (gap q.2.1 q.2.2 p) b →
      j * gap q.2.1 q.2.2 p ≤ gap q.2.1 q.2.2 p + b →
      0 < gap q.2.1 q.2.2 p + m →
      (k = true → q.2.1 * x 0 = x 1) → (k = true → q.2.1 * y 0 = y 1) →
      multiChart k q m x ∈ domain → multiChart k q b y ∈ domain →
      0 < density (physical q p) (multiChart k q m x) →
      ‖multiStep k q.2.1 b (y 0) (y 1) (y 2)‖ * |W p| < 1 →
      multiChange k q p u m b x y c d ≤ outside d F p * (m ^ 2 + b ^ 2 + ‖x‖ ^ 2 + ‖y‖ ^ 2) +
        (c * (2 / d ^ 2) * (m ^ 2 + b ^ 2) + |m - b| * (2 * pivotDiff k q d p u))

variable {q : Chart} {t : ℝ} {x y : V}

private theorem multi_correction_lower (k : Bool) (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hx : ‖x‖ ≤ 1 / 4) (hy : ‖y‖ ≤ 1 / 4) (s : ℝ) :
    -((multiB k t x - multiB k t y) * s) ≤ 28 * |s| * (‖x‖ ^ 2 + ‖y‖ ^ 2) := by
  apply (neg_le_abs _).trans
  rw [abs_mul]
  have h := (abs_sub _ _).trans (add_le_add (multiB_bound_closed k ht hx) (multiB_bound_closed k ht hy))
  exact (mul_le_mul_of_nonneg_right h (abs_nonneg _)).trans_eq (by ring)

theorem multi_point_closed (k : Bool) (hq : q ∈ domain) (ht : q.2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (j : ℝ) (hleft₀ : MultiLeft k q j) :
    MultiPoint k q j := by
  obtain ⟨c, hc, K, hmK, hiK, hnK, L, hL, hleft⟩ := hleft₀
  obtain ⟨W, B, hw, hw', hm, hi, hn, U, hU, h⟩ := right_bounds_all_closed hq.1 ht hr
  obtain ⟨hmS, hiS⟩ := pivot_ref_integrable_closed k ht hr
  let S := pivotRef k q.2.1 q.2.2
  let F := fun p ↦ 2 * K p + 28 * |S p| + 6400 * B p
  refine ⟨c, hc, min L (min U (1 / 80)), lt_min hL (lt_min hU (by norm_num)), W, F,
    hw, hw', ?_, ((hiK.const_mul 2).add (hiS.abs.const_mul 28)).add (hi.const_mul 6400), ?_, ?_⟩
  · unfold F S
    fun_prop
  · intro p
    unfold F
    have := hnK p
    have := hn p
    positivity
  intro d hd hda p hp u hu m b x y hm hb hx hy hgap hclear hpos hkx hky hz hwz hf hw₁
  have small {v : ℝ} (hv : v ≤ min L (min U (1 / 80))) : v ≤ 1 / 80 :=
    (le_min_iff.mp (le_min_iff.mp hv).2).2
  have small' {v : ℝ} (hv : v ≤ min L (min U (1 / 80))) : v ≤ 1 / 4 :=
    (small hv).trans (by norm_num)
  have hdl := (le_min_iff.mp hda).1
  have hdu := (le_min_iff.mp (le_min_iff.mp hda).2).1
  let D := m ^ 2 + b ^ 2 + ‖x‖ ^ 2 + ‖y‖ ^ 2
  have hD : 0 ≤ D := by unfold D; positivity
  have hB := hn p
  have hK := hnK p
  have hK' : 2 * K p + 28 * |S p| ≤ F p := le_add_of_nonneg_right (by positivity)
  have hB' : 6400 * B p ≤ F p := le_add_of_nonneg_left (by positivity)
  by_cases hp' : p < d
  · have ho : p ∉ core d := fun h ↦ hp'.not_ge h.1
    have h₁ := (hleft p ⟨hp.1, hp'.trans_le hdl⟩ u hu m b x (le_min_iff.mp hm).1
      (le_min_iff.mp hb).1 (le_min_iff.mp hx).1 hgap hclear hpos hkx hz.2.2).1
    have h₂ := (hleft p ⟨hp.1, hp'.trans_le hdl⟩ u hu m b y (le_min_iff.mp hm).1
      (le_min_iff.mp hb).1 (le_min_iff.mp hy).1 hgap hclear hpos hky hwz.2.2).2
    simp only [multiChange, multiCut, indicator_of_notMem ho, outside,
      indicator_of_mem (mem_compl ho), pivotDiff, ite_eq_right hp'.not_ge]
    have hr' := mul_le_mul_of_nonneg_right hK' hD
    unfold D S at hr'
    linarith only [h₁, h₂, hr', show 0 ≤ K p * m ^ 2 by positivity,
      show 0 ≤ K p * ‖x‖ ^ 2 by positivity, show 0 ≤ K p * ‖y‖ ^ 2 by positivity,
      multi_correction_lower k ht (small' hx) (small' hy) (pivotRef k q.2.1 q.2.2 p),
      show 0 ≤ (m ^ 2 + b ^ 2) * |pivotRef k q.2.1 q.2.2 p| by positivity,
      show 0 ≤ c * (2 / d ^ 2) * (m ^ 2 + b ^ 2) by positivity]
  have hdp := le_of_not_gt hp'
  have hcharge := mul_le_mul_of_nonneg_left (charge_away_closed ht hr hp hd hdp m b) hc.le
  have hdif := multi_net_bound_closed k ht p u m b x y (by linarith [small hm]) (by linarith [small hb]) hkx hky
  simp only [multiChange, pivotDiff, ite_eq_left hdp]
  by_cases ho : p ∈ core d
  · simp only [multiCut, indicator_of_mem ho, outside,
      indicator_of_notMem (notMem_compl_iff.mpr ho)]
    linarith only [hcharge, hdif]
  have hpd : 1 - p < U := lt_of_lt_of_le
    (by by_contra! hge; exact ho ⟨hdp, by linarith⟩) hdu
  have h₁ := (h p hp hpd _).2 ((multiStep_norm_closed k ht (by norm_num : (1 : ℝ) / 80 ≤ 1 / 4)
    (small hm) (small hx) hkx).trans (by norm_num)) hz hf
  have h₂ := (abs_le.mp ((h p hp hpd _).1 hw₁)).1
  simp only [multiCut, indicator_of_notMem ho, outside, indicator_of_mem (mem_compl ho)]
  have hr' := mul_le_mul_of_nonneg_right hB' hD
  unfold D at hr'
  linarith only [hcharge, hdif, h₁, h₂, hr',
    mul_le_mul_of_nonneg_right (multiStep_sq_closed k ht (small' hm) (small' hx) hkx) hB,
    mul_le_mul_of_nonneg_right (multiStep_sq_closed k ht (small' hb) (small' hy) hky) hB]

theorem multi_point (k : Bool) (hq : q ∈ domain) (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (j : ℝ) (hleft₀ : MultiLeft k q j) :
    MultiPoint k q j :=
  multi_point_closed k hq ⟨ht.1.le, ht.2⟩ hr j hleft₀

end Asymptotics.FKMLMixed
