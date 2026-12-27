module

public import Asymptotics.Families.FKMLBothLeft
public import Asymptotics.Families.FKMLShiftRight
public import Asymptotics.Families.FKMLBothCore
import all Asymptotics.Families.FKMLShiftPoint
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A pointwise penalty outside the compact Taylor comparison

## Deviations
Issue #114. The reference and trial share the fast shape. Only the
slow shape error is compared quadratically at the moving endpoint.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

variable {p m b x y d : ℝ}

private theorem both_norm_sq (m x : ℝ) : ‖stepBoth m x‖ ^ 2 ≤ 2 * (m ^ 2 + x ^ 2) := by
  have h := pow_le_pow_left₀ (norm_nonneg _) (stepBoth_norm m x) 2
  nlinarith [sq_nonneg (|m| - |x|), sq_abs m, sq_abs x]

def bothChange (q : Chart) (p u m b x y c d : ℝ) :=
  bothNet q p u m b x - bothNet q p u b b y + c * charge q.2.1 q.2.2 p m b -
    (bothCut q d m x p - bothCut q d b y p)

def bothRef (q : Chart) (d p u b : ℝ) :=
  if d ≤ p then |leftScore (q.2.1 + b) q.2.2 u - leftScore q.2.1 q.2.2 p| else 0

theorem both_point (hq : q ∈ domain) (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ c > (0 : ℝ), ∃ a > (0 : ℝ), ∃ W F : ℝ → ℝ, Measurable W ∧ MemLp W 2 unitLaw ∧
      Measurable F ∧ Integrable F unitLaw ∧ (∀ p, 0 ≤ F p) ∧
      ∀ d > (0 : ℝ), d ≤ a → ∀ p ∈ Ioo (0 : ℝ) 1, ∀ u ∈ Ioo (0 : ℝ) 1,
      ∀ m b x y : ℝ, |m| ≤ a → |b| ≤ a → |x| ≤ a → |y| ≤ a →
      quantile (q.2.1 + b) q.2.2 u = quantile q.2.1 q.2.2 p →
      0 < 1 + (q.2.1 + m) * quantile q.2.1 q.2.2 p →
      move q (stepBoth m x) ∈ domain → 0 < density (physical q p) (move q (stepBoth m x)) →
      ‖stepBoth b y‖ * |W p| < 1 →
      bothChange q p u m b x y c d ≤ outside d F p * (m ^ 2 + b ^ 2 + x ^ 2 + y ^ 2) +
        (c * (2 / d ^ 2) * (m ^ 2 + b ^ 2) + |m - b| * bothRef q d p u b) := by
  obtain ⟨c, hc, K, hK, L, hL, hl⟩ := both_left hq ht hr
  obtain ⟨W, B, hw, hw', hm, hi, hn, U, hU, h⟩ := right_bounds_all hq.1 ht hr
  let F := fun p ↦ 2 * K + 2 * B p
  refine ⟨c, hc, min L (min U (1 / 2)), lt_min hL (lt_min hU (by norm_num)), W, F,
    hw, hw', measurable_const.add (measurable_const.mul hm),
    (integrable_const _).add (hi.const_mul _), fun p ↦ by unfold F; have := hn p; positivity, ?_⟩
  intro d hd hda p hp u hu m b x y hm hb hx hy hgap hpos hz hf hw₁
  have hdl := (le_min_iff.mp hda).1
  have hdu := (le_min_iff.mp (le_min_iff.mp hda).2).1
  let D := m ^ 2 + b ^ 2 + x ^ 2 + y ^ 2
  have hD : 0 ≤ D := by unfold D; positivity
  have hB := hn p
  have hK' : 2 * K ≤ F p := le_add_of_nonneg_right (by positivity)
  have hB' : 2 * B p ≤ F p := le_add_of_nonneg_left (by positivity)
  by_cases hp' : p < d
  · have ho : p ∉ core d := fun h ↦ hp'.not_ge h.1
    have h₁ := (hl p ⟨hp.1, hp'.trans_le hdl⟩ u hu m b x (le_min_iff.mp hm).1
      (le_min_iff.mp hb).1 (le_min_iff.mp hx).1 hgap hpos).1
    have h₂ := (hl p ⟨hp.1, hp'.trans_le hdl⟩ u hu m b y (le_min_iff.mp hm).1
      (le_min_iff.mp hb).1 (le_min_iff.mp hy).1 hgap hpos).2
    simp only [bothChange, bothCut, indicator_of_notMem ho, outside,
      indicator_of_mem (mem_compl ho), bothRef, ite_eq_right hp'.not_ge]
    have hr' := mul_le_mul_of_nonneg_right hK' hD
    unfold D at hr'
    linarith only [h₁, h₂, hr', show 0 ≤ K * m ^ 2 by positivity,
      show 0 ≤ K * x ^ 2 by positivity, show 0 ≤ K * y ^ 2 by positivity,
      show 0 ≤ c * (2 / d ^ 2) * (m ^ 2 + b ^ 2) by positivity]
  have hdp := le_of_not_gt hp'
  have hcharge := mul_le_mul_of_nonneg_left (charge_away ht hr hp hd hdp m b) hc.le
  have hdif := neg_le_abs ((m - b) *
    (leftScore (q.2.1 + b) q.2.2 u - leftScore q.2.1 q.2.2 p))
  rw [abs_mul] at hdif
  simp only [bothChange, bothNet_eq, sub_self, zero_mul, bothRef, ite_eq_left hdp]
  by_cases ho : p ∈ core d
  · simp only [bothCut, indicator_of_mem ho, outside,
      indicator_of_notMem (notMem_compl_iff.mpr ho)]
    linarith only [hcharge, hdif]
  have hpd : 1 - p < U := lt_of_lt_of_le
    (by by_contra! hge; exact ho ⟨hdp, by linarith⟩) hdu
  have h₁ := (h p hp hpd (stepBoth m x)).2 ((stepBoth_norm _ _).trans (by
    linarith [(le_min_iff.mp (le_min_iff.mp hm).2).2,
      (le_min_iff.mp (le_min_iff.mp hx).2).2])) hz hf
  have h₂ := (abs_le.mp ((h p hp hpd (stepBoth b y)).1 hw₁)).1
  simp only [bothCut, indicator_of_notMem ho, outside, indicator_of_mem (mem_compl ho)]
  have hr' := mul_le_mul_of_nonneg_right hB' hD
  unfold D at hr'
  linarith only [hcharge, hdif, h₁, h₂, hr',
    mul_le_mul_of_nonneg_right (both_norm_sq m x) hB,
    mul_le_mul_of_nonneg_right (both_norm_sq b y) hB]

end Asymptotics.FKMLMixed
