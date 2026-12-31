module

public import Asymptotics.Families.FKMLStretchCore
public import Asymptotics.Families.FKMLStretchLeft
public import Asymptotics.Families.FKMLStretchCost
import all Asymptotics.Families.FKMLShiftPoint
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint scale and shape comparison outside the central interval

## Deviations
Issue #114. The fast shape stays fixed. Away from that end, the
conversion between relative scale and log scale adds a quadratic error.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

variable {p m b x y d : ℝ}

private theorem stretch_sq (m x : ℝ) (hm : |m| ≤ 1 / 2) :
    ‖stepSS m x‖ ^ 2 ≤ 8 * (m ^ 2 + x ^ 2) := by
  have h := pow_le_pow_left₀ (norm_nonneg _) (stepSS_norm hm x) 2
  nlinarith [sq_nonneg (2 * |m| - |x|), sq_abs m, sq_abs x, sq_nonneg x]

def stretchChange (q : Chart) (p u m b x y c d : ℝ) :=
  stretchNet q p u m b x - stretchNet q p u b b y -
    8 * (m ^ 2 + b ^ 2) * |scaleScore q.2.1 q.2.2 p| + c * charge q.2.1 q.2.2 p m b -
    (stretchCut q d m x p - stretchCut q d b y p)

def stretchRef (q : Chart) (d p u : ℝ) :=
  if d ≤ p then |scaleScore q.2.1 q.2.2 u - scaleScore q.2.1 q.2.2 p| else 0

theorem stretch_point (hq : q ∈ domain) (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ c > (0 : ℝ), ∃ a > (0 : ℝ), ∃ W F : ℝ → ℝ, Measurable W ∧ MemLp W 2 unitLaw ∧
      Measurable F ∧ Integrable F unitLaw ∧ (∀ p, 0 ≤ F p) ∧
      ∀ d > (0 : ℝ), d ≤ a → ∀ p ∈ Ioo (0 : ℝ) 1, ∀ u ∈ Ioo (0 : ℝ) 1,
      ∀ m b x y : ℝ, |m| ≤ a → |b| ≤ a → |x| ≤ a → |y| ≤ a →
      gap q.2.1 q.2.2 p + b = (1 + b) * gap q.2.1 q.2.2 u →
      0 < gap q.2.1 q.2.2 p + m →
      move q (stepSS m x) ∈ domain → 0 < density (physical q p) (move q (stepSS m x)) →
      ‖stepSS b y‖ * |W p| < 1 →
      stretchChange q p u m b x y c d ≤ outside d F p * (m ^ 2 + b ^ 2 + x ^ 2 + y ^ 2) +
        (c * (2 / d ^ 2) * (m ^ 2 + b ^ 2) + |m - b| * (2 * stretchRef q d p u)) := by
  obtain ⟨c, hc, K, hK, L, hL, hl⟩ := stretch_left hq ht hr
  obtain ⟨W, B, hw, hw', hm, hi, hn, U, hU, h⟩ := right_bounds_fixed hq.1 ht hr
  let F := fun p ↦ 2 * K + 8 * B p
  refine ⟨c, hc, min L (min U (1 / 3)), lt_min hL (lt_min hU (by norm_num)), W, F,
    hw, hw', measurable_const.add (measurable_const.mul hm),
    (integrable_const _).add (hi.const_mul _), fun p ↦ by unfold F; have := hn p; positivity, ?_⟩
  intro d hd hda p hp u hu m b x y hm hb hx hy hgap hpos hz hf hw₁
  have small {v : ℝ} (hv : |v| ≤ min L (min U (1 / 3))) : |v| ≤ 1 / 3 :=
    (le_min_iff.mp (le_min_iff.mp hv).2).2
  have hm' : |m| ≤ 1 / 2 := by linarith [small hm]
  have hb' : |b| ≤ 1 / 2 := by linarith [small hb]
  have hdl := (le_min_iff.mp hda).1
  have hdu := (le_min_iff.mp (le_min_iff.mp hda).2).1
  let D := m ^ 2 + b ^ 2 + x ^ 2 + y ^ 2
  have hD : 0 ≤ D := by unfold D; positivity
  have hB := hn p
  have hK' : 2 * K ≤ F p := le_add_of_nonneg_right (by positivity)
  have hB' : 8 * B p ≤ F p := le_add_of_nonneg_left (by positivity)
  by_cases hp' : p < d
  · have ho : p ∉ core d := fun h ↦ hp'.not_ge h.1
    have h₁ := (hl p ⟨hp.1, hp'.trans_le hdl⟩ u hu m b x (le_min_iff.mp hm).1
      (le_min_iff.mp hb).1 (le_min_iff.mp hx).1 hgap hpos).1
    have h₂ := (hl p ⟨hp.1, hp'.trans_le hdl⟩ u hu m b y (le_min_iff.mp hm).1
      (le_min_iff.mp hb).1 (le_min_iff.mp hy).1 hgap hpos).2
    simp only [stretchChange, stretchCut, indicator_of_notMem ho, outside,
      indicator_of_mem (mem_compl ho), stretchRef, ite_eq_right hp'.not_ge]
    have hr' := mul_le_mul_of_nonneg_right hK' hD
    unfold D at hr'
    linarith only [h₁, h₂, hr', show 0 ≤ K * m ^ 2 by positivity,
      show 0 ≤ K * x ^ 2 by positivity, show 0 ≤ K * y ^ 2 by positivity,
      show 0 ≤ 8 * (m ^ 2 + b ^ 2) * |scaleScore q.2.1 q.2.2 p| by positivity,
      show 0 ≤ c * (2 / d ^ 2) * (m ^ 2 + b ^ 2) by positivity]
  have hdp := le_of_not_gt hp'
  have hcharge := mul_le_mul_of_nonneg_left (charge_away ht hr hp hd hdp m b) hc.le
  have hdif := stretch_net_bound q p u m b x y hm' hb'
  simp only [stretchChange, stretchRef, ite_eq_left hdp]
  by_cases ho : p ∈ core d
  · simp only [stretchCut, indicator_of_mem ho, outside,
      indicator_of_notMem (notMem_compl_iff.mpr ho)]
    linarith only [hcharge, hdif]
  have hpd : 1 - p < U := lt_of_lt_of_le
    (by by_contra! hge; exact ho ⟨hdp, by linarith⟩) hdu
  have hfix (a z : ℝ) : stepSS a z 2 = 0 := by simp [stepSS, scaleAxisSS, slowAxis]
  have h₁ := (h p hp hpd _ (hfix m x)).2
    ((stepSS_norm hm' x).trans (by linarith [small hm, small hx])) hz hf
  have h₂ := (abs_le.mp ((h p hp hpd _ (hfix b y)).1 hw₁)).1
  simp only [stretchCut, indicator_of_notMem ho, outside, indicator_of_mem (mem_compl ho)]
  have hr' := mul_le_mul_of_nonneg_right hB' hD
  unfold D at hr'
  linarith only [hcharge, hdif, h₁, h₂, hr',
    mul_le_mul_of_nonneg_right (stretch_sq m x hm') hB,
    mul_le_mul_of_nonneg_right (stretch_sq b y hb') hB]

end Asymptotics.FKMLMixed
