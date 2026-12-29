module

public import Asymptotics.Families.FKMLShiftLeft
public import Asymptotics.Families.FKMLShiftRight
public import Asymptotics.Families.FKMLShiftCore
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A pointwise penalty outside the compact Taylor comparison

## Deviations
Issue #114. The reference and trial have the same location. This
allows cancellation of the singular reference likelihood.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

variable {p m b x y d : ℝ}

private theorem charge_away_closed (ht : q.2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (hp : p ∈ Ioo (0 : ℝ) 1)
    (hd : 0 < d) (hdp : d ≤ p) (m b : ℝ) :
    charge q.2.1 q.2.2 p m b ≤ 2 / d ^ 2 * (m ^ 2 + b ^ 2) := by
  have hg : d ≤ gap q.2.1 q.2.2 p :=
    hdp.trans ((self_le_rpow_of_le_one hp.1.le hp.2.le ht.2.le).trans
      (power_le_gap (by linarith [ht.1]) ⟨hr.1, by linarith [hr.2]⟩ ⟨hp.1.le, hp.2⟩))
  have hy : d ≤ gap q.2.1 q.2.2 p + |m| + |b| := by linarith [abs_nonneg m, abs_nonneg b]
  rw [charge, div_pow, div_mul_eq_mul_div]
  exact (div_le_div_of_nonneg_left (sq_nonneg _) (sq_pos_of_pos hd)
    (pow_le_pow_left₀ hd.le hy 2)).trans
    (div_le_div_of_nonneg_right (by nlinarith [sq_nonneg (m+b)]) (sq_nonneg _))

private theorem charge_away (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (hp : p ∈ Ioo (0 : ℝ) 1)
    (hd : 0 < d) (hdp : d ≤ p) (m b : ℝ) :
    charge q.2.1 q.2.2 p m b ≤ 2 / d ^ 2 * (m ^ 2 + b ^ 2) :=
  charge_away_closed ⟨ht.1.le, ht.2⟩ hr hp hd hdp m b

private theorem norm_sq (m x : ℝ) : ‖stepLS m x‖ ^ 2 ≤ 2 * (m ^ 2 + x ^ 2) := by
  have h := pow_le_pow_left₀ (norm_nonneg _) (stepLS_norm m x) 2
  nlinarith [sq_nonneg (|m| - |x|), sq_abs m, sq_abs x]

def changeLS (q : Chart) (p u m b x y c d : ℝ) :=
  net q p u m b x - net q p u b b y + c * charge q.2.1 q.2.2 p m b -
    (cut q d m x p - cut q d b y p)

def refDiff (q : Chart) (d p u : ℝ) :=
  if d ≤ p then |locationScore q.2.1 q.2.2 u - locationScore q.2.1 q.2.2 p| else 0

theorem point_ls (hq : q ∈ domain) (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ c > (0 : ℝ), ∃ a > (0 : ℝ), ∃ W F : ℝ → ℝ, Measurable W ∧ MemLp W 2 unitLaw ∧
      Measurable F ∧ Integrable F unitLaw ∧ (∀ p, 0 ≤ F p) ∧
      ∀ d > (0 : ℝ), d ≤ a → ∀ p ∈ Ioo (0 : ℝ) 1, ∀ u ∈ Ioo (0 : ℝ) 1,
      ∀ m b x y : ℝ, |m| ≤ a → |b| ≤ a → |x| ≤ a → |y| ≤ a →
      gap q.2.1 q.2.2 u = gap q.2.1 q.2.2 p - q.2.1 * b →
      0 < gap q.2.1 q.2.2 p - q.2.1 * m →
      move q (stepLS m x) ∈ domain → 0 < density (physical q p) (move q (stepLS m x)) →
      ‖stepLS b y‖ * |W p| < 1 →
      changeLS q p u m b x y c d ≤ outside d F p * (m ^ 2 + b ^ 2 + x ^ 2 + y ^ 2) +
        (c * (2 / d ^ 2) * (m ^ 2 + b ^ 2) + |m - b| * refDiff q d p u) := by
  obtain ⟨c, hc, K, hK, L, hL, hl⟩ := shift_left hq ht hr
  obtain ⟨W, B, hw, hw', hm, hi, hn, U, hU, h⟩ := right_bounds hq.1 ht hr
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
    simp only [changeLS, cut, indicator_of_notMem ho, outside,
      indicator_of_mem (mem_compl ho), refDiff, ite_eq_right hp'.not_ge]
    have hr' := mul_le_mul_of_nonneg_right hK' hD
    unfold D at hr'
    linarith only [h₁, h₂, hr', show 0 ≤ K * m ^ 2 by positivity,
      show 0 ≤ K * x ^ 2 by positivity, show 0 ≤ K * y ^ 2 by positivity,
      show 0 ≤ c * (2 / d ^ 2) * (m ^ 2 + b ^ 2) by positivity]
  have hdp := le_of_not_gt hp'
  have hcharge := mul_le_mul_of_nonneg_left (charge_away ht hr hp hd hdp m b) hc.le
  have hdif := neg_le_abs ((m - b) *
    (locationScore q.2.1 q.2.2 u - locationScore q.2.1 q.2.2 p))
  rw [abs_mul] at hdif
  simp only [changeLS, net_eq, sub_self, zero_mul, refDiff, ite_eq_left hdp]
  by_cases ho : p ∈ core d
  · simp only [cut, indicator_of_mem ho, outside, indicator_of_notMem (notMem_compl_iff.mpr ho)]
    linarith only [hcharge, hdif]
  have hpd : 1 - p < U := lt_of_lt_of_le
    (by by_contra! hge; exact ho ⟨hdp, by linarith⟩) hdu
  have h₁ := (h p hp hpd m x).2 ((stepLS_norm _ _).trans (by
    linarith [(le_min_iff.mp (le_min_iff.mp hm).2).2,
      (le_min_iff.mp (le_min_iff.mp hx).2).2])) hz hf
  have h₂ := (abs_le.mp ((h p hp hpd b y).1 hw₁)).1
  simp only [cut, indicator_of_notMem ho, outside, indicator_of_mem (mem_compl ho)]
  have hr' := mul_le_mul_of_nonneg_right hB' hD
  unfold D at hr'
  linarith only [hcharge, hdif, h₁, h₂, hr',
    mul_le_mul_of_nonneg_right (norm_sq m x) hB, mul_le_mul_of_nonneg_right (norm_sq b y) hB]

end Asymptotics.FKMLMixed
