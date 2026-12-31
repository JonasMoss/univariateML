module

public import Asymptotics.Families.FKMLPivotLeftPath
public import Asymptotics.Families.FKMLPivotPenalty
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Left-tail likelihood comparisons at a free fractional shape

## Deviations
Issue #114. The free nuisance parameter is either location or scale.
The opposite shape stays fixed, and the reference gap is at least a
fixed positive fraction of the true gap. No such relative lower bound
is needed for the competing endpoint.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {t r c C p m b x G M : ℝ}

private theorem factor_bound_closed (k : Bool) (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hm : |m| ≤ 1 / 4) (b : ℝ) :
    |pivotFactor k t m b| ≤ 2 * (|m| + |b|) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hm0 : 0 < 1 + m := by linarith [(abs_le.mp hm).1]
  have h : 0 ≤ |m| + |b| := by positivity
  cases k
  · simp only [pivotFactor, Bool.false_eq_true, ↓reduceIte, abs_div, abs_neg,
      abs_of_pos ht0, div_le_iff₀ ht0]
    linarith only [abs_sub m b, mul_le_mul_of_nonneg_left ht.1 h]
  simp only [pivotFactor, ↓reduceIte, abs_div, abs_of_pos hm0, div_le_iff₀ hm0]
  linarith only [abs_sub m b, mul_le_mul_of_nonneg_left (abs_le.mp hm).1 h, h]

private theorem factor_bound (k : Bool) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hm : |m| ≤ 1 / 4) (b : ℝ) :
    |pivotFactor k t m b| ≤ 2 * (|m| + |b|) :=
  factor_bound_closed k ⟨ht.1.le, ht.2⟩ hm b

private theorem envelope_bound (hC : 0 < C) (hc : 0 < c) (hp : 0 < p) (hG : p ^ t ≤ G)
    {A E : ℝ} (hE : 0 ≤ E) (hA : A * (c * G / 4) ≤ 4 * C * E) :
    A ≤ 16 * C / c * |p ^ (-t)| * E := by
  have hpt := rpow_pos_of_pos hp t
  have hg := hpt.trans_le hG
  rw [rpow_neg hp.le, abs_of_pos (inv_pos.mpr hpt)]
  rw [← mul_le_mul_iff_left₀ (by positivity : 0 < c * G / 4)]
  refine hA.trans ?_
  field_simp
  linarith only [mul_le_mul_of_nonneg_left hG hE]

private theorem combined (k : Bool) (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hC : 0 < C) (hc : 0 < c) (hp : 0 < p) (hG : p ^ q.2.1 ≤ gap q.2.1 q.2.2 p)
    (hm : |m| ≤ 1 / 4) {u v K : ℝ}
    (hpen : logAt q p (pivotStep k q.2.1 m x) - logAt q p (pivotStep k q.2.1 b x) -
      pivotFactor k q.2.1 m b * pivotRef k (q.2.1 + x) q.2.2 v +
        K * charge q.2.1 q.2.2 p m b ≤ 0)
    (hR : |pivotRef k (q.2.1 + x) q.2.2 v - pivotRef k q.2.1 q.2.2 u| *
      (c * gap q.2.1 q.2.2 p / 4) ≤ C * |x|)
    (hN : |pivotNet k q p u b b x| * (c * gap q.2.1 q.2.2 p / 4) ≤
      C * (|x| + 2 * |b|) * |x|) :
    pivotNet k q p u m b x + K * charge q.2.1 q.2.2 p m b ≤
      16 * C / c * |p ^ (-q.2.1)| * (m ^ 2 + b ^ 2 + x ^ 2) ∧
    -pivotNet k q p u b b x ≤ 16 * C / c * |p ^ (-q.2.1)| * (b ^ 2 + x ^ 2) := by
  let M := c * gap q.2.1 q.2.2 p / 4
  have hM : 0 < M := div_pos (mul_pos hc ((rpow_pos_of_pos hp _).trans_le hG)) (by norm_num)
  have hbx : 2 * |b| * |x| ≤ b ^ 2 + x ^ 2 := by
    linarith only [sq_nonneg (|b| - |x|), sq_abs b, sq_abs x]
  constructor <;> apply envelope_bound hC hc hp hG (by positivity)
  · let R := pivotRef k (q.2.1 + x) q.2.2 v - pivotRef k q.2.1 q.2.2 u
    have hsum : pivotNet k q p u m b x + K * charge q.2.1 q.2.2 p m b ≤
        pivotNet k q p u b b x + pivotFactor k q.2.1 m b * R := by
      have h0 : pivotFactor k q.2.1 b b = 0 := by simp [pivotFactor]
      rw [pivotNet,pivotNet,h0]
      unfold R
      linarith only [hpen]
    have hcross : pivotFactor k q.2.1 m b * R * M ≤ 2 * (|m| + |b|) * (C * |x|) := by
      apply (mul_le_mul_of_nonneg_right (le_abs_self _) hM.le).trans
      rw [abs_mul,mul_assoc]
      exact mul_le_mul (factor_bound k ht hm b) hR (by positivity) (by positivity)
    apply (mul_le_mul_of_nonneg_right hsum hM.le).trans
    rw [add_mul]
    apply (add_le_add ((mul_le_mul_of_nonneg_right (le_abs_self _) hM.le).trans hN) hcross).trans
    have hmx : 2 * |m| * |x| ≤ m ^ 2 + x ^ 2 := by
      linarith only [sq_nonneg (|m| - |x|), sq_abs m, sq_abs x]
    rw [show C * (|x| + 2 * |b|) * |x| + 2 * (|m| + |b|) * (C * |x|) =
      C * ((|x| + 2 * |b|) * |x| + 2 * (|m| + |b|) * |x|) by ring, mul_comm 4, mul_assoc C 4]
    apply mul_le_mul_of_nonneg_left _ hC.le
    linarith only [hbx,hmx,sq_abs x,sq_nonneg m,sq_nonneg b]
  apply ((mul_le_mul_of_nonneg_right (neg_le_abs _) hM.le).trans hN).trans
  rw [mul_assoc C, mul_comm 4, mul_assoc C 4]
  apply mul_le_mul_of_nonneg_left _ hC.le
  linarith only [hbx,sq_abs x,sq_nonneg x,sq_nonneg b]

/-- A common integrable envelope controls the upper comparison for any
feasible candidate and the reverse comparison at the reference endpoint. -/
theorem pivot_left (k : Bool) (hq : q ∈ domain) (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (c : ℝ) (hc : c ∈ Ioc (0 : ℝ) 1) :
    ∃ A > (0 : ℝ), ∃ K : ℝ → ℝ, Measurable K ∧ Integrable K unitLaw ∧ (∀ p, 0 ≤ K p) ∧
    ∃ d > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) d, ∀ u ∈ Ioo (0 : ℝ) 1,
      ∀ m b x : ℝ, |m| ≤ d → |b| ≤ d → |x| ≤ d →
      gap q.2.1 q.2.2 u = pivotGap k (gap q.2.1 q.2.2 p) b →
      c * gap q.2.1 q.2.2 p ≤ gap q.2.1 q.2.2 p + b →
      0 < gap q.2.1 q.2.2 p + m →
      pivotNet k q p u m b x + A * charge q.2.1 q.2.2 p m b ≤ K p * (m ^ 2 + b ^ 2 + x ^ 2) ∧
      -pivotNet k q p u b b x ≤ K p * (b ^ 2 + x ^ 2) := by
  obtain ⟨C,hC,e,he,hpath⟩ := PivotLeft.on_path k hq ht hr c hc
  obtain ⟨A,hA,d,hd,hpen⟩ := pivot_penalty k hq ht hr
  have ht0 : 0 < q.2.1 := by linarith [ht.1]
  have hi : Integrable (fun p : ℝ ↦ p ^ (-q.2.1)) unitLaw :=
    (intervalIntegral.integrableOn_Ioo_rpow_iff zero_lt_one).mpr (by linarith [ht.2])
  have hc0 := hc.1
  refine ⟨A,hA,fun p : ℝ ↦ 16 * C / c * |p ^ (-q.2.1)|,by fun_prop,
    hi.abs.const_mul _,fun p ↦ by positivity,min e (min d (1/4)),by positivity,?_⟩
  intro p hp u hu m b x hm hb hx hg hclear hpos
  have hpe := (lt_min_iff.mp hp.2).1
  have hpd := (lt_min_iff.mp (lt_min_iff.mp hp.2).2)
  have hG := power_le_gap ht0 hq.2.2 ⟨hp.1.le,show p < 1 by linarith [hpd.2]⟩
  have hgb := (mul_pos hc.1 ((rpow_pos_of_pos hp.1 _).trans_le hG)).trans_le hclear
  simp only [le_min_iff] at hm hb hx
  obtain ⟨v,hv,hv',hR,hN⟩ := hpath p ⟨hp.1,hpe⟩ u hu b x hb.1 hx.1 hg hclear
  exact combined k ht hC hc.1 hp.1 hG hm.2.2
    (hpen p ⟨hp.1,hpd.1⟩ m b x hm.2.1 hb.2.1 hx.2.1 hpos hgb v hv hv') hR hN

end Asymptotics.FKMLMixed
