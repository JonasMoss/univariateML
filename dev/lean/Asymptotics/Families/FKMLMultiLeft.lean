module

public import Asymptotics.Families.FKMLMultiPenalty
public import Asymptotics.Families.FKMLMultiPoint
import all Asymptotics.Families.FKMLPivotLeft
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Left-tail comparison for simultaneous mixed perturbations

## Deviations
Issue #114. The comparison uses a uniform bound along a fixed
endpoint path. A separate expansion supplies that bound.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {c C p m b : ℝ} {x : V}

def MultiPath (k : Bool) (q : Chart) (c : ℝ) : Prop :=
    ∃ C > (0 : ℝ), ∃ d > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) d,
      ∀ u ∈ Ioo (0 : ℝ) 1, ∀ (b : ℝ) (x : V), |b| ≤ d → ‖x‖ ≤ d →
      gap q.2.1 q.2.2 u = pivotGap k (gap q.2.1 q.2.2 p) b →
      c * gap q.2.1 q.2.2 p ≤ gap q.2.1 q.2.2 p + b →
      (k = true → q.2.1 * x 0 = x 1) → q.2.2 + x 2 ∈ Icc (-1 : ℝ) 1 →
      ∃ v ∈ Ioo (0 : ℝ) 1,
        gap (q.2.1 + x 1) (q.2.2 + x 2) v = multiGap k q.2.1 (gap q.2.1 q.2.2 p) b x ∧
        |multiRef k q.2.1 q.2.2 x v - pivotRef k q.2.1 q.2.2 u| *
          (c * gap q.2.1 q.2.2 p / 4) ≤ C * ‖x‖ ∧
        |multiNet k q p u b b x| * (c * gap q.2.1 q.2.2 p / 4) ≤
          C * (‖x‖ + 2 * |b|) * ‖x‖

private theorem multi_combined (k : Bool) (ht : q.2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hC : 0 < C) (hc : 0 < c) (hp : 0 < p) (hG : p ^ q.2.1 ≤ gap q.2.1 q.2.2 p)
    (hm : |m| ≤ 1 / 4) {u v K : ℝ}
    (hpen : logAt q p (multiStep k q.2.1 m (x 0) (x 1) (x 2)) -
      logAt q p (multiStep k q.2.1 b (x 0) (x 1) (x 2)) -
      pivotFactor k q.2.1 m b * multiRef k q.2.1 q.2.2 x v +
        K * charge q.2.1 q.2.2 p m b ≤ 0)
    (hR : |multiRef k q.2.1 q.2.2 x v - pivotRef k q.2.1 q.2.2 u| *
      (c * gap q.2.1 q.2.2 p / 4) ≤ C * ‖x‖)
    (hN : |multiNet k q p u b b x| * (c * gap q.2.1 q.2.2 p / 4) ≤
      C * (‖x‖ + 2 * |b|) * ‖x‖) :
    multiNet k q p u m b x + K * charge q.2.1 q.2.2 p m b ≤
      16 * C / c * |p ^ (-q.2.1)| * (m ^ 2 + b ^ 2 + ‖x‖ ^ 2) ∧
    -multiNet k q p u b b x ≤ 16 * C / c * |p ^ (-q.2.1)| * (b ^ 2 + ‖x‖ ^ 2) := by
  let M := c * gap q.2.1 q.2.2 p / 4
  have hM : 0 < M := div_pos (mul_pos hc ((rpow_pos_of_pos hp _).trans_le hG)) (by norm_num)
  have hbx : 2 * |b| * ‖x‖ ≤ b ^ 2 + ‖x‖ ^ 2 := by
    linarith only [sq_nonneg (|b| - ‖x‖), sq_abs b]
  constructor <;> apply envelope_bound hC hc hp hG (by positivity)
  · let R := multiRef k q.2.1 q.2.2 x v - pivotRef k q.2.1 q.2.2 u
    have hsum : multiNet k q p u m b x + K * charge q.2.1 q.2.2 p m b ≤
        multiNet k q p u b b x + pivotFactor k q.2.1 m b * R := by
      have h0 : pivotFactor k q.2.1 b b = 0 := by simp [pivotFactor]
      rw [multiNet, multiNet, h0]
      unfold R
      linarith only [hpen]
    have hcross : pivotFactor k q.2.1 m b * R * M ≤ 2 * (|m| + |b|) * (C * ‖x‖) := by
      apply (mul_le_mul_of_nonneg_right (le_abs_self _) hM.le).trans
      rw [abs_mul, mul_assoc]
      exact mul_le_mul (factor_bound_closed k ht hm b) hR (by positivity) (by positivity)
    apply (mul_le_mul_of_nonneg_right hsum hM.le).trans
    rw [add_mul]
    apply (add_le_add ((mul_le_mul_of_nonneg_right (le_abs_self _) hM.le).trans hN) hcross).trans
    have hmx : 2 * |m| * ‖x‖ ≤ m ^ 2 + ‖x‖ ^ 2 := by
      linarith only [sq_nonneg (|m| - ‖x‖), sq_abs m]
    rw [show C * (‖x‖ + 2 * |b|) * ‖x‖ + 2 * (|m| + |b|) * (C * ‖x‖) =
      C * ((‖x‖ + 2 * |b|) * ‖x‖ + 2 * (|m| + |b|) * ‖x‖) by ring, mul_comm 4, mul_assoc C 4]
    apply mul_le_mul_of_nonneg_left _ hC.le
    linarith only [hbx, hmx, sq_nonneg m, sq_nonneg b]
  apply ((mul_le_mul_of_nonneg_right (neg_le_abs _) hM.le).trans hN).trans
  rw [mul_assoc C, mul_comm 4, mul_assoc C 4]
  apply mul_le_mul_of_nonneg_left _ hC.le
  linarith only [hbx, sq_nonneg ‖x‖, sq_nonneg b]

/-- A common integrable envelope controls the upper comparison for any
feasible candidate and the reverse comparison at the reference endpoint. -/
theorem multi_left (k : Bool) (hq : q ∈ domain) (ht : q.2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (c : ℝ) (hc : c ∈ Ioc (0 : ℝ) 1)
    (h : MultiPath k q c) : MultiLeft k q c := by
  obtain ⟨C, hC, e, he, hpath⟩ := h
  obtain ⟨A, hA, d, hd, hpen⟩ := multi_penalty k hq ht hr
  have ht0 : 0 < q.2.1 := by linarith [ht.1]
  have hi : Integrable (fun p : ℝ ↦ p ^ (-q.2.1)) unitLaw :=
    (intervalIntegral.integrableOn_Ioo_rpow_iff zero_lt_one).mpr (by linarith [ht.2])
  have hc0 := hc.1
  refine ⟨A, hA, fun p : ℝ ↦ 16 * C / c * |p ^ (-q.2.1)|, by fun_prop,
    hi.abs.const_mul _, fun p ↦ by positivity, min e (min d (1 / 4)), by positivity, ?_⟩
  intro p hp u hu m b x hm hb hx hg hclear hpos hk hs
  have hpe := (lt_min_iff.mp hp.2).1
  have hpd := (lt_min_iff.mp (lt_min_iff.mp hp.2).2)
  have hG := power_le_gap ht0 hq.2.2 ⟨hp.1.le, show p < 1 by linarith [hpd.2]⟩
  have hgb := (mul_pos hc.1 ((rpow_pos_of_pos hp.1 _).trans_le hG)).trans_le hclear
  simp only [le_min_iff] at hm hb hx
  obtain ⟨v, hv, hv', hR, hN⟩ := hpath p ⟨hp.1, hpe⟩ u hu b x hb.1 hx.1 hg hclear hk hs
  exact multi_combined k ht hC hc.1 hp.1 hG hm.2.2
    (hpen p ⟨hp.1, hpd.1⟩ m b x hm.2.1 hb.2.1 hx.2.1 hs hpos hgb v hv hv') hR hN

end Asymptotics.FKMLMixed
