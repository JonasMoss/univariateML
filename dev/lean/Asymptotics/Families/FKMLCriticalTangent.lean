module

public import Asymptotics.Families.FKMLCriticalResidual
public import Asymptotics.Families.FKMLMixedDrift
import all Asymptotics.Families.FKMLCriticalOracle
import all Asymptotics.Families.FKMLFractionalOptimal
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Comparing the critical FKML score at a stationary fit

## Deviations
Issue #142. The drift is controlled on one side without restriction.
The other side only needs control when the fitted displacement lies
below the bounded critical score. The fit need not be tight in advance.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed Asymptotics.FKMLRegular
open Asymptotics.Face Asymptotics.Endpoint Asymptotics.Edge
namespace Asymptotics.FKMLCritical

theorem factor_limit : Tendsto factor atTop atTop := by
  refine (tendsto_sqrt_atTop.comp (tendsto_log_atTop.comp tendsto_natCast_atTop_atTop)).congr' ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hp := sqrt_pos.mpr (Nat.cast_pos.mpr hn : (0:ℝ) < n)
  rw [factor, rate, ← sqrt_eq_rpow, criticalRate, sqrt_mul (by positivity),
    mul_div_cancel_left₀ _ hp.ne']
  rfl

variable {r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P (gapLaw (1/2) r))

theorem score_units {n : ℕ} (hn : 1 < n) (w : Ω) :
    residualAt s n w 0 = factor n * reference s n w := by
  obtain ⟨hp,he⟩ := units hn
  unfold residualAt reference Edge.score
  rw [← he]
  norm_num [mul_inv_rev, ← Finset.sum_mul, div_eq_mul_inv]
  field_simp

private theorem tangent {n : ℕ} (hn : 1 < n) {w : Ω} {x y : ℝ}
    (h0 : allowed s n w 0) (hx : x ∈ FKMLJoint.region (1/2) r s n w)
    (hy : allowed s n w (factor n * y)) :
    gain s n w (factor n * y) - gain s n w (factor n * x) ≤
      (y - x) * residualAt s n w x := by
  rw [convert_gain s hn, convert_gain s hn]
  have hv := (convert_allowed s hn w y).mp hy
  rw [← mul_zero (factor n)] at h0
  have hu := (convert_allowed s hn w 0).mp h0
  by_cases h : y = x
  · simp [h]
  have hs := Finset.sum_le_sum (s := Finset.range n) (fun i hi ↦
    (mark_tangent (by simpa using hu i (Finset.mem_range.mp hi))
      (hv i (Finset.mem_range.mp hi)) (hx i (Finset.mem_range.mp hi)) h).le)
  rw [Finset.sum_sub_distrib, ← Finset.mul_sum] at hs
  unfold Window.sampleLog Window.sampleDistance residualAt Edge.score
  norm_num at hs ⊢
  linear_combination hs

private theorem signed_small {a D F U G k δ R : ℝ} (ha : a = 1 ∨ a = -1)
    (hk : 0 < k) (hk' : k ≤ 1/2) (hkR : k * R ≤ δ / 32) (hδ : 0 < δ)
    (he : F + U + D = 0) (hd : a * D ≤ k * |F - G|)
    (hu : |U| ≤ δ / 32) (hg : |G| ≤ R) :
    -(δ/4) < a * F := by
  by_contra! h
  have hab : |F| = -(a * F) := by
    rcases ha with rfl|rfl
    · rw [one_mul, abs_of_nonpos (by linarith)]
    rw [neg_one_mul, neg_neg, abs_of_nonneg (by linarith)]
  have he' : a * F + a * U + a * D = 0 := by linear_combination a * he
  have hu' : a * U ≤ δ / 32 := by rcases ha with rfl|rfl <;> linarith [abs_le.mp hu]
  linarith only [hδ, h, hd, he', hu', hkR, hab,
    mul_le_mul_of_nonneg_left ((abs_sub F G).trans (add_le_add_right hg _)) hk.le,
    mul_le_mul_of_nonneg_right hk' (abs_nonneg F)]

theorem stationary_close {n : ℕ} (hn : 1 < n) {w : Ω} {x D U k R δ : ℝ}
    (hR : 0 < R) (hδ : 0 < δ) (hk : 0 < k) (hk' : k ≤ 1/2) (hkR : k * R ≤ δ / 32)
    (hf : 1 ≤ factor n) (hg : |reference s n w| ≤ R)
    (hu : |U| ≤ δ / 32 * factor n)
    (hx : x ∈ FKMLJoint.region (1/2) r s n w)
    (he : residualAt s n w x + U + D = 0)
    (hd : ∀ a : ℝ, (a = 1 ∨ a = -1) → (a = 1 ∨ x ≤ R) →
      a * D ≤ k * |residualAt s n w x - residualAt s n w 0|)
    (h0 : allowed s n w 0) (hy : allowed s n w (reference s n w))
    (hl : ∀ z, allowed s n w z → δ ≤ |z - reference s n w| →
      δ / 4 * |z - reference s n w| ≤ gain s n w (reference s n w) - gain s n w z) :
    |factor n * x - reference s n w| < δ := by
  have hp := (units hn).1
  let y := reference s n w / factor n
  have hgy : factor n * y = reference s n w := mul_div_cancel₀ _ hp.ne'
  have hyr : y ≤ R := (div_le_iff₀ hp).mpr
    ((le_trans (le_abs_self _) hg).trans (le_mul_of_one_le_right hR.le hf))
  rw [← hgy] at hy ⊢
  have ht := tangent s hn h0 hx hy
  by_contra! h
  rw [← hgy] at hl
  have H := (hl _ ((convert_allowed s hn w x).mpr hx) h).trans ht
  rw [← mul_sub, abs_mul, abs_of_pos hp] at h H
  have hsign (a : ℝ) (ha : a = 1 ∨ a = -1) (hs : a = 1 ∨ x ≤ R) :
      -(δ * factor n / 4) < a * residualAt s n w x := by
    apply signed_small ha hk hk' _ (by positivity) he (hd a ha hs)
      (R := R * factor n)
    · linarith
    · rw [score_units s hn, abs_mul, abs_of_pos hp, mul_comm]
      exact mul_le_mul_of_nonneg_right hg hp.le
    · linarith [mul_le_mul_of_nonneg_right hkR hp.le]
  rcases lt_trichotomy x y with hxy|hxy|hxy
  · rw [abs_of_neg (sub_neg.mpr hxy)] at H
    linarith only [H, mul_lt_mul_of_pos_right (hsign (-1) (.inr rfl)
      (.inr (hxy.le.trans hyr))) (sub_pos.mpr hxy)]
  · simp [hxy] at h
    linarith
  rw [abs_of_pos (sub_pos.mpr hxy)] at H
  linarith only [H, mul_lt_mul_of_pos_right (hsign 1 (.inl rfl) (.inl rfl)) (sub_pos.mpr hxy)]

end Asymptotics.FKMLCritical
