module

public import Asymptotics.Families.GEVFullDefs
public import Asymptotics.Families.GEVUnitGain
import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false

/-!
# Endpoint shifts after profiling GEV scale

The regular endpoint derivative is a ratio of empirical powers. A
pointwise lower bound on the denominator controls the difference
between that ratio and the unit-exponent ratio on the contact path.

## Deviations

The moment lower bounds and local drift estimates are hypotheses.
The log shift is evaluated only at positive clearance.
-/

@[expose] public section

open Real Set

namespace Asymptotics.Endpoint.GEV.UnitFull

open UnitProfile

variable {n : ℕ} {a b m u ε η K : ℝ}

noncomputable def drift (D : Fin n → ℝ) (a u b : ℝ) :=
  b * UnitScale.drift D (a/b) u b / moment D a u b

theorem moment_deriv (D : Fin n → ℝ) (hn : 0 < n) (ha : 0 < a) (hb : 1 ≤ b) (x : ℝ) :
    HasDerivAt (fun y ↦ moment D a y b) (b / a * UnitScale.drift D (a/b) x b) x := by
  have hb0 := one_pos.trans_le hb
  have h := (UnitScale.power_deriv D hn (div_pos ha hb0) hb 1 x).div_const (n : ℝ)
  simp only [mul_one, UnitScale.power, div_mul_cancel₀ _ hb0.ne'] at h
  convert h using 1
  · rfl
  field_simp

private theorem regular_deriv (D : Fin n → ℝ) (hn : 0 < n) (ha : 0 < a)
    (hb : 1 ≤ b) {x : ℝ} (hp : 1 / 2 ≤ moment D a x b) :
    HasDerivAt (fun y ↦ n * log (moment D a y b)) (n / a * drift D a x b) x := by
  have h : 0 < moment D a x b := by linarith
  convert ((moment_deriv D hn ha hb x).log h.ne').const_mul (n : ℝ) using 1
  unfold drift
  ring

private theorem sub_power_le {t : ℝ} (ht : 0 ≤ t) (hb : 1 ≤ b) :
    t - t ^ b ≤ b - 1 := by
  rcases ht.eq_or_lt with h | h
  · rw [← h, zero_rpow (one_pos.trans_le hb).ne']
    linarith
  have hl := log_le_sub_one_of_pos (inv_pos.mpr h)
  rw [log_inv] at hl
  have hl' : -1 ≤ t * log t := by
    have h' := mul_le_mul_of_nonneg_left hl ht
    rw [mul_sub, mul_inv_cancel₀ h.ne'] at h'
    linarith
  have h' := mul_le_mul_of_nonneg_left (add_one_le_exp (log t * (b-1))) ht
  rw [← rpow_def_of_pos h] at h'
  rw [show b = (b-1)+1 by ring, rpow_add h, rpow_one]
  linarith only [h', mul_le_mul_of_nonneg_right hl' (sub_nonneg.mpr hb)]

theorem moment_gap (D : Fin n → ℝ) (hn : 0 < n) (ha : 0 < a)
    (hb : 1 ≤ b) (hs : ∀ i, 0 ≤ D i + u) :
    moment D a u 1 - moment D a u b ≤ b - 1 := by
  rw [moment, moment, ← sub_div, div_le_iff₀ (by positivity : 0 < (n : ℝ)),
    ← Finset.sum_sub_distrib]
  calc
    _ ≤ ∑ _i : Fin n, (b - 1) := by
      apply Finset.sum_le_sum
      intro i _
      rw [rpow_one]
      exact sub_power_le (div_nonneg (hs i) ha.le) hb
    _ = _ := by simp; ring

theorem drift_gap (D : Fin n → ℝ) (hn : 0 < n) (ha : 0 < a)
    (hb : 1 ≤ b) (hb' : b ≤ 2) (hs : ∀ i, 0 ≤ D i + u)
    (hp : 1 / 2 ≤ moment D a u b) (hp' : 1 / 2 ≤ moment D a u 1) (hK : 0 < K)
    (hD : UnitScale.drift D (a / b) u b ≤ 1 + (b - 1) * K) :
    drift D a u b - drift D a u 1 ≤ (b-1)*(6+4*K) := by
  have hb0 := one_pos.trans_le hb
  have hw := sub_nonneg.mpr hb
  have hp0 : 0 < moment D a u b := by linarith
  have hp1 : 0 < moment D a u 1 := by linarith
  have h₁ : drift D a u 1 = 1 / moment D a u 1 := by
    simp [drift, UnitScale.drift, hn.ne']
  have h₀ : 0 ≤ drift D a u 1 := by rw [h₁]; positivity
  have h₂ : drift D a u 1 ≤ 2 := by
    rw [h₁, div_le_iff₀ hp1]
    linarith
  have he : moment D a u 1 * drift D a u 1 = 1 := by
    rw [h₁, mul_div_cancel₀ _ hp1.ne']
  have h₃ : 1 - 2*(b-1) ≤ moment D a u b * drift D a u 1 := by
    linarith only [he, mul_le_mul_of_nonneg_left h₂ hw,
      mul_le_mul_of_nonneg_right (moment_gap D hn ha hb hs) h₀]
  have h₄ : b * UnitScale.drift D (a/b) u b ≤ b + 2*((b-1)*K) := by
    linarith only [mul_le_mul_of_nonneg_left hD hb0.le,
      mul_le_mul_of_nonneg_right hb' (mul_nonneg hw hK.le)]
  rw [sub_le_iff_le_add, drift, div_le_iff₀ hp0]
  linarith only [h₃,h₄,mul_le_mul_of_nonneg_right hp
    (mul_nonneg hw (show 0 ≤ 6+4*K by positivity))]

theorem objective_eq (D : Fin n → ℝ) (hn : 0 < n) (a u b : ℝ) :
    objective D a u b =
      n * log b - n * b * log a + (b - 1) * (∑ i, log (D i + u)) -
      n - n * log (moment D a u b) := by
  have hp : n * moment D a u b = ∑ i, ((D i + u)/a)^b :=
    mul_div_cancel₀ _ (by positivity : (n : ℝ) ≠ 0)
  simp only [objective, UnitLocation.term, UnitLocation.ratio, add_zero, Finset.sum_sub_distrib,
    Finset.sum_add_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul,
    ← Finset.mul_sum]
  linarith only [hp]

theorem gain_identity (D : Fin n → ℝ) (hn : 0 < n) (ha : 0 < a) (hb : 1 ≤ b) (hb' : b ≤ 2)
    (hm : 0 < m) (hmin : ∀ i, m ≤ D i) (hh : 0 < m + u) (hu : |u| < η)
    (hm' : m < η) (hε : ε ≤ 1 / 2) (hK : 0 < K)
    (hD : ∀ x : ℝ, |x| < η → (∀ i, 0 ≤ D i + x) →
      1/2 ≤ moment D a x b ∧ 1/2 ≤ moment D a x 1 ∧
      |drift D a x b - 1| ≤ ε/2 ∧ |drift D a x 1 - 1| ≤ ε/2 ∧
      UnitScale.drift D (a/b) x b ≤ 1 + (b-1)*K) :
    ∃ q k : ℝ, 1/2 ≤ q ∧ q ≤ 2 ∧ -k ≤ (b-1)*(6+4*K) ∧ k ≤ ε ∧
      gain D a m u b = 2 * (objective D a 0 b - objective D a 0 1) +
        2 * (sqrt n * (b-1)) * logShift D m (m+u) -
        2 * (n / a) * (q * (m+u) + k*m) := by
  have hh' : -m < u := by linarith
  have h₀ : -m < 0 := neg_neg_of_pos hm
  have hs {x : ℝ} (h : -m ≤ x) (i) : 0 ≤ D i + x := by linarith [hmin i]
  have hx {x : ℝ} (h : -m ≤ x) (h' : x ≤ max u 0) : |x| < η :=
    abs_lt.mpr ⟨by linarith, h'.trans_lt (max_lt (abs_lt.mp hu).2 (hm.trans hm'))⟩
  have hp {x : ℝ} (h : -m ≤ x) (h' : x ≤ u) :=
    hD x (hx h (h'.trans (le_max_left _ _))) (hs h)
  obtain ⟨v,hv,hv'⟩ := exists_hasDerivAt_eq_slope
    (f := fun x ↦ n * log (moment D a x b)) (f' := fun x ↦ n / a * drift D a x b) hh'
    (fun x h ↦ (regular_deriv D hn ha hb (hp h.1 h.2).1).continuousAt.continuousWithinAt)
    (fun x h ↦ regular_deriv D hn ha hb (hp h.1.le h.2.le).1)
  have hp' {x : ℝ} (h : -m ≤ x) (h' : x ≤ 0) :=
    hD x (hx h (h'.trans (le_max_right _ _))) (hs h)
  have hd {x : ℝ} (h : -m ≤ x) (h' : x ≤ 0) :=
    (regular_deriv D hn ha le_rfl (hp' h h').2.1).sub (regular_deriv D hn ha hb (hp' h h').1)
  obtain ⟨w,hw,hw'⟩ := exists_hasDerivAt_eq_slope
    (f := fun x ↦ n * log (moment D a x 1) - n * log (moment D a x b))
    (f' := fun x ↦ n / a * drift D a x 1 - n / a * drift D a x b) h₀
    (fun x h ↦ (hd h.1 h.2).continuousAt.continuousWithinAt) (fun x h ↦ hd h.1.le h.2.le)
  have hq := abs_le.mp (hp hv.1.le hv.2.le).2.2.1
  obtain ⟨hpb,hp₁,hw1,hw2,hw3⟩ := hp' hw.1.le hw.2.le
  refine ⟨drift D a v b, drift D a w 1 - drift D a w b, by linarith [hq.1],
    by linarith [hq.2], ?_, ?_, ?_⟩
  · rw [neg_sub]
    exact drift_gap D hn ha hb hb' (hs hw.1.le) hpb hp₁ hK hw3
  · linarith only [(abs_le.mp hw1).1,(abs_le.mp hw2).2]
  have hv'' := (eq_div_iff (sub_pos.mpr hh').ne').mp hv'
  have hw'' := (eq_div_iff (sub_pos.mpr h₀).ne').mp hw'
  have hN : 0 < sqrt (n : ℝ) := by positivity
  have hl : sqrt n * (b-1) * logShift D m (m+u) =
      (b-1) * ((∑ i, log (D i + u)) - ∑ i, log (D i + 0)) := by
    simp only [logShift, ← add_assoc, sub_add_cancel, add_zero, Finset.sum_sub_distrib]
    field_simp
  rw [gain, mul_assoc 2 (sqrt n * (b-1)), hl]
  simp only [objective_eq D hn]
  linarith only [hv'',hw'']

end Asymptotics.Endpoint.GEV.UnitFull

end
