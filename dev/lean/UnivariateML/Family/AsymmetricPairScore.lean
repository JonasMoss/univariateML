module

public import UnivariateML.Family.AsymmetricLogisticPublic

set_option linter.style.header false

/-!
# Asymmetric logistic scores for a pair of reciprocal excesses

## Deviations
The excesses are exactly one half and two, in that order. The theorem
assumes a maximizing point of the transformed likelihood. It needs no
further condition on the held shapes to derive the score identities.
-/

@[expose] public section

namespace UnivariateML.AsymmetricLogistic

open Real LocationScale

/-- At the two log observations the responses are opposite, and the
spread equation determines their magnitude as the reciprocal of h. -/
theorem pair_scores {A B : ℝ} {p : ℝ × ℝ}
    (hp : p ∈ domain ∧ IsMaxOn (logLik (loss A B) ![-log 2, log 2]) domain p) :
    let h := p.2⁻¹ * log 2
    0 < h ∧ psi A B (h - p.2⁻¹ * p.1) = 1 / h ∧
      psi A B (-h - p.2⁻¹ * p.1) = -(1 / h) := by
  have hk : 0 < p.2⁻¹ := inv_pos.mpr hp.1.2
  have hl : 0 < log 2 := log_pos (by norm_num)
  have hh := mul_pos hk hl
  obtain ⟨hc, hs⟩ := Score.scores (loss_deriv A B) hp
  simp only [Score.loc, Score.spread, Fin.sum_univ_two, Matrix.cons_val_zero,
    Matrix.cons_val_one, mul_sub, mul_neg] at hc hs
  have he : psi A B (p.2⁻¹ * log 2 - p.2⁻¹ * p.1) = 1 / (p.2⁻¹ * log 2) := by
    rw [eq_div_iff hh.ne']
    have hi := mul_inv_cancel₀ hk.ne'
    linear_combination p.2⁻¹ / 2 * hs + (p.2⁻¹ * (log 2 + p.1) / 2) * hc + hi
  refine ⟨hh, he, ?_⟩
  rwa [eq_neg_iff_add_eq_zero, ← he]

/-- At any finite argument the response is interior and recovers the
argument via the logarithm of the odds. -/
theorem psi_log_odds {A B t r : ℝ} (ha : 0 < A) (hb : 0 < B) (hr : psi A B t = r) :
    -B < r ∧ r < A ∧ log ((B + r) / (A - r)) = t := by
  have hu : r < A := by
    rw [← hr, psi]
    exact sub_lt_self _ (by positivity)
  rw [psi_eq] at hr
  have pos : 0 < 1 + exp t := by positivity
  have he : B + r = exp t * (A - r) := by
    linear_combination -((div_eq_iff pos.ne').mp hr)
  have hl : 0 < B + r := he.symm ▸ mul_pos (exp_pos t) (sub_pos.mpr hu)
  exact ⟨by linarith, hu, by rw [(div_eq_iff (sub_pos.mpr hu).ne').mpr he, log_exp]⟩

/-- Recover location from the observation whose response is further from
saturation. Equal shapes give location zero by exact symmetry. -/
theorem pair_location {A B h k c : ℝ} (ha : 0 < A) (hb : 0 < B)
    (hk : 0 < k) (hh : h = k * log 2)
    (hplus : psi A B (h - k * c) = 1 / h) (hminus : psi A B (-h - k * c) = -(1 / h)) :
    if A = B then c = 0 else if A < B then c = -log 2 - log ((B - 1 / h) / (A + 1 / h)) / k
    else c = log 2 - log ((B + 1 / h) / (A - 1 / h)) / k := by
  have hp := (psi_log_odds ha hb hplus).2.2
  have hm := (psi_log_odds ha hb hminus).2.2
  rw [← sub_eq_add_neg, sub_neg_eq_add] at hm
  split_ifs with hs
  · subst B
    rw [← inv_div, log_inv, hp] at hm
    exact (mul_eq_zero.mp (show k * c = 0 by linarith)).resolve_left hk.ne'
  · rw [hm, hh]
    field_simp
    ring
  · rw [hp, hh]
    field_simp
    ring

end UnivariateML.AsymmetricLogistic
