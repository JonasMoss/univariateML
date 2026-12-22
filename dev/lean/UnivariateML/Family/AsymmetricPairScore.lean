module

public import UnivariateML.Family.AsymmetricLogisticPublic

set_option linter.style.header false

/-!
# Asymmetric logistic scores for two distinct log excesses

## Deviations
The general score identities assume distinct transformed observations and
a maximizing point of the transformed likelihood. The original special
case uses the ordered excesses one half and two.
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

/-- The standardized half-gap controls both responses independently of
the order of the two log excesses. -/
theorem general_pair_scores {A B : ℝ} {x : Fin 2 → ℝ} {p : ℝ × ℝ}
    (hne : x 0 ≠ x 1)
    (hp : p ∈ domain ∧ IsMaxOn (logLik (loss A B) x) domain p) :
    let u := min (x 0) (x 1)
    let v := max (x 0) (x 1)
    let k := p.2⁻¹
    let h := k * ((v - u) / 2)
    0 < h ∧ psi A B (k * (v - p.1)) = 1 / h ∧ psi A B (k * (u - p.1)) = -(1 / h) := by
  have hk : 0 < p.2⁻¹ := inv_pos.mpr hp.1.2
  have ordered {u v : ℝ} (huv : u < v)
      (hc : psi A B (p.2⁻¹ * (u - p.1)) + psi A B (p.2⁻¹ * (v - p.1)) = 0)
      (hs : ((u - p.1) * psi A B (p.2⁻¹ * (u - p.1)) - (p.2⁻¹)⁻¹) +
        ((v - p.1) * psi A B (p.2⁻¹ * (v - p.1)) - (p.2⁻¹)⁻¹) = 0) :
      let h := p.2⁻¹ * ((v - u) / 2)
      0 < h ∧ psi A B (p.2⁻¹ * (v - p.1)) = 1 / h ∧
        psi A B (p.2⁻¹ * (u - p.1)) = -(1 / h) := by
    have hh := mul_pos hk (half_pos (sub_pos.mpr huv))
    have he : psi A B (p.2⁻¹ * (v - p.1)) = 1 / (p.2⁻¹ * ((v - u) / 2)) := by
      rw [eq_div_iff hh.ne']
      have hi := mul_inv_cancel₀ hk.ne'
      linear_combination p.2⁻¹ / 2 * hs - (p.2⁻¹ * (u - p.1) / 2) * hc + hi
    refine ⟨hh, he, ?_⟩
    rwa [eq_neg_iff_add_eq_zero, ← he]
  obtain ⟨hc, hs⟩ := Score.scores (loss_deriv A B) hp
  simp only [Score.loc, Score.spread, Fin.sum_univ_two] at hc hs
  dsimp only
  rcases lt_or_gt_of_ne hne with h | h
  · rw [min_eq_left h.le, max_eq_right h.le]
    exact ordered h hc hs
  · rw [min_eq_right h.le, max_eq_left h.le]
    rw [add_comm] at hc hs
    exact ordered h hc hs

/-- Equal shapes force the midpoint. Otherwise recover location from
the less saturated response, using the actual low or high log excess. -/
theorem general_pair_location {A B h k c u v : ℝ} (ha : 0 < A) (hb : 0 < B)
    (hk : 0 < k) (hplus : psi A B (k * (v - c)) = 1 / h)
    (hminus : psi A B (k * (u - c)) = -(1 / h)) :
    if A = B then c = (u + v) / 2
    else if A < B then c = u - log ((B - 1 / h) / (A + 1 / h)) / k
    else c = v - log ((B + 1 / h) / (A - 1 / h)) / k := by
  have hp := (psi_log_odds ha hb hplus).2.2
  have hm := (psi_log_odds ha hb hminus).2.2
  rw [← sub_eq_add_neg, sub_neg_eq_add] at hm
  split_ifs with hs
  · subst B
    rw [← inv_div, log_inv, hp] at hm
    apply mul_left_cancel₀ hk.ne'
    linarith
  · rw [hm, mul_div_cancel_left₀ _ hk.ne']
    ring
  · rw [hp, mul_div_cancel_left₀ _ hk.ne']
    ring

end UnivariateML.AsymmetricLogistic
