module

public import Asymptotics.Families.GEVFullDefs
import all Asymptotics.Endpoint.GEVModel
import all Asymptotics.Families.GEVHeldChord

set_option linter.style.header false

/-!
# Exact scale profiling at a free GEV endpoint

For endpoint displacement u and exponent b, a candidate with distance
scale r has log product equal to the profile plus n (log t − t + 1).
Here t is the empirical mean of the b-th powers of the shifted gaps
divided by r to the power b. The correction vanishes only at t = 1.

## Deviations

The reduction applies in the negative shape chart with positive empirical
power moment and the stated support conditions. It includes exact contact
for shape −1. The maximization hypothesis uses the entire fitted domain.
-/

@[expose] public section

open Real Set

namespace Asymptotics.Endpoint.GEV.UnitFull

variable {n : ℕ} {a r b u d : ℝ}

private theorem term_change (ha : 0 < a) (hr : 0 < r) (hb : 1 ≤ b)
    (hd : 0 < d + u ∨ (d + u = 0 ∧ b = 1)) :
    UnitScale.term (r / b) d u b = UnitLocation.term a (d + u) 0 b +
      ((d+u)/a)^b - log ((r/a)^b) - ((d+u)/a)^b / ((r/a)^b) := by
  have hb0 := one_pos.trans_le hb
  have hl : (b-1) * log ((d+u)/r) = (b-1) * (log (d+u) - log r) := by
    rcases hd with h | ⟨_,h⟩
    · rw [log_div h.ne' hr.ne']
    simp [h]
  have hn : 0 ≤ d+u := hd.elim (fun h ↦ h.le) (fun h ↦ h.1.ge)
  rw [UnitScale.term, UnitLocation.term, UnitLocation.ratio, add_zero, add_zero,
    div_mul_cancel₀ _ hb0.ne',
    hl, log_div hr.ne' hb0.ne', log_rpow (div_pos hr ha), log_div hr.ne' ha.ne',
    ← div_rpow (div_nonneg hn ha.le) (div_pos hr ha).le, div_div_div_cancel_right₀ ha.ne']
  ring

theorem log_profile (D : Fin n → ℝ) (hn : 0 < n) (ha : 0 < a) (hr : 0 < r) (hb : 1 ≤ b)
    (hw : ∀ i, 0 < D i + u ∨ (D i + u = 0 ∧ b = 1)) (hpos : 0 < moment D a u b) :
    let t := moment D a u b / ((r/a)^b)
    log (fitLikelihood D (UnitScale.candidate (r / b) u b)) =
      objective D a u b + n * (log t - (t - 1)) := by
  have hh := rpow_pos_of_pos (div_pos hr ha) b
  have hsum : (∑ i, ((D i + u)/a)^b) = n * moment D a u b :=
    (mul_div_cancel₀ _ (by positivity : (n : ℝ) ≠ 0)).symm
  dsimp only
  rw [(UnitScale.log_product (div_pos hr (one_pos.trans_le hb)) hb D hw).2,
    log_div hpos.ne' hh.ne', objective]
  simp only [fun i ↦ term_change ha hr hb (hw i), Finset.sum_sub_distrib, Finset.sum_add_distrib,
    Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, ← Finset.sum_div, hsum]
  ring

/-- The profile is attained by a feasible candidate with this endpoint
and exponent, whether or not the endpoint is in contact. -/
theorem profile_attained (D : Fin n → ℝ) (hn : 0 < n) (ha : 0 < a) (hb : 1 ≤ b)
    (hw : ∀ i, 0 < D i + u ∨ (D i + u = 0 ∧ b = 1)) (hpos : 0 < moment D a u b) :
    ∃ p ∈ fitDomain, 0 < fitLikelihood D p ∧ log (fitLikelihood D p) = objective D a u b := by
  let r := a * (moment D a u b) ^ b⁻¹
  have hr : 0 < r := by unfold r; positivity
  have hb0 := one_pos.trans_le hb
  have he : (r/a)^b = moment D a u b := by
    rw [show r/a = (moment D a u b)^b⁻¹ from mul_div_cancel_left₀ _ ha.ne',
      rpow_inv_rpow hpos.le hb0.ne']
  refine ⟨UnitScale.candidate (r / b) u b, (UnitScale.candidate_mem (div_pos hr hb0) hb u).1,
    (UnitScale.log_product (div_pos hr hb0) hb D hw).1, ?_⟩
  simp [log_profile D hn ha hr hb hw hpos, he, hpos.ne']

theorem winner (D : Fin n → ℝ) (hn : 0 < n) (ha : 0 < a) (hr : 0 < r) (hb : 1 ≤ b)
    (hm : IsMaxOn (fitLikelihood D) fitDomain (UnitScale.candidate (r / b) u b))
    (hw : ∀ i, 0 < D i + u ∨ (D i + u = 0 ∧ b = 1)) (hpos : 0 < moment D a u b) :
    (r/a)^b = moment D a u b ∧
    ∀ x y : ℝ, 1 ≤ y → (∀ i, 0 < D i + x ∨ (D i + x = 0 ∧ y = 1)) →
      0 < moment D a x y → objective D a x y ≤ objective D a u b := by
  have hp := (UnitScale.log_product (div_pos hr (one_pos.trans_le hb)) hb D hw).1
  have cmp (x y : ℝ) (hy : 1 ≤ y) (hs : ∀ i, 0 < D i + x ∨ (D i + x = 0 ∧ y = 1))
      (h : 0 < moment D a x y) :
      objective D a x y ≤ log (fitLikelihood D (UnitScale.candidate (r / b) u b)) := by
    obtain ⟨p,hp',hp₁,he⟩ := profile_attained D hn ha hy hs h
    exact he.symm.trans_le (strictMonoOn_log.monotoneOn hp₁ hp (hm hp'))
  have he := log_profile D hn ha hr hb hw hpos
  have ht : (r/a)^b = moment D a u b := by
    by_contra h
    have h₁ := rpow_pos_of_pos (div_pos hr ha) b
    have h₂ := log_lt_sub_one_of_pos (div_pos hpos h₁)
      (fun heq ↦ h ((div_eq_one_iff_eq h₁.ne').mp heq).symm)
    have h₃ := mul_neg_of_pos_of_neg (by positivity : 0 < (n : ℝ)) (sub_neg.mpr h₂)
    exact (cmp u b hb hw hpos).not_gt (he.trans_lt (add_lt_of_neg_right _ h₃))
  simp only [ht, div_self hpos.ne', log_one, sub_self, mul_zero, add_zero] at he
  exact ⟨ht, fun x y hy hs h ↦ (cmp x y hy hs h).trans_eq he⟩

end Asymptotics.Endpoint.GEV.UnitFull

end
