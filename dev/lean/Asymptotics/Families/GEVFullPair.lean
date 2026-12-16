module

public import Asymptotics.Endpoint.GEVModel

set_option linter.style.header false

/-!
# The sharp GEV pair bound

The standardized tail inequalities applied to the ratio of the two
exponential transforms control the likelihood times squared distance.
At equal counts the reverse-exponential boundary attains the bound.

## Deviations

We prove attainment for two distinct observations. Uniqueness and
the extension to tied samples of arbitrary size are not needed.
-/

@[expose] public section

open Real Set

namespace Asymptotics.Endpoint.GEV.UnitFull

variable {x y z w ξ s t : ℝ}

private theorem envelope (hs : 0 ≤ s) (ht : 0 ≤ t) :
    (s-t)^2 * exp (-s) * exp (-t) ≤ 4 * exp (-2) := by
  have he : s+t ≤ 2 * exp ((s+t)/2-1) := by
    linarith [add_one_le_exp ((s+t)/2-1)]
  have h : (s-t)^2 ≤ (2 * exp ((s+t)/2-1))^2 :=
    (show (s-t)^2 ≤ (s+t)^2 by nlinarith).trans
      (pow_le_pow_left₀ (by positivity) he 2)
  refine (mul_le_mul_of_nonneg_right
    (mul_le_mul_of_nonneg_right h (exp_pos _).le) (exp_pos _).le).trans_eq ?_
  rw [mul_pow, sq (exp _), mul_assoc, mul_assoc, ← exp_add, ← exp_add, ← exp_add]
  ring_nf

private theorem shape_bound (hs : 0 < s) (ht : 0 < t) (hξ : ξ ≠ 0)
    (hl : -1 ≤ ξ) (hu : ξ ≤ 1)
    (hz : s ^ (-ξ) = 1 + ξ * z) (hw : t ^ (-ξ) = 1 + ξ * w) :
    (z-w)^2 * (s^(1+ξ) * exp (-s)) * (t^(1+ξ) * exp (-t)) ≤ 4 * exp (-2) := by
  have h := standardized_tail_bound (div_pos hs ht) hl hu hξ
  rw [← mul_assoc] at h
  have hr := le_of_mul_le_mul_right h (exp_pos _)
  have hzw : (((s/t)^(-ξ)-1)/ξ) = (z-w)/t^(-ξ) := by
    rw [div_rpow hs.le ht.le, hz]
    have ht' := rpow_pos_of_pos ht (-ξ)
    field_simp
    rw [hw]
    ring
  rw [hzw, div_rpow hs.le ht.le] at hr
  have hp : (t^(-ξ))^2 * (t^(1+ξ))^2 = t^2 := by
    rw [← mul_pow, ← rpow_add ht, show -ξ + (1+ξ) = 1 by ring, rpow_one]
  refine le_trans ?_ (envelope hs.le ht.le)
  rw [mul_assoc, mul_mul_mul_comm, ← mul_assoc, ← mul_assoc, ← mul_assoc]
  apply mul_le_mul_of_nonneg_right _ (exp_pos _).le
  apply mul_le_mul_of_nonneg_right _ (exp_pos _).le
  have ht' := rpow_pos_of_pos ht (-ξ)
  have ht'' := rpow_pos_of_pos ht (1+ξ)
  calc
    _ = ((z-w)/t^(-ξ))^2 * (s^(1+ξ)/t^(1+ξ)) * (t^(-ξ))^2 * (t^(1+ξ))^2 := by
      field_simp
    _ ≤ (1-s/t)^2 * (t^(-ξ))^2 * (t^(1+ξ))^2 := by gcongr
    _ = _ := by rw [mul_assoc, hp, ← mul_pow]; field_simp; ring

private theorem gumbel_bound (z w : ℝ) :
    (z-w)^2 * exp (-z-exp (-z)) * exp (-w-exp (-w)) ≤ 4 * exp (-2) := by
  have h := standardized_gumbel_tail_bound (z-w)
  rw [← mul_assoc] at h
  have hr := le_of_mul_le_mul_right h (exp_pos _)
  rw [neg_sub, ← neg_sub_neg z w, exp_sub] at hr
  refine le_trans ?_ (envelope (exp_pos (-z)).le (exp_pos (-w)).le)
  rw [sub_eq_add_neg (-z), sub_eq_add_neg (-w), exp_add, exp_add,
    mul_assoc, mul_mul_mul_comm, ← mul_assoc, ← mul_assoc, ← mul_assoc]
  apply mul_le_mul_of_nonneg_right _ (exp_pos _).le
  apply mul_le_mul_of_nonneg_right _ (exp_pos _).le
  calc
    _ = ((z-w)^2 * (exp (-z)/exp (-w))) * exp (-w)^2 := by field_simp
    _ ≤ (1-exp (-z)/exp (-w))^2 * exp (-w)^2 := by gcongr
    _ = _ := by rw [← mul_pow]; field_simp; ring


private theorem reverse_density {p : Param} (hξ : p.2.2 = -1)
    (hz : 1 - (-x - p.1) / p.2.1 ≥ 0) :
    density x p = exp (-(1 - (-x-p.1)/p.2.1)) / p.2.1 := by
  unfold density
  simp only [hξ, neg_one_mul, ← sub_eq_add_neg]
  split
  · norm_num at *
  split
  · norm_num
  rw [show 1 - (-x-p.1)/p.2.1 = 0 by linarith]
  norm_num

private theorem transformed {p : Param} (hξ : p.2.2 ≠ 0)
    (hb : 0 < 1 + p.2.2 * ((-x - p.1) / p.2.1)) :
    ∃ t : ℝ, 0 < t ∧ t^(-p.2.2) = 1 + p.2.2 * ((-x-p.1)/p.2.1) ∧
      density x p = t^(1+p.2.2) * exp (-t) / p.2.1 := by
  refine ⟨(1 + p.2.2 * ((-x-p.1)/p.2.1))^(-1/p.2.2), rpow_pos_of_pos hb _, ?_, ?_⟩
  · rw [← rpow_mul hb.le, show (-1/p.2.2)*(-p.2.2) = 1 by field_simp, rpow_one]
  simp only [density, ite_eq_right hξ, ite_eq_left hb, ← rpow_mul hb.le]
  rw [show (-1/p.2.2)*(1+p.2.2) = -1-1/p.2.2 by field_simp; ring]

/-- The all-free bound on the product for two observations, including contact. -/
theorem pair_bound {p : Param} (hp : p ∈ fitDomain) (x y : ℝ) :
    (x-y)^2 * density x p * density y p ≤ 4 * exp (-2) := by
  have hs : 0 < p.2.1 := hp.1
  let z := (-x-p.1)/p.2.1
  let w := (-y-p.1)/p.2.1
  have combine (u v : ℝ) : (x-y)^2 * (u/p.2.1) * (v/p.2.1) = (z-w)^2 * u * v := by
    unfold z w
    field_simp
    ring
  by_cases hξ : p.2.2 = 0
  · simp only [density, ite_eq_left hξ, combine]
    exact gumbel_bound z w
  have he (d : ℝ) (hd : density d p ≠ 0) :
      0 < 1+p.2.2*((-d-p.1)/p.2.1) ∨
        (p.2.2 = -1 ∧ 1+p.2.2*((-d-p.1)/p.2.1) = 0) := by
    by_contra! hn
    exact hd (by simp only [density, ite_eq_right hξ, ite_eq_right (not_lt.mpr hn.1),
      ite_eq_right (show ¬ (_ ∧ _) from fun h ↦ hn.2 h.1 h.2)])
  by_cases hx : density x p = 0
  · rw [hx, mul_zero, zero_mul]; positivity
  by_cases hy : density y p = 0
  · rw [hy, mul_zero]; positivity
  have hz := he x hx
  have hw := he y hy
  by_cases h : p.2.2 = -1
  · rw [h] at hz hw
    have h1 : 0 ≤ 1-z := by unfold z; rcases hz with hz | ⟨_,hz⟩ <;> linarith
    have h2 : 0 ≤ 1-w := by unfold w; rcases hw with hw | ⟨_,hw⟩ <;> linarith
    rw [reverse_density h h1, reverse_density h h2, combine,
      show (z-w)^2 = ((1-z)-(1-w))^2 by ring]
    exact envelope h1 h2
  obtain ⟨s,hsp,hz',hex⟩ := transformed hξ (hz.resolve_right (fun q ↦ h q.1))
  obtain ⟨t,htp,hw',hey⟩ := transformed hξ (hw.resolve_right (fun q ↦ h q.1))
  rw [hex, hey, combine]
  exact shape_bound hsp htp hξ hp.2.1 hp.2.2 hz' hw'


private theorem pair_sharp (h : x < y) :
    ∃ p ∈ fitDomain, (x-y)^2 * density x p * density y p = 4 * exp (-2) := by
  let p : Param := (-(x+y)/2, (y-x)/2, -1)
  have hs : 0 < (y-x)/2 := by linarith
  have hξ : p.2.2 = -1 := rfl
  have hx : 1 - (-x-p.1)/p.2.1 = 0 := by
    change 1 - (-x - -(x+y)/2) / ((y-x)/2) = 0
    field_simp
    ring
  have hy : 1 - (-y-p.1)/p.2.1 = 2 := by
    change 1 - (-y - -(x+y)/2) / ((y-x)/2) = 2
    field_simp
    ring
  refine ⟨p, ⟨hs, le_rfl, by rw [hξ]; norm_num⟩, ?_⟩
  rw [reverse_density hξ hx.ge, reverse_density hξ (hy.symm ▸ (by norm_num : (0 : ℝ) ≤ 2)),
    hx, hy, neg_zero, exp_zero]
  dsimp only [p]
  field_simp
  ring

/-- The reverse-exponential fit attains the global product bound
on every two-observation sample without ties. -/
theorem pair_attained (D : Fin 2 → ℝ) (hd : Function.Injective D) :
    ∃ p ∈ fitDomain, IsMaxOn (fitLikelihood D) fitDomain p := by
  have h : D 0 ≠ D 1 := hd.ne (by decide)
  have he : ∃ p ∈ fitDomain, (D 0-D 1)^2 * density (D 0) p * density (D 1) p =
      4 * exp (-2) := by
    rcases h.lt_or_gt with h | h
    · exact pair_sharp h
    obtain ⟨p,hp,hq⟩ := pair_sharp h
    exact ⟨p,hp,by rw [sub_sq_comm, mul_right_comm]; exact hq⟩
  obtain ⟨p,hp,hq⟩ := he
  refine ⟨p,hp,?_⟩
  intro q hq'
  simp only [fitLikelihood, Fin.prod_univ_two]
  apply le_of_mul_le_mul_left _ (sq_pos_of_ne_zero (sub_ne_zero.mpr h))
  rw [← mul_assoc, ← mul_assoc, hq]
  exact pair_bound hq' _ _

end Asymptotics.Endpoint.GEV.UnitFull

end
