module

public import UnivariateML.Family.GEV
import Mathlib.Tactic

/-!
# Held-scale GEV endpoint comparison

The upper endpoint of the written path strictly beats the entire reverse
branch. An explicit losing strip treats strictly supported fits near
shape minus one. `CX1GEVHeld.held_scale_crossing` adds the lower endpoint and
the transition, where the reverse fit and a fit of larger shape both maximize.
The number of other winners is not determined.
-/

@[expose] public section

open Set Real

namespace UnivariateML.W1GEV

private def path (r : ℝ) (i : Fin 4) : ℝ := if i = 0 then 0 else r

private theorem reverse_value (r m : ℝ) :
    GEV.logLik (path r) (-1) (m, 1) = 3 * r - 4 * m - 4 := by
  norm_num [GEV.logLik, GEV.supportArg, path, Fin.sum_univ_succ]
  ring

/-- At the upper endpoint of the held-scale transition, the feasible
positive-shape member `(μ, σ, ξ) = (0, 1, 1)` beats every feasible
reverse-exponential member. -/
theorem held_sigma_upper_endpoint :
    let x : Fin 4 → ℝ := fun i ↦ if i = 0 then 0 else 100
    (0, 1) ∈ GEV.domain x 1 ∧
    ∀ μ, (μ, 1) ∈ GEV.domain x (-1) →
      GEV.logLik x (-1) (μ, 1) < GEV.logLik x 1 (0, 1) := by
  change (0, 1) ∈ GEV.domain (path 100) 1 ∧ _
  constructor
  · refine ⟨one_pos, fun i ↦ ?_⟩
    simp only [show (1 : ℝ) ≠ -1 by norm_num, ite_false, GEV.supportArg, path, div_one]
    split <;> norm_num
  · intro m hm
    have h := hm.2 (1 : Fin 4)
    norm_num [GEV.supportArg, path] at h
    have hlog : log 101 ≤ 8 := by
      have hle := log_le_log (by norm_num : 0 < (101 : ℝ)) (show (101 : ℝ) ≤ 2 ^ (8 : ℕ) by norm_num)
      rw [log_pow] at hle
      norm_num at hle
      linarith [log_le_sub_one_of_pos (show (0 : ℝ) < 2 by norm_num)]
    change GEV.logLik (path 100) (-1) (m, 1) < GEV.logLik (path 100) 1 (0, 1)
    rw [reverse_value]
    norm_num [GEV.logLik, GEV.supportArg, path, Fin.sum_univ_succ, rpow_neg_one]
    linarith

private theorem near_contact_cell {a z : ℝ} (ha : 1 < a) (hz : 0 < z) :
    (a - 1) * log (z / a) - (z / a) ^ a + z ≤
      (a - 1) * ((1 - z / a) * log (z / a) + z / a) := by
  let u := z / a
  have ha0 : 0 < a := by linarith
  have hu : 0 < u := div_pos hz ha0
  have hpow : u + u * ((a - 1) * log u) ≤ u ^ a := by
    have ht := mul_le_mul_of_nonneg_left (add_one_le_exp ((a - 1) * log u)) hu.le
    have he : u ^ a = u * exp ((a - 1) * log u) := by
      rw [rpow_def_of_pos hu, show log u * a = log u + (a - 1) * log u by ring,
        exp_add, exp_log hu]
    rw [he]
    linarith [show u * (((a - 1) * log u) + 1) = u + u * ((a - 1) * log u) by ring]
  change (a - 1) * log u - u ^ a + z ≤ (a - 1) * ((1 - u) * log u + u)
  have hzu : z = a * u := by dsimp [u]; field_simp
  linarith [show (a - 1) * ((1 - u) * log u + u) =
    (a - 1) * log u - u * ((a - 1) * log u) + (a * u - u) by ring]

private theorem cell_bracket {a z : ℝ} (ha : 1 < a) (hz : 0 < z) :
    (1 - z / a) * log (z / a) + z / a ≤ z := by
  have ha0 : 0 < a := by linarith
  have hu : 0 < z / a := div_pos hz ha0
  have huz : z / a ≤ z := div_le_self hz.le (by linarith)
  have h : (1 - z / a) * log (z / a) ≤ 0 := by
    rcases le_total (z / a) 1 with h | h
    · exact mul_nonpos_of_nonneg_of_nonpos (sub_nonneg.mpr h) (log_nonpos hu.le h)
    · exact mul_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr h) (log_nonneg h)
  linarith

private theorem contact_bracket {a δ : ℝ} (ha : 1 < a) (hδ : 0 < δ)
    (hsmall : δ ≤ exp (-1000)) :
    (1 - δ / a) * log (δ / a) + δ / a ≤ -499 := by
  have hu : 0 < δ / a := div_pos hδ (by linarith)
  have he : δ / a ≤ exp (-1000) := (div_le_self hδ.le ha.le).trans hsmall
  have hlog := log_le_log hu he
  rw [log_exp] at hlog
  have hh : δ / a ≤ 1 / 2 := he.trans (by
    have hh := add_one_le_exp (1000 : ℝ)
    have he := exp_pos (1000 : ℝ)
    rw [exp_neg]
    exact (inv_le_iff_one_le_mul₀ he).mpr (by linarith))
  have hmul := mul_le_mul_of_nonneg_left hlog (show 0 ≤ 1 - δ / a by linarith)
  linarith

private theorem neg_value {r a δ : ℝ} (ha : 1 < a) :
    GEV.logLik (path r) (-1 / a) (r + δ - a, 1) =
      ((a - 1) * log ((r + δ) / a) - ((r + δ) / a) ^ a) +
        3 * ((a - 1) * log (δ / a) - (δ / a) ^ a) := by
  have ha0 : 0 < a := by linarith
  have hxi : (-1 : ℝ) / a ≠ 0 := div_ne_zero (by norm_num) ha0.ne'
  have hinv : (-1 : ℝ) / (-1 / a) = a := by field_simp
  have harg (y : ℝ) : GEV.supportArg (-1 / a) y (r + δ - a, 1) = (r + δ - y) / a := by
    simp only [GEV.supportArg, div_one]
    field_simp
    ring
  simp [GEV.logLik, hinv, harg, hxi, path, Fin.sum_univ_succ]
  ring

/-- At held scale one, every strictly supported negative-interior-shape
fit with upper endpoint within the given collar loses to the reverse
exponential. The collar holds uniformly over the written outlier path. -/
theorem held_sigma_contact_collar {r a δ : ℝ} (hr : r ∈ Icc 4 100) (ha : 1 < a)
    (hδ : 0 < δ) (hsmall : δ ≤ exp (-1000)) :
    let x : Fin 4 → ℝ := fun i ↦ if i = 0 then 0 else r
    GEV.logLik x (-1 / a) (r + δ - a, 1) < GEV.logLik x (-1) (r - 1, 1) := by
  intro x
  have hs : δ ≤ 1 := hsmall.trans (by rw [← exp_zero]; exact exp_le_exp.mpr (by norm_num))
  have hzr : 0 < r + δ := by linarith [hr.1]
  have h₁ := (near_contact_cell ha hzr).trans
    (mul_le_mul_of_nonneg_left (cell_bracket ha hzr) (sub_nonneg.mpr ha.le))
  have h₂ := (near_contact_cell ha hδ).trans
    (mul_le_mul_of_nonneg_left (contact_bracket ha hδ hsmall) (sub_nonneg.mpr ha.le))
  have hmul := mul_pos (sub_pos.mpr ha) (show 0 < (1000 : ℝ) by norm_num)
  change GEV.logLik (path r) (-1 / a) (r + δ - a, 1) <
    GEV.logLik (path r) (-1) (r - 1, 1)
  rw [reverse_value, neg_value ha]
  have hneg : (a - 1) * (r + δ) ≤ (a - 1) * 101 :=
    mul_le_mul_of_nonneg_left (by linarith [hr.2]) (sub_nonneg.mpr ha.le)
  linarith

/-- Uniform losing strip along the held-scale path, for all strictly
supported negative shapes sufficiently close to minus one. -/
theorem held_sigma_losing_strip {r a δ : ℝ} (hr : r ∈ Icc 4 100) (ha : 1 < a)
    (hstrip : a ≤ 1 + exp (-1000) / 100) (hδ : 0 < δ) :
    let x : Fin 4 → ℝ := fun i ↦ if i = 0 then 0 else r
    GEV.logLik x (-1 / a) (r + δ - a, 1) < GEV.logLik x (-1) (r - 1, 1) := by
  by_cases hsmall : δ ≤ exp (-1000)
  · exact held_sigma_contact_collar hr ha hδ hsmall
  have hδ' : exp (-1000) < δ := lt_of_not_ge hsmall
  have hexp : exp (-1000) ≤ 1 := by rw [← exp_zero]; exact exp_le_exp.mpr (by norm_num)
  have ha' : a - 1 ≤ 1 / 4 := by linarith
  have har : (a - 1) * r ≤ exp (-1000) := by
    calc
      _ ≤ (a - 1) * 100 := mul_le_mul_of_nonneg_left hr.2 (sub_nonneg.mpr ha.le)
      _ ≤ _ := by linarith
  have had : (a - 1) * δ ≤ δ / 4 := by
    linarith [mul_le_mul_of_nonneg_right ha' hδ.le]
  have hzr : 0 < r + δ := by linarith [hr.1]
  have h₁ := (near_contact_cell ha hzr).trans
    (mul_le_mul_of_nonneg_left (cell_bracket ha hzr) (sub_nonneg.mpr ha.le))
  have h₂ := (near_contact_cell ha hδ).trans
    (mul_le_mul_of_nonneg_left (cell_bracket ha hδ) (sub_nonneg.mpr ha.le))
  change GEV.logLik (path r) (-1 / a) (r + δ - a, 1) <
    GEV.logLik (path r) (-1) (r - 1, 1)
  rw [reverse_value, neg_value ha]
  linarith [show (a - 1) * (r + δ) = (a - 1) * r + (a - 1) * δ by ring]

end UnivariateML.W1GEV

end
