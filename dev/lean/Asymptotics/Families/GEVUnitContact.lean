module

public import Asymptotics.Families.GEVHeldChord
import all Asymptotics.Endpoint.GEVModel
import all Asymptotics.Families.GEVHeldChord

set_option linter.style.header false

/-!
# Contact at the lower GEV shape bound

Varying the location alone preserves the fitted scale and shape. For
negative fitted shape a positive product has either exact contact or
an interior endpoint satisfying a scalar score equation.

## Deviations

The product uses the closed density at shape −1. These deterministic
statements require a positive winning product and a free location.
They apply with either fixed or estimated scale.
-/

@[expose] public section

open Real Filter Topology Set

namespace Asymptotics.Endpoint.GEV.UnitScale

variable {n : ℕ} {a b u m d : ℝ}

noncomputable def candidate (a u b : ℝ) : Param := (u - a*b, a, -1/b)

noncomputable def term (a d u b : ℝ) : ℝ :=
  -log a + (b-1) * log ((d+u)/(a*b)) - ((d+u)/(a*b)) ^ b

noncomputable def drift (D : Fin n → ℝ) (a u b : ℝ) : ℝ :=
  (∑ i, ((D i+u)/(a*b)) ^ (b-1)) / n

theorem candidate_mem (ha : 0 < a) (hb : 1 ≤ b) (u : ℝ) :
    candidate a u b ∈ heldScaleDomain a 1 := by
  have hb' : 0 < b := by linarith
  refine ⟨⟨ha, (le_div_iff₀ hb').mpr ?_, (div_le_iff₀ hb').mpr ?_⟩, (div_one a).symm⟩ <;>
    linarith

theorem candidate_chart {p : Param} (_hp : p.2.2 < 0) :
    candidate p.2.1 (chart p).1 (chart p).2.2 = p := by
  simp only [candidate, chart]
  apply Prod.ext
  · dsimp
    field_simp
    ring
  exact Prod.ext rfl (by dsimp; field_simp)

theorem density_formula (ha : 0 < a) (hb : 1 ≤ b) (d u : ℝ) :
    density d (candidate a u b) =
      if 0 < d + u ∨ (d+u = 0 ∧ b = 1) then exp (term a d u b) else 0 := by
  have hb' : 0 < b := by linarith
  have hab := mul_pos ha hb'
  have he : 1 + (-1/b) * ((-d-(u-a*b))/a) = (d+u)/(a*b) := by field_simp; ring
  have hn : -1/b ≠ 0 := by positivity
  have heq : -1/b = -1 ↔ b = 1 := by rw [div_eq_iff hb'.ne']; constructor <;> intro h <;> linarith
  simp only [density, candidate, ite_eq_right hn, he, heq,
    show -1-1/(-1/b) = b-1 by field_simp; ring,
    show -1/(-1/b) = b by field_simp]
  rcases lt_trichotomy 0 (d+u) with h | h | h
  · have hx := div_pos h hab
    rw [ite_eq_left hx, ite_eq_left (Or.inl h), term, exp_sub, exp_add, exp_neg,
      mul_comm (b-1), ← rpow_def_of_pos hx, exp_neg, exp_log ha]
    ring
  · rw [← h, zero_div]
    by_cases hh : b = 1
    · simp [hh, term, ← h, exp_neg, exp_log ha]
    simp [hh]
  · have hx := div_neg_of_neg_of_pos h hab
    simp [not_lt.mpr hx.le, hx.ne, not_lt.mpr h.le, h.ne]

theorem term_derivative (ha : 0 < a) (hb : 1 ≤ b) (hd : 0 < d + u) :
    HasDerivAt (fun x ↦ term a d x b)
      ((b-1)*(d+u)⁻¹ - ((d+u)/(a*b)) ^ (b-1)/a) u := by
  have hb' : 0 < b := by linarith
  have hx := div_pos hd (mul_pos ha hb')
  have hr := ((hasDerivAt_id' u).const_add d).div_const (a*b)
  convert ((((hr.log hx.ne').const_mul (b-1)).const_add (-log a)).sub
    (hr.rpow_const (Or.inr hb))) using 1
  · rfl
  field_simp


theorem log_product (ha : 0 < a) (hb : 1 ≤ b) (D : Fin n → ℝ)
    (h : ∀ i, 0 < D i + u ∨ (D i + u = 0 ∧ b = 1)) :
    0 < fitLikelihood D (candidate a u b) ∧
    log (fitLikelihood D (candidate a u b)) = ∑ i, term a (D i) u b := by
  have he : fitLikelihood D (candidate a u b) = exp (∑ i, term a (D i) u b) := by
    rw [exp_sum]
    exact Finset.prod_congr rfl fun i _ ↦ (density_formula ha hb _ _).trans (ite_eq_left (h i))
  rw [he, log_exp]
  exact ⟨exp_pos _, rfl⟩

theorem interior_score (hn : 0 < n) (ha : 0 < a) (hb : 1 ≤ b) (D : Fin n → ℝ)
    (hu : ∀ i, 0 < D i + u)
    (hm : ∀ x, fitLikelihood D (candidate a x b) ≤ fitLikelihood D (candidate a u b)) :
    (b-1) * (∑ i, (D i+u)⁻¹) = n / a * drift D a u b := by
  have hloc : IsLocalMax (fun x ↦ ∑ i, term a (D i) x b) u := by
    have ht (i) : ∀ᶠ x in 𝓝 u, 0 < D i+x :=
      (continuousAt_const.add continuousAt_id).eventually (Ioi_mem_nhds (hu i))
    filter_upwards [eventually_all.mpr ht] with x hx
    obtain ⟨hp, he⟩ := log_product ha hb D (fun i ↦ Or.inl (hx i))
    obtain ⟨hp', he'⟩ := log_product ha hb D (fun i ↦ Or.inl (hu i))
    rw [← he, ← he']
    exact strictMonoOn_log.monotoneOn hp hp' (hm x)
  have hz := hloc.hasDerivAt_eq_zero
    (HasDerivAt.fun_sum (fun i _ ↦ term_derivative ha hb (hu i)))
  rw [Finset.sum_sub_distrib, ← Finset.mul_sum, ← Finset.sum_div] at hz
  rw [sub_eq_zero.mp hz, drift]
  field_simp

/-- The zero-clearance case is equivalent to exact selection of the bound.
The score is evaluated in physical scale. -/
theorem contact_or_score (hn : 0 < n) (ha : 0 < a) (hb : 1 ≤ b) (D : Fin n → ℝ)
    (hmin : ∀ i, m ≤ D i) (hj : ∃ j, D j = m)
    (hp : 0 < fitLikelihood D (candidate a u b))
    (hm : ∀ x, fitLikelihood D (candidate a x b) ≤ fitLikelihood D (candidate a u b)) :
    (m+u = 0 ∧ b = 1) ∨ (0 < m+u ∧ 1 < b ∧
      (b-1) * (∑ i, (D i - m + (m+u))⁻¹) = n / a * drift D a u b) := by
  obtain ⟨j,hj⟩ := hj
  have hs : 0 < m+u ∨ (m+u = 0 ∧ b = 1) := by
    by_contra h
    apply hp.ne'
    apply Finset.prod_eq_zero (Finset.mem_univ j)
    rw [density_formula ha hb, hj, ite_eq_right h]
  rcases hs with hs | hs
  · have he := interior_score hn ha hb D (fun i ↦ by linarith [hmin i]) hm
    refine Or.inr ⟨hs, lt_of_le_of_ne hb ?_, by simpa only [← add_assoc, sub_add_cancel] using he⟩
    rintro rfl
    have hf : (0 : ℝ) = n / a := by simpa [drift, (show (n : ℝ) ≠ 0 by positivity)] using he
    exact (show 0 < (n : ℝ) / a by positivity).ne hf
  exact Or.inl hs

end Asymptotics.Endpoint.GEV.UnitScale

end
