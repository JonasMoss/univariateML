module

public import Asymptotics.Families.GEVUnitSmooth
import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false

/-!
# Moving the GEV endpoint at fixed physical scale

A single mean value identity compares each feasible likelihood with
contact. It separates the singular log shift and a regular power term.

## Deviations

The moving point has strictly positive clearance. Contact itself is
handled directly at exponent one.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.Endpoint.GEV.UnitScale

open Face UnitProfile

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {n : ℕ} {a b d e : ℝ}

variable {h m u η ε K : ℝ}

noncomputable def power (D : Fin n → ℝ) (a u b : ℝ) :=
  ∑ i, ((D i + u)/(a*b)) ^ b

noncomputable def gain (D : Fin n → ℝ) (a m u b : ℝ) :=
  2 * (objective D a u b - objective D a (-m) 1)

theorem power_deriv (D : Fin n → ℝ) (hn : 0 < n) (ha : 0 < a) (hb : 1 ≤ b)
    (u x : ℝ) :
    HasDerivAt (fun y ↦ power D a (y*u) b) (n / a * drift D a (x*u) b * u) x := by
  have hb' : 0 < b := by linarith
  have ht (i) : HasDerivAt (fun y ↦ ((D i + y*u)/(a*b)) ^ b)
      (((D i + x*u)/(a*b)) ^ (b-1) / a * u) x := by
    convert (((((hasDerivAt_id' x).mul_const u).const_add (D i)).div_const (a*b)).rpow_const
      (Or.inr hb)) using 1
    field_simp
  convert HasDerivAt.fun_sum (u := Finset.univ) (fun i _ ↦ ht i) using 1
  · rfl
  rw [drift, ← Finset.sum_mul, ← Finset.sum_div]
  field_simp

theorem contact_value (D : Fin n → ℝ) (m : ℝ) :
    objective D a (-m) 1 = objective D a 0 1 + n * m / a := by
  have he (i) : term a (D i) (-m) 1 = term a (D i) 0 1 + m/a := by
    simp [term]
    ring
  simp only [objective, he, Finset.sum_add_distrib, Finset.sum_const,
    Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, mul_div_assoc]

theorem shift_identity (D : Fin n → ℝ) (hn : 0 < n) (ha : 0 < a) (hb : 1 ≤ b)
    (hm : 0 < m) (hmin : ∀ i, m ≤ D i) (hh : 0 < m + u) :
    objective D a u b - objective D a 0 b =
      sqrt n * (b-1) * logShift D m (m+u) - (power D a u b - power D a 0 b) := by
  have hN : 0 < sqrt (n : ℝ) := by positivity
  rw [logShift, mul_assoc, mul_left_comm, mul_div_cancel₀ _ hN.ne',
    objective, objective, power, power]
  rw [Finset.mul_sum, ← Finset.sum_sub_distrib, ← Finset.sum_sub_distrib,
    ← Finset.sum_sub_distrib]
  apply Finset.sum_congr rfl
  intro i _
  have hd := hm.trans_le (hmin i)
  have hu : 0 < D i + u := by linarith [hmin i]
  have hb' : 0 < b := by linarith
  have hab := (mul_pos ha hb').ne'
  rw [term, term, add_zero, ← add_assoc, sub_add_cancel]
  rw [log_div hu.ne' hab, log_div hd.ne' hab]
  ring

theorem gain_identity (D : Fin n → ℝ) (hn : 0 < n) (ha : 0 < a) (hb : 1 ≤ b)
    (hm : 0 < m) (hmin : ∀ i, m ≤ D i) (hh : 0 < m + u) (hu : |u| < η)
    (hD : ∀ y : ℝ, |y| < η → (∀ i, 0 ≤ D i + y) →
      |drift D a y b - 1| ≤ ε ∧ drift D a y b ≤ 1 + (b-1) * K) :
    ∃ q : ℝ, |q - 1| ≤ ε ∧ q ≤ 1 + (b-1) * K ∧
      gain D a m u b = 2 * (objective D a 0 b - objective D a 0 1) +
        2 * (sqrt n * (b-1)) * logShift D m (m+u) -
        2 * (n / a) * (q * (m+u) + (1-q) * m) := by
  obtain ⟨x,hx,he⟩ := exists_hasDerivAt_eq_slope
    (f := fun y ↦ power D a (y*u) b) (f' := fun y ↦ n / a * drift D a (y*u) b * u)
    zero_lt_one (fun y _ ↦ (power_deriv D hn ha hb u y).continuousAt.continuousWithinAt)
    (fun y _ ↦ power_deriv D hn ha hb u y)
  rw [one_mul, zero_mul, sub_zero, div_one] at he
  have hl : |x*u| < η := by
    rw [abs_mul, abs_of_pos hx.1]
    exact (mul_le_of_le_one_left (abs_nonneg _) hx.2.le).trans_lt hu
  have hs (i) : 0 ≤ D i + x*u := by
    nlinarith only [mul_pos hx.1 hh, mul_pos (sub_pos.mpr hx.2) hm, hmin i]
  obtain ⟨h1,h2⟩ := hD _ hl hs
  refine ⟨_,h1,h2,?_⟩
  rw [gain, contact_value D]
  have H := shift_identity D hn ha hb hm hmin hh
  rw [← he] at H
  rw [mul_div_right_comm (n : ℝ) m a]
  linarith only [H]

end Asymptotics.Endpoint.GEV.UnitScale

end
