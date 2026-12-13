module

public import UnivariateML.Generic.EvenExpansion
public import Mathlib.Analysis.SpecialFunctions.Gamma.Digamma
public import Mathlib.NumberTheory.Bernoulli
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Reciprocal digamma at the sector vertex

## Deviations

The main library takes the even-order Stirling estimate and holomorphy
as explicit inputs. Vendor/stirling supplies both in a separate Lean 4.36
build. This module gives the scalar factorial expansion at all orders.
Substitution of a varying analytic factor is a separate problem.
-/

@[expose] public section

namespace UnivariateML.DigammaExpansion
open Real FlatExpansion
open scoped Nat

noncomputable section

def U (s : ℂ) : ℂ := Complex.log s⁻¹ - Complex.digamma s⁻¹

def coeff (j : ℕ) : ℂ :=
  if j = 0 then 0 else if j = 1 then 1 / 2 else
  if j % 2 = 0 then (bernoulli j : ℂ) / j else 0

private theorem odd (j : ℕ) (hj : 1 ≤ j) : coeff (2 * j + 1) = 0 := by
  simp only [coeff, ite_eq_right (show 2 * j + 1 ≠ 0 by omega),
    ite_eq_right (show 2 * j + 1 ≠ 1 by omega), ite_eq_right (show (2 * j + 1) % 2 ≠ 0 by omega)]

private theorem even (j : ℕ) (hj : 1 ≤ j) :
    coeff (2 * j) = (bernoulli (2 * j) : ℂ) / (2 * j : ℂ) := by
  simp only [coeff, ite_eq_right (show 2 * j ≠ 0 by omega),
    ite_eq_right (show 2 * j ≠ 1 by omega), ite_eq_left (show (2 * j) % 2 = 0 by omega)]
  push_cast
  rfl

private theorem partial_sum (s : ℂ) {n : ℕ} (hn : 1 ≤ n) :
    ∑ j ∈ Finset.range (2 * n), coeff j * s ^ j =
      (2 * s⁻¹)⁻¹ + ∑ j ∈ Finset.Ico 1 n,
        (bernoulli (2 * j) : ℂ) / ((2 * j : ℂ) * (s⁻¹) ^ (2 * j)) := by
  induction n, hn using Nat.le_induction with
  | base =>
    norm_num [Finset.sum_range_succ, coeff, mul_inv]
    ring
  | succ n hn ih =>
    rw [show 2 * (n + 1) = 2 * n + 1 + 1 by omega, Finset.sum_range_succ,
      Finset.sum_range_succ, odd n hn, zero_mul, add_zero, ih, even n hn,
      Finset.sum_Ico_succ_top hn, ← add_assoc]
    simp only [div_eq_mul_inv, mul_inv, inv_pow, inv_inv, mul_assoc]

/-- Bound before filling in odd orders. The first omitted degree is 2n. -/
def EvenBound : Prop :=
  ∀ {n : ℕ}, 1 ≤ n → ∀ {z : ℂ} {δ : ℝ}, 0 < δ → |z.arg| ≤ π - δ → z ≠ 0 →
    ‖Complex.log z - Complex.digamma z - (2 * z)⁻¹ -
      ∑ j ∈ Finset.Ico 1 n, (bernoulli (2 * j) : ℂ) / ((2 * j : ℂ) * z ^ (2 * j))‖ ≤
    (4 / sin (δ / 2)) * (sin (δ / 2))⁻¹ ^ (2 * n) * (2 * n)! * ‖z⁻¹‖ ^ (2 * n)

/-- The factorial estimate at every order, uniform on a closed sector. -/
theorem all_orders (he : EvenBound) {s : ℂ} {δ : ℝ}
    (hδ : 0 < δ) (hs : |s.arg| ≤ π - δ) (hs₀ : s ≠ 0) (hr : ‖s‖ ≤ 1) (k : ℕ) :
    let A := (sin (δ / 2))⁻¹
    let C := 4 / sin (δ / 2)
    ‖U s - ∑ j ∈ Finset.range k, coeff j * s ^ j‖ ≤
      evenConstant coeff C A * (2 * A) ^ k * k ! * ‖s‖ ^ k := by
  intro A C
  have hsin : 0 < sin (δ / 2) := sin_pos_of_pos_of_lt_pi (by positivity)
    (by linarith [abs_nonneg s.arg, pi_pos])
  have hA : 1 ≤ A := (one_le_inv₀ hsin).mpr (sin_le_one _)
  refine even_orders hr (show 0 ≤ C by unfold C; positivity) hA odd ?_ k
  intro n hn
  have h := he hn hδ (z := s⁻¹) (by rwa [Complex.abs_arg_inv]) (inv_ne_zero hs₀)
  rw [partial_sum s hn, U, ← sub_sub]
  rw [inv_inv] at h
  exact h

/-- Any sector of half-angle strictly between π/2 and π suffices. -/
theorem expansion (he : EvenBound)
    (hd : ∀ s : ℂ, s⁻¹ ∈ Complex.slitPlane → DifferentiableAt ℂ U s)
    {a : ℝ} (ha : 1 < a) (ha' : a < 2) : Expansion U := by
  let δ := π - a * (π / 2)
  have hδ : 0 < δ := by unfold δ; nlinarith [pi_pos]
  have hsin : 0 < sin (δ / 2) := sin_pos_of_pos_of_lt_pi (by positivity)
    (by unfold δ; nlinarith [pi_pos])
  let A := (sin (δ / 2))⁻¹
  let C := 4 / sin (δ / 2)
  have hA : 0 < A := inv_pos.mpr hsin
  have hC : 0 ≤ C := by unfold C; positivity
  have hs {s : ℂ} (h : s ∈ sector a 1) : |s.arg| ≤ π - δ := by
    unfold δ
    rw [sub_sub_cancel]
    exact h.2.2.le
  refine of_sector (r := 1) (a := a) (ε := 1) (coeff := coeff)
    (C := evenConstant coeff C A) (A := 2 * A)
    one_pos (by linarith) ha'.le (by simpa) one_pos
    (by unfold evenConstant; positivity) (by positivity) ?_ ?_
  · intro s h
    apply hd
    refine Complex.mem_slitPlane_iff_arg.mpr ⟨?_, inv_ne_zero h.1⟩
    have hlt : |s⁻¹.arg| < π := by rw [Complex.abs_arg_inv]; linarith [hs h]
    exact (abs_lt.mp hlt).2.ne
  · intro s h k
    simp only [pow_one]
    exact all_orders he hδ (hs h) h.1 h.2.1.le k

end
end UnivariateML.DigammaExpansion
