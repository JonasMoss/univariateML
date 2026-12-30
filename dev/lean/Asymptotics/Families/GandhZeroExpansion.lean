module

public import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Ring

/-!
# Quadratic expansion with a moving lognormal endpoint

Use the fractional changes u of the distance to the endpoint and v of
the scale. For small changes Taylor expansion applies in both directions.
If u is large or nearly −1, completing the square gives a global one-sided
estimate with the same cubic bound. Only the trial point needs two sides.

## Deviations

The estimate assumes a scale change of at most one half. It holds for
both orientations of the one-sided model.
-/

@[expose] public section

open Real

namespace Asymptotics.GandhZeroExpansion

noncomputable section

def gain (g z u v : ℝ) :=
  -(1 + z/g) * log (1+u) + (z/g) * log (1+v) -
    (g⁻¹)^2 * (log (1+u) - log (1+v))^2 / 2

def linear (g z u v : ℝ) := -(1 + z/g)*u + z/g*v

def quadratic (g z u v : ℝ) := (g⁻¹)^2 * (u-v)^2 - (1 + z/g)*u^2 + z/g*v^2

def cost (g z : ℝ) := 100 * (1 + g^2 + z^2 + (g⁻¹)^2)

variable {g z u v w : ℝ}

private theorem log_bounds (hu : |u| ≤ w) (hw : w ≤ 1 / 2) :
    |log (1+u) - u| ≤ 2 * w^2 ∧ |log (1+u) - u + u^2/2| ≤ 2 * w^3 ∧
      |log (1+u)| ≤ 2 * w := by
  have hb (n : ℕ) : |(∑ i ∈ Finset.range n, (-u) ^ (i + 1) / (i + 1)) +
      log (1 - -u)| ≤ 2 * w^(n + 1) := by
    have hn : |-u| < 1 := by rw [abs_neg]; linarith
    apply (abs_log_sub_add_sum_range_le hn n).trans
    rw [div_le_iff₀ (sub_pos.mpr hn),abs_neg]
    have hl : 0 ≤ w := (abs_nonneg _).trans hu
    linarith [pow_le_pow_left₀ (abs_nonneg _) hu (n+1),
      mul_le_mul_of_nonneg_left (show |u| ≤ 1 / 2 by linarith) (pow_nonneg hl (n+1))]
  have h1 : |log (1+u) - u| ≤ 2 * w^2 := by
    simpa [Finset.sum_range_succ,sub_eq_add_neg,add_comm] using hb 1
  have h2 := hb 2
  norm_num [Finset.sum_range_succ] at h2
  refine ⟨h1,?_,?_⟩
  · rw [show log (1+u) - u + u^2/2 = -u + u^2/2 + log (1+u) by ring]
    exact h2
  · have h0 := (abs_nonneg _).trans hu
    exact abs_le.mpr ⟨by nlinarith [(abs_le.mp h1).1, (abs_le.mp hu).1],
      by nlinarith [(abs_le.mp h1).2, (abs_le.mp hu).2]⟩

private theorem sq_bound (hu : |u| ≤ w) (hv : |v| ≤ w) (hw : w ≤ 1 / 2) :
    |(log (1+u) - log (1+v))^2 - (u-v)^2| ≤ 24*w^3 := by
  obtain ⟨hu1,_,hu2⟩ := log_bounds hu hw
  obtain ⟨hv1,_,hv2⟩ := log_bounds hv hw
  rw [sq_sub_sq,abs_mul]
  have ha : |(log (1+u) - log (1+v)) - (u-v)| ≤ 4*w^2 := by
    rw [show (log (1+u) - log (1+v)) - (u-v) =
      (log (1+u) - u) - (log (1+v) - v) by ring]
    linarith [abs_sub (log (1+u) - u) (log (1+v) - v)]
  have hb : |(log (1+u) - log (1+v)) + (u-v)| ≤ 6*w := by
    linarith [abs_add_le (log (1+u) - log (1+v)) (u-v),
      abs_sub (log (1+u)) (log (1+v)),abs_sub u v]
  rw [show 24*w^3 = (6*w)*(4*w^2) by ring]
  exact mul_le_mul hb ha (abs_nonneg _) ((abs_nonneg _).trans hb)

private theorem coeff (g z : ℝ) : |z/g| ≤ z^2 + (g⁻¹)^2 := by
  rw [div_eq_mul_inv,abs_mul]
  nlinarith [sq_nonneg (|z| - |g⁻¹|),sq_abs z,sq_abs (g⁻¹)]

theorem small (hu : |u| ≤ w) (hv : |v| ≤ w) (hw : w ≤ 1 / 2) :
    |gain g z u v - linear g z u v + quadratic g z u v/2| ≤ cost g z * w^3 := by
  have h0 := (abs_nonneg _).trans hu
  have hu1 := (log_bounds hu hw).2.1
  have hv1 := (log_bounds hv hw).2.1
  let A := -(1 + z/g) * (log (1+u) - u + u^2/2)
  let B := z/g * (log (1+v) - v + v^2/2)
  let C := (g⁻¹)^2 / 2 * ((log (1+u) - log (1+v))^2 - (u-v)^2)
  have he : gain g z u v - linear g z u v + quadratic g z u v/2 = A + B - C := by
    unfold gain linear quadratic A B C
    ring
  have ha : |A| ≤ (1+|z/g|) * (2*w^3) := by
    unfold A
    rw [abs_mul,abs_neg]
    exact mul_le_mul (by simpa using abs_add_le (1:ℝ) (z/g)) hu1 (abs_nonneg _) (by positivity)
  have hb : |B| ≤ |z/g| * (2*w^3) := by
    unfold B
    rw [abs_mul]
    exact mul_le_mul_of_nonneg_left hv1 (abs_nonneg _)
  have hc : |C| ≤ ((g⁻¹)^2 / 2) * (24*w^3) := by
    unfold C
    rw [abs_mul,abs_of_nonneg (by positivity : 0 ≤ (g⁻¹)^2/2)]
    exact mul_le_mul_of_nonneg_left (sq_bound hu hv hw) (by positivity)
  rw [he]
  have hi : 2*(1+|z/g|) + 2*|z/g| + 12*(g⁻¹)^2 ≤ cost g z := by
    unfold cost
    linarith [coeff g z,sq_nonneg g,sq_nonneg z,sq_nonneg (g⁻¹)]
  linarith [abs_sub (A+B) C,abs_add_le A B,mul_le_mul_of_nonneg_right hi
    (show 0 ≤ w^3 by positivity)]

private theorem cap (hg : g ≠ 0) (hv : |v| ≤ 1 / 2) :
    gain g z u v ≤ g^2 + z^2 + 1 := by
  have hb := (log_bounds hv le_rfl).2.2
  have he : gain g z u v = (g+z)^2 / 2 - log (1+v) -
      (g+z+(log (1+u)-log (1+v))/g)^2/2 := by
    unfold gain
    field_simp
    ring
  rw [he]
  linarith [(abs_le.mp hb).1,sq_nonneg (g-z),
    sq_nonneg (g+z+(log (1+u)-log (1+v))/g)]

theorem upper (hg : g ≠ 0) (hu : |u| ≤ w) (hv : |v| ≤ w) (hv' : |v| ≤ 1 / 2) :
    gain g z u v - linear g z u v + quadratic g z u v/2 ≤ cost g z * w^3 := by
  rcases le_total w (1 / 2) with hw|hw
  · exact (le_abs_self _).trans (small hu hv hw)
  have h0 := (abs_nonneg _).trans hu
  have hu' := (abs_le.mp hu)
  have huv : |u-v| ≤ 2*w := by linarith [abs_sub u v]
  have hz := abs_nonneg (z/g)
  have ha : -linear g z u v ≤ (1+2*|z/g|)*w := by
    have h1 := mul_le_mul_of_nonneg_left hu hz
    have h2 := mul_le_mul_of_nonneg_left hv hz
    rw [← abs_mul] at h1 h2
    unfold linear
    linarith [(abs_le.mp h1).2,(abs_le.mp h2).1]
  have hb : quadratic g z u v ≤ (4*(g⁻¹)^2 + 2*|z/g|)*w^2 := by
    have hj : (u-v)^2 ≤ (2*w)^2 := by
      simpa [sq_abs] using pow_le_pow_left₀ (abs_nonneg _) huv 2
    have h1 := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (abs_nonneg _) hu 2) hz
    have h2 := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (abs_nonneg _) hv 2) hz
    rw [← abs_pow,← abs_mul] at h1 h2
    unfold quadratic
    linarith [mul_le_mul_of_nonneg_left hj (sq_nonneg (g⁻¹)),
      (abs_le.mp h1).1,(abs_le.mp h2).2,sq_nonneg u]
  have hc : 1 ≤ 8*w^3 := by
    linarith [pow_le_pow_left₀ (by norm_num : (0:ℝ) ≤ 1 / 2) hw 3]
  have hd : w ≤ 4*w^3 := by
    nlinarith [mul_nonneg h0 (show 0 ≤ 4*w^2-1 by nlinarith)]
  have hf : w^2 ≤ 2*w^3 := by nlinarith [mul_le_mul_of_nonneg_left hw (sq_nonneg w)]
  have hi : 8*(g^2 + z^2 + 1) + 4*(1+2*|z/g|) + (4*(g⁻¹)^2 + 2*|z/g|) ≤ cost g z := by
    unfold cost
    linarith [coeff g z,sq_nonneg g,sq_nonneg z,sq_nonneg (g⁻¹)]
  linarith only [cap (u := u) (z := z) hg hv',ha,hb,
    mul_le_mul_of_nonneg_left hc (show 0 ≤ g^2 + z^2 + 1 by positivity),
    mul_le_mul_of_nonneg_left hd (show 0 ≤ 1+2*|z/g| by positivity),
    mul_le_mul_of_nonneg_left hf (show 0 ≤ 4*(g⁻¹)^2 + 2*|z/g| by positivity),
    mul_le_mul_of_nonneg_right hi (show 0 ≤ w^3 by positivity)]

end
end Asymptotics.GandhZeroExpansion
end
