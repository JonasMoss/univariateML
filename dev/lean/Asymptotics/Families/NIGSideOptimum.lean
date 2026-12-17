module

public import Asymptotics.Families.NIGSideScale
public import Asymptotics.Families.NIGSideJoint
public import Asymptotics.Face.Quadratic
import Mathlib.Tactic

set_option linter.style.header false

/-! # Maximization of the skew-Cauchy limit likelihood

The projected score determines the side coordinates in both fits.
The independent Lévy total determines the optimal square-root gap.

## Deviations

This is deterministic optimization for a positive total. The side
constraints may form any linear subspace.
-/

@[expose] public section
open Real Set
namespace Asymptotics.NIGSide

noncomputable section

def best {J : V →L[ℝ] V} (hJ : Face.Information J) (U : Submodule ℝ V) (z : V) :=
  Face.argmax U.isClosed_of_finiteDimensional U.zero_mem hJ z

def radius (p : V) (side : Bool) (S : ℝ) := if side then 0 else slope p / (2 * S)

def value (p : V) (J : V →L[ℝ] V) (S : ℝ) (z v : V) (r : ℝ) :=
  -Face.criterion J z v + slope p * r - S * r ^ 2

variable {p : V} {J : V →L[ℝ] V} {S : ℝ}

theorem slope_pos (hp : p ∈ domain) : 0 < slope p :=
  mul_pos hp.2 (sqrt_pos.mpr (mul_pos two_pos hp.1))

theorem slope_sq (hp : p ∈ domain) : (slope p)^2 = 2 * H p := by
  rw [slope, H, mul_pow, sq_sqrt (mul_nonneg two_pos.le hp.1.le)]
  ring

theorem best_mem (hJ : Face.Information J) (U : Submodule ℝ V) (z : V) : best hJ U z ∈ U :=
  (Face.argmax_spec U.isClosed_of_finiteDimensional U.zero_mem hJ z).1

theorem best_continuous (hJ : Face.Information J) (U : Submodule ℝ V) :
    Continuous (best hJ U) :=
  (Face.argmax_lipschitz U.isClosed_of_finiteDimensional U.convex U.zero_mem hJ).continuous

@[simp] theorem radius_side (p : V) (S : ℝ) : radius p true S = 0 := rfl

theorem radius_nonneg (hp : p ∈ domain) (side : Bool) (hS : 0 < S) :
    0 ≤ radius p side S := by
  cases side
  · exact div_nonneg (slope_pos hp).le (mul_pos two_pos hS).le
  · exact le_rfl

theorem radius_continuousAt (p : V) (side : Bool) (hS : 0 < S) :
    ContinuousAt (radius p side) S := by
  cases side
  · change ContinuousAt (fun t : ℝ ↦ slope p / (2 * t)) S
    fun_prop (disch := positivity)
  · exact continuousAt_const

private theorem radius_gap (p : V) {side : Bool} (hS : 0 < S) {r : ℝ}
    (hr : side = true → r = 0) :
    slope p * radius p side S - S * (radius p side S)^2 - (slope p * r - S * r^2) =
      S * (r - radius p side S)^2 := by
  cases side
  · simp only [radius, Bool.false_eq_true, ↓reduceIte]
    field_simp
    ring
  · simp [hr rfl]

theorem optimum {p : V} (_hp : p ∈ domain) {J : V →L[ℝ] V} (hJ : Face.Information J)
    {U : Submodule ℝ V}
    {side : Bool} {S : ℝ} (hS : 0 < S) {z v : V} {r : ℝ} (hv : v ∈ U) (hr : side = true → r = 0)
    (h : value p J S z (best hJ U z) (radius p side S) ≤ value p J S z v r) :
    v = best hJ U z ∧ r = radius p side S := by
  have hb : IsMinOn (Face.criterion J z) U (best hJ U z) :=
    (Face.argmax_spec U.isClosed_of_finiteDimensional U.zero_mem hJ z).2
  have hgap := radius_gap p hS hr
  have h0 := mul_nonneg hS.le (sq_nonneg (r - radius p side S))
  unfold value at h
  have he : Face.criterion J z v ≤ Face.criterion J z (best hJ U z) := by linarith
  have hv' : IsMinOn (Face.criterion J z) U v := fun _ hx ↦ he.trans (hb hx)
  refine ⟨Face.argmax_unique U.convex hJ hv (best_mem hJ U z) hv' hb, ?_⟩
  have hmin : Face.criterion J z (best hJ U z) ≤ Face.criterion J z v := hb hv
  by_contra hn
  have ht := mul_pos hS (sq_pos_of_ne_zero (sub_ne_zero.mpr hn))
  linarith

theorem radius_sq (hp : p ∈ domain) (S : ℝ) :
    (radius p false S)^2 = H p / (2 * S^2) := by
  change (slope p / (2 * S))^2 = _
  rw [div_pow, slope_sq hp, mul_pow]
  ring_nf

theorem slope_radius (hp : p ∈ domain) (S : ℝ) :
    slope p * radius p false S = H p / S := by
  change slope p * (slope p / (2 * S)) = _
  rw [← mul_div_assoc, ← sq, slope_sq hp, mul_div_mul_left _ _ two_ne_zero]

theorem twice_gain (hp : p ∈ domain) (hS : 0 < S) (J : V →L[ℝ] V) (z v : V) :
    2 * (value p J S z v (radius p false S) - value p J S z v (radius p true S)) = H p / S := by
  rw [value, value, radius_side, slope_radius hp, radius_sq hp]
  field_simp
  ring

end
end Asymptotics.NIGSide
