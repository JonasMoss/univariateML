module

public import UnivariateML.Family.GKFit
import all UnivariateML.Family.GKFit

set_option linter.style.header false

/-!
# g-and-k tail bounds away from the median

At distance at least d from the median, the Jacobian J and latent
coordinate z satisfy d ≤ 1000 J |z|. The tail contribution to J
also gives 2 k d |z| ≤ J (1 + z²). These bounds control both the
latent coordinate and the free tail on a likelihood upper level set.

## Deviations

The bounds are uniform in the skew. The scale is positive and the
exponent is nonnegative, as in the fitted family.
-/

@[expose] public section

namespace UnivariateML.GKTail

open Real GQuantile GK Set

noncomputable section

variable {n : ℕ} {μ σ g k z x d c b : ℝ}

theorem expansion (g z : ℝ) (hk : 0 ≤ k) : 1 ≤ exp (k * (shape g).L z) :=
  one_le_exp_iff.mpr (mul_nonneg hk (log_nonneg (by linarith [sq_nonneg z])))

theorem B_bound (g z : ℝ) : |(shape g).B z| ≤ 2 * |z| := by
  dsimp [shape]
  rw [abs_mul, abs_of_pos (by positivity :
      0 < (9 * exp (g*z) + 1) / (5 * (exp (g*z) + 1))), mul_comm 2]
  apply mul_le_mul_of_nonneg_left _ (abs_nonneg _)
  rw [div_le_iff₀ (by positivity)]
  linarith [exp_pos (g*z)]

theorem jac_floor (g z : ℝ) (hs : 0 < σ) (hk : 0 ≤ k) :
    σ * exp (k * (shape g).L z) * (1/500) ≤ jac (shape g) σ k z := by
  apply mul_le_mul_of_nonneg_left _ (by positivity)
  exact (GKFit.slope g z).trans (le_add_of_nonneg_right (mul_nonneg hk ((regular g).monoP z)))

theorem scale_bound (g z : ℝ) (hs : 0 < σ) (hk : 0 ≤ k) :
    σ ≤ 500 * jac (shape g) σ k z := by
  linarith [jac_floor g z hs hk, le_mul_of_one_le_right hs.le (expansion g z hk)]

theorem offset_bound (hs : 0 < σ) (hk : 0 ≤ k) (hx : forward (shape g) μ σ k z = x) :
    |x - μ| ≤ 1000 * jac (shape g) σ k z * |z| := by
  rw [← hx, forward, add_sub_cancel_left, abs_mul,
    abs_of_pos (by positivity : 0 < σ * exp (k * (shape g).L z))]
  linarith only [mul_le_mul_of_nonneg_right (jac_floor g z hs hk) (abs_nonneg z),
    mul_le_mul_of_nonneg_left (B_bound g z)
      (by positivity : 0 ≤ σ * exp (k * (shape g).L z))]

theorem tail_part (hs : 0 < σ) (hx : forward (shape g) μ σ k z = x) :
    2 * k * |x - μ| * |z| ≤ jac (shape g) σ k z * (1 + z^2) := by
  have hpb := (regular g).monoP z
  have hp : |(shape g).P z| = 2 * |z| / (1 + z^2) := by
    dsimp [shape]
    rw [abs_div, abs_mul, abs_of_pos (by norm_num : (0:ℝ)<2),
      abs_of_pos (by positivity : 0 < 1 + z^2)]
  have he : (shape g).P z * (shape g).B z * (1+z^2) = 2 * |z| * |(shape g).B z| := by
    rw [← abs_of_nonneg hpb, abs_mul, hp, div_mul_eq_mul_div, div_mul_cancel₀ _ (by positivity)]
  rw [← hx, forward, add_sub_cancel_left, abs_mul,
    abs_of_pos (by positivity : 0 < σ * exp (k * (shape g).L z)), jac]
  have h := congrArg (fun y ↦ σ * exp (k * (shape g).L z) * k * y) he
  have hh := mul_nonneg
    (mul_nonneg (by positivity : 0 ≤ σ * exp (k * (shape g).L z)) ((regular g).monoD z).le)
    (by positivity : 0 ≤ 1 + z^2)
  linarith only [h, hh]

/-- A single separated observation bounds the tail once its Jacobian and
normal coordinate are bounded. -/
theorem tail_bound (hs : 0 < σ) (hk : 0 ≤ k) (hx : forward (shape g) μ σ k z = x)
    (hd : 0 < d) (hx' : d ≤ |x - μ|) :
    k * d^2 ≤ 500 * (jac (shape g) σ k z)^2 * (1+z^2) := by
  let J := jac (shape g) σ k z
  have hj : 0 < J := (regular g).positive hs hk z
  have ha := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hd.le hx' 2) hk
  have hb := mul_le_mul_of_nonneg_left (offset_bound hs hk hx)
    (show 0 ≤ k * |x - μ| by positivity)
  have hc := mul_le_mul_of_nonneg_left (tail_part hs hx) hj.le
  unfold J at hc
  linarith only [ha, hb, hc]

/-- All observations satisfy an upper score bound if the scale is
bounded away from zero. -/
theorem score_scale (hs : 0 < σ) (hk : 0 ≤ k) (hc : 0 < c) (hc' : c ≤ σ) (g z : ℝ) :
    score (shape g) σ k z ≤ -log (c/500) + 1 - |z| := by
  have h : c/500 ≤ jac (shape g) σ k z := by linarith [scale_bound g z hs hk]
  unfold score
  linarith [log_le_log (by positivity) h, sq_nonneg (|z|-1), sq_abs z, sq_nonneg z]

/-- A separated observation satisfies an upper score bound for every
positive scale. -/
theorem score_separated (hs : 0 < σ) (hk : 0 ≤ k) (hx : forward (shape g) μ σ k z = x)
    (hd : 0 < d) (hx' : d ≤ |x - μ|) :
    score (shape g) σ k z ≤ log 1000 - log d + 1 - |z| := by
  have hj := (regular g).positive hs hk z
  have he := hx'.trans (offset_bound hs hk hx)
  have hz : 0 < |z| := pos_of_mul_pos_right (hd.trans_le he) (by positivity)
  have h := log_le_log hd he
  rw [log_mul (by positivity) hz.ne', log_mul (by norm_num) hj.ne'] at h
  unfold score
  linarith [log_le_sub_one_of_pos hz, sq_nonneg (|z|-2), sq_abs z]

theorem jac_ceiling (hs : 0 < σ) (hk : 0 ≤ k) (hb : b ≤ score (shape g) σ k z) :
    jac (shape g) σ k z ≤ exp (-b) := by
  rw [← log_le_iff_le_exp ((regular g).positive hs hk z)]
  unfold score at hb
  linarith [sq_nonneg z]

end
end UnivariateML.GKTail
end
