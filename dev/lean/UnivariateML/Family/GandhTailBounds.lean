module

public import UnivariateML.Family.GandhZero

/-!
# Bounds for a free Tukey tail with fixed skew

At any observation x away from the median, the Jacobian J controls
both the distance |x−μ| and the tail contribution h |z| |x−μ|.
The extra exponential factors depend only on the fixed skew and the
normal coordinate. The Gaussian penalty dominates their logarithms.

## Deviations

The bounds are pointwise in skew g. They include h = 0 on its support.
-/

@[expose] public section

namespace UnivariateML.GandhTail

open Real GQuantile Gandh Set

noncomputable section

variable {μ σ g h z x d c b : ℝ}

theorem expansion (g z : ℝ) (hh : 0 ≤ h) : 1 ≤ exp (h * (shape g).L z) :=
  one_le_exp_iff.mpr (mul_nonneg hh (by dsimp [shape]; positivity))

theorem B_bound (g z : ℝ) : |(shape g).B z| ≤ exp (|g| * |z|) * |z| := by
  change |base g z| ≤ _
  by_cases hg : g = 0
  · simp [base,hg]
  have aux (u : ℝ) : |exp u - 1| ≤ |u| * exp |u| := by
    have hd := mul_le_mul_of_nonneg_right (add_one_le_exp (-u)) (exp_pos u).le
    rw [add_mul,one_mul,← exp_add,neg_add_cancel,exp_zero] at hd
    rcases le_total 0 u with hu|hu
    · rw [abs_of_nonneg (sub_nonneg.mpr (one_le_exp_iff.mpr hu)),abs_of_nonneg hu]
      linarith
    · rw [abs_of_nonpos (sub_nonpos.mpr (exp_le_one_iff.mpr hu)),abs_of_nonpos hu]
      linarith [add_one_le_exp u,
        le_mul_of_one_le_right (neg_nonneg.mpr hu) (one_le_exp_iff.mpr (neg_nonneg.mpr hu))]
  simp only [base,hg,↓reduceIte,abs_div]
  rw [div_le_iff₀ (abs_pos.mpr hg)]
  apply (aux _).trans
  rw [abs_mul]
  exact le_of_eq (by ring)

theorem jac_floor (g z : ℝ) (hs : 0 < σ) (hh : 0 ≤ h) :
    σ * exp (h * (shape g).L z) * exp (g*z) ≤ jac (shape g) σ h z := by
  apply mul_le_mul_of_nonneg_left _ (by positivity)
  exact le_add_of_nonneg_right (mul_nonneg hh ((regular g).monoP z))

theorem base_bound (g z : ℝ) (hs : 0 < σ) (hh : 0 ≤ h) :
    σ * exp (h * (shape g).L z) ≤ exp (|g| * |z|) * jac (shape g) σ h z := by
  have he : -g*z ≤ |g| * |z| := by rw [neg_mul,← abs_mul]; exact neg_le_abs _
  refine le_trans ?_ (mul_le_mul (exp_le_exp.mpr he) (jac_floor g z hs hh)
    (by positivity) (exp_pos _).le)
  rw [neg_mul,exp_neg]
  exact le_of_eq (by field_simp)

theorem scale_bound (g z : ℝ) (hs : 0 < σ) (hh : 0 ≤ h) :
    σ ≤ exp (|g| * |z|) * jac (shape g) σ h z :=
  (le_mul_of_one_le_right hs.le (expansion g z hh)).trans (base_bound g z hs hh)

theorem offset_bound (hs : 0 < σ) (hh : 0 ≤ h) (hx : forward (shape g) μ σ h z = x) :
    |x - μ| ≤ exp (2*|g| * |z|) * jac (shape g) σ h z * |z| := by
  rw [← hx,forward,add_sub_cancel_left,abs_mul,
    abs_of_pos (by positivity : 0 < σ * exp (h * (shape g).L z))]
  have hj := (regular g).positive hs hh z
  refine (mul_le_mul (base_bound g z hs hh) (B_bound g z) (abs_nonneg _)
    (by positivity)).trans ?_
  rw [show 2*|g| * |z| = |g| * |z| + |g| * |z| by ring,exp_add]
  exact le_of_eq (by ring)

theorem tail_part (hs : 0 < σ) (hx : forward (shape g) μ σ h z = x) :
    h * |x - μ| * |z| ≤ jac (shape g) σ h z := by
  have he : (shape g).P z * (shape g).B z = |z| * |(shape g).B z| := by
    rw [← abs_of_nonneg ((regular g).monoP z),abs_mul]
    rfl
  rw [← hx,forward,add_sub_cancel_left,abs_mul,
    abs_of_pos (by positivity : 0 < σ * exp (h * (shape g).L z)),jac,he]
  linarith only [mul_nonneg (by positivity : 0 ≤ σ * exp (h * (shape g).L z))
    ((regular g).monoD z).le]

theorem tail_bound (hs : 0 < σ) (hh : 0 ≤ h) (hx : forward (shape g) μ σ h z = x)
    (hd : 0 < d) (hx' : d ≤ |x - μ|) :
    h * d^2 ≤ exp (2*|g| * |z|) * (jac (shape g) σ h z)^2 := by
  have hj := (regular g).positive hs hh z
  have ha := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hd.le hx' 2) hh
  have hb := mul_le_mul_of_nonneg_left (offset_bound hs hh hx)
    (show 0 ≤ h * |x - μ| by positivity)
  have hc := mul_le_mul_of_nonneg_left (tail_part hs hx)
    (show 0 ≤ exp (2*|g| * |z|) * jac (shape g) σ h z by positivity)
  linarith only [ha,hb,hc]


theorem score_scale (hs : 0 < σ) (hh : 0 ≤ h) (hc : 0 < c) (hc' : c ≤ σ) (g z : ℝ) :
    score (shape g) σ h z ≤ -log c + (|g|+1)^2/2 - |z| := by
  have hj := (regular g).positive hs hh z
  have hl := log_le_log hc (hc'.trans (scale_bound g z hs hh))
  rw [log_mul (exp_pos _).ne' hj.ne',log_exp] at hl
  unfold score
  linarith [sq_nonneg (|z|-(|g|+1)), sq_abs z]

theorem score_separated (hs : 0 < σ) (hh : 0 ≤ h) (hx : forward (shape g) μ σ h z = x)
    (hd : 0 < d) (hx' : d ≤ |x - μ|) :
    score (shape g) σ h z ≤ -log d + (2*|g|+2)^2/2 - |z| := by
  have hj := (regular g).positive hs hh z
  have he := hx'.trans (offset_bound hs hh hx)
  have hz : 0 < |z| := pos_of_mul_pos_right (hd.trans_le he) (by positivity)
  have hl := log_le_log hd he
  rw [log_mul (by positivity) hz.ne',log_mul (exp_pos _).ne' hj.ne',log_exp] at hl
  unfold score
  linarith [log_le_sub_one_of_pos hz, sq_nonneg (|z|-(2*|g|+2)), sq_abs z]

theorem jac_ceiling (hs : 0 < σ) (hh : 0 ≤ h) (hb : b ≤ score (shape g) σ h z) :
    jac (shape g) σ h z ≤ exp (-b) := by
  rw [← log_le_iff_le_exp ((regular g).positive hs hh z)]
  unfold score at hb
  linarith [sq_nonneg z]

theorem reaches (g : ℝ) {h : ℝ} (hh : 0 < h) :
    Function.Surjective (forward (Gandh.shape g) 0 1 h) := by
  intro x
  let B := Gandh.base g
  let d := min (-(B (-1))) (B 1)
  have hd : 0 < d := lt_min (neg_pos.mpr (Gandh.regular g).left) (Gandh.regular g).right
  have hb : StrictMono B := by
    apply strictMono_of_deriv_pos
    intro z
    have he : HasDerivAt B (exp (g*z)) z := Gandh.deriv_B g z
    rw [he.deriv]
    exact exp_pos _
  let R := max 1 (2 * |x| / (h*d))
  have hr : 1 ≤ R := le_max_left _ _
  have hrd : 2 * |x| ≤ R * (h*d) :=
    (div_le_iff₀ (by positivity)).mp (le_max_right _ _)
  have hl : |x| ≤ exp (h * (R^2 / 2)) * d := by
    have hsq : R ≤ R^2 := by nlinarith
    have he := mul_le_mul_of_nonneg_right (add_one_le_exp (h * (R^2 / 2))) hd.le
    linarith [mul_le_mul_of_nonneg_right hsq (mul_pos hh hd).le]
  have h1 : d ≤ B R := (min_le_right _ _).trans (hb.monotone hr)
  have h2 : B (-R) ≤ -d := (hb.monotone (neg_le_neg hr)).trans
    (le_neg.mpr (min_le_left _ _))
  let F := forward (Gandh.shape g) 0 1 h
  have cf : Continuous F :=
    continuous_const.add ((continuous_const.mul
      (continuous_const.mul (Gandh.regular g).contL).rexp).mul (Gandh.regular g).contB)
  have hx : x ∈ Icc (F (-R)) (F R) := by
    change x ∈ Icc (0 + 1 * exp (h * ((-R)^2/2)) * B (-R))
      (0 + 1 * exp (h * (R^2/2)) * B R)
    rw [neg_sq]
    constructor
    · linarith [mul_le_mul_of_nonneg_left h2 (exp_pos (h * (R^2/2))).le, neg_le_abs x]
    · linarith [mul_le_mul_of_nonneg_left h1 (exp_pos (h * (R^2/2))).le, le_abs_self x]
  obtain ⟨z,_,hz⟩ := intermediate_value_Icc (by linarith) cf.continuousOn hx
  exact ⟨z,hz⟩

theorem inverse_exists (x μ g : ℝ) (hs : 0 < σ) (hh : 0 < h) :
    ∃ z, forward (shape g) μ σ h z = x := by
  obtain ⟨z,hz⟩ := reaches g hh ((x-μ)/σ)
  refine ⟨z,?_⟩
  rw [forward,zero_add,one_mul,eq_div_iff hs.ne'] at hz
  unfold forward
  linarith

end
end UnivariateML.GandhTail
end
