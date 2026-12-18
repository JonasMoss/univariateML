module

public import Asymptotics.Families.GB2NormalChart
import all UnivariateML.Family.GBTGB2
import Mathlib.Analysis.Calculus.MeanValue

set_option linter.style.header false

/-! # A single differential equation for GB2 and its normal and gamma faces

The negative log-density slope G solves G' = 1 - 2xG - hG², G(0) = 0.
The log curvature has derivative -2(x+hG), bounded by twice the radius
on the whole real line. Neither formula divides by the height or radius.

## Deviations

These are deterministic identities and bounds for the standardized
log-observation density. The shape coordinates are signed skew and
nonnegative height, with mode zero and curvature one.
-/

@[expose] public section
open Real Set
namespace Asymptotics.GB2Normal
open LeftGB2ModeJets
noncomputable section

def curvature (x h g : ℝ) := 1 - 2*x*g - h*g^2

structure Profile (x h : ℝ) (G : ℝ → ℝ) : Prop where
  zero : G 0 = 0
  slope : ∀ z, HasDerivAt (standardLog x h) (-G z) z
  ode : ∀ z, HasDerivAt G (curvature x h (G z)) z
  positive : ∀ z, 0 < curvature x h (G z)
  bound : ∀ z, |x + h*G z| ≤ radius x h

variable {x h : ℝ} {G : ℝ → ℝ}

private theorem finite_profile (x : ℝ) (hh : 0 < h) :
    ∃ G, Profile x h G := by
  let r := radius x h
  let p := shape x h
  let q := shape (-x) h
  let v := shift x h
  let g := fun z ↦ -jet1 v (2*r) p q z
  have hr := power_pos x hh
  have hp := shape_pos x hh
  have hq := shape_pos (-x) hh
  have hsum : p+q = h⁻¹ := shape_sum x hh
  have hm : 2*r*p*h = r+x := shape_mul x hh
  have he (z : ℝ) : x + h*g z = 2*r*u v (2*r) z - r := by
    simp only [g,jet1,hsum]
    field_simp
    linarith only [hm]
  have H (z : ℝ) : curvature x h (g z) = -jet2 v (2*r) p q z := by
    apply mul_left_cancel₀ hh.ne'
    rw [show h*curvature x h (g z) = r^2 - (x+h*g z)^2 by
      unfold curvature
      nlinarith only [show r^2 = x^2+h from radius_sq x hh.le],he]
    simp only [jet2,hsum]
    field_simp
    ring
  refine ⟨g,?_,?_,?_,?_,?_⟩
  · have H0 := (modal_jets hr hp hq v).1
    rw [shape_mode] at H0
    exact neg_eq_zero.mpr H0
  · intro z
    unfold standardLog; simp only [hh,ite_true,g,neg_neg]
    exact jet1_spec v (2*r) p q z
  · intro z
    rw [H]
    exact (jet2_spec v (2*r) p q z).neg
  · intro z
    rw [H,jet2]
    have hu : 0 < u v (2*r) z := sigmoid_pos _
    have hv : 0 < 1-u v (2*r) z := sub_pos.mpr (sigmoid_lt_one _)
    rw [neg_mul,neg_mul,neg_mul,neg_neg]
    exact mul_pos (mul_pos (mul_pos (sq_pos_of_pos hr) (add_pos hp hq)) hu) hv
  · intro z
    rw [he,abs_le]
    have hu : 0 < u v (2*r) z := sigmoid_pos _
    have hv : u v (2*r) z < 1 := sigmoid_lt_one _
    change -r ≤ _ ∧ _ ≤ r
    have hr' : 0 < 2*r := hr
    constructor <;> nlinarith only [mul_pos hr' hu,mul_lt_mul_of_pos_left hv hr']

theorem profile (x : ℝ) (hh : 0 ≤ h) : ∃ G, Profile x h G := by
  rcases hh.eq_or_lt with rfl|hpos
  · have hr : radius x 0 = |x| := by simp [radius,sqrt_sq_eq_abs]
    by_cases hx : x = 0
    · subst x
      refine ⟨fun z ↦ z,rfl,fun z ↦ ?_,fun z ↦ ?_,fun z ↦ ?_,fun z ↦ ?_⟩
      · unfold standardLog; simp only [lt_self_iff_false,ite_false,ite_true]
        convert ((((hasDerivAt_id' z).pow 2).div_const 2).const_sub (-log (2*π)/2))
          using 1
        ring
      · simpa [curvature] using hasDerivAt_id' z
      · simp [curvature]
      · simp [hr]
    let E := fun z ↦ exp (-2*x*z)
    have D (z : ℝ) : HasDerivAt E (E z * (-2*x)) z :=
      by simpa only [E,mul_one] using ((hasDerivAt_id' z).const_mul (-2*x)).exp
    let g := fun z ↦ (1-E z)/(2*x)
    have H (z : ℝ) : curvature x 0 (g z) = E z := by
      unfold curvature g
      field_simp
      ring
    refine ⟨g,by simp [g,E],fun z ↦ ?_,fun z ↦ ?_,fun z ↦ (H z).symm ▸ exp_pos _,
      fun z ↦ by simp [hr]⟩
    · unfold standardLog; simp only [lt_self_iff_false,ite_false,hx]
      have hd := (((((hasDerivAt_id' z).const_mul (2*x)).const_sub (log (gammaShape x))).const_mul
        (gammaShape x)).const_add (log (2*|x|) - log (Gamma (gammaShape x)))).sub
          ((D z).const_mul (gammaShape x))
      convert hd using 1
      unfold g gammaShape
      field_simp
      ring
    · rw [H]
      convert ((D z).const_sub 1).div_const (2*x) using 1
      field_simp
  exact finite_profile x hpos

/-- A mean value estimate that works on either side of zero. -/
theorem from_zero {F d : ℝ → ℝ} {C z : ℝ} (hf : F 0 = 0)
    (hd : ∀ t, HasDerivAt F (d t) t)
    (hb : ∀ t, |t| ≤ |z| → |d t| ≤ C) : |F z| ≤ C * |z| := by
  have h := Convex.norm_image_sub_le_of_norm_deriv_le
    (f := F) (fun t _ ↦ (hd t).differentiableAt)
    (fun t (ht : t ∈ Icc (-|z|) |z|) ↦ by
      rw [(hd t).deriv,Real.norm_eq_abs]; exact hb t (abs_le.mpr ht))
    (convex_Icc _ _) (show (0:ℝ) ∈ Icc (-|z|) |z| from abs_le.mp (by simp))
    (show z ∈ Icc (-|z|) |z| from abs_le.mp le_rfl)
  simpa [hf,Real.norm_eq_abs] using h

namespace Profile

theorem log_curvature (H : Profile x h G) (z : ℝ) :
    |log (curvature x h (G z))| ≤ 2 * radius x h * |z| := by
  let f := fun t ↦ log (curvature x h (G t))
  have D (t : ℝ) : HasDerivAt f (-2*(x+h*G t)) t := by
    have hd := ((((H.ode t).const_mul (2*x)).const_sub 1).sub
      (((H.ode t).pow 2).const_mul h)).log (H.positive t).ne'
    convert hd using 1
    · rfl
    change _ = _ / curvature x h (G t)
    rw [eq_div_iff (H.positive t).ne']
    ring
  apply from_zero (F := f) (by simp [f,H.zero,curvature]) D
  intro t _
  rw [abs_mul,abs_neg,abs_of_pos (by norm_num : (0:ℝ)<2)]
  exact mul_le_mul_of_nonneg_left (H.bound t) (by norm_num)

theorem slope_bound (H : Profile x h G) (z : ℝ) :
    |G z| ≤ exp (2 * radius x h * |z|) * |z| := by
  apply from_zero H.zero H.ode
  intro t ht
  rw [abs_of_pos (H.positive t),← log_le_log_iff (H.positive t) (exp_pos _),log_exp]
  exact ((le_abs_self _).trans (H.log_curvature t)).trans
    (mul_le_mul_of_nonneg_left ht (mul_nonneg (by norm_num) (sqrt_nonneg _)))

end Profile
end
end Asymptotics.GB2Normal
end
