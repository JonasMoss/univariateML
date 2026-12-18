module

public import Asymptotics.Families.GB2NormalProfile

set_option linter.style.header false

/-! # Uniform expansion of the GB2 loss and its difference to the gamma face

Subtract the two slope equations before expanding. At fixed skew the
forcing in the difference equation has an exact factor of height. This
factor survives integration even for an arbitrarily small height.

## Deviations

The final comparison adjusts scale to preserve the orthogonal scale coordinate.
Expanding the polynomial in location and scale and localizing fits remain separate.
-/

@[expose] public section
open Real Set
namespace Asymptotics.GB2Normal
noncomputable section

variable {x h B z : ℝ} {G : ℝ → ℝ}

def env (r z : ℝ) := exp (2*r*|z|)*(1+|z|)

structure Window (x h B z : ℝ) : Prop where
  height : 0 ≤ h
  one : 1 ≤ B
  size : |z| ≤ B
  weight : env (radius x h) z ≤ B

namespace Window

theorem restrict (W : Window x h B z) {t : ℝ} (ht : |t| ≤ |z|) : Window x h B t := by
  refine ⟨W.height,W.one,ht.trans W.size,le_trans ?_ W.weight⟩
  have hr : 0 ≤ radius x h := sqrt_nonneg _
  unfold env
  gcongr

theorem canonical (x z : ℝ) (hh : 0 ≤ h) : Window x h (env (radius x h) z) z := by
  have hr : 0 ≤ radius x h := sqrt_nonneg _
  have he : 1+|z| ≤ env (radius x h) z :=
    le_mul_of_one_le_left (by positivity) (one_le_exp_iff.mpr (by positivity))
  exact ⟨hh,(le_add_of_nonneg_right (abs_nonneg z)).trans he,
    (le_add_of_nonneg_left zero_le_one).trans he,le_rfl⟩

theorem pos (W : Window x h B z) : 0 < B := zero_lt_one.trans_le W.one

theorem slope (W : Window x h B z) (H : Profile x h G) : |G z| ≤ B :=
  (H.slope_bound z).trans ((mul_le_mul_of_nonneg_left (le_add_of_nonneg_left zero_le_one)
    (exp_pos _).le).trans W.weight)

theorem exp_bound (W : Window x h B z) : exp (2*x*z) ≤ B ∧ exp (-(2*x*z)) ≤ B := by
  have ht : |2*x*z| ≤ 2*radius x h*|z| := by
    rw [abs_mul,abs_mul,abs_of_pos (by norm_num : (0:ℝ)<2)]
    gcongr
    exact radius_le x W.height
  have he : exp (2*radius x h*|z|) ≤ B :=
    (le_mul_of_one_le_right (exp_pos _).le (le_add_of_nonneg_right (abs_nonneg z))).trans W.weight
  exact ⟨(exp_le_exp.mpr ((le_abs_self _).trans ht)).trans he,
    (exp_le_exp.mpr ((neg_le_abs _).trans ht)).trans he⟩

/-- Variation of constants for the linear part of the slope equation. -/
theorem linear_bound (W : Window x h B z) {F d : ℝ → ℝ} {C : ℝ} (hC : 0 ≤ C)
    (hf : F 0 = 0) (hd : ∀ t, HasDerivAt F (d t) t)
    (hb : ∀ t, Window x h B t → |d t + 2 * x * F t| ≤ C) : |F z| ≤ C*B^3 := by
  have D (t : ℝ) : HasDerivAt (fun s ↦ exp (2*x*s)*F s)
      (exp (2*x*t)*(d t+2*x*F t)) t := by
    convert (((hasDerivAt_id' t).const_mul (2*x)).exp.mul (hd t)) using 1
    ring
  have hB := W.pos
  have A : |exp (2*x*z)*F z| ≤ B*C*|z| := by
    apply from_zero (by simp [hf]) D
    intro t ht
    rw [abs_mul,abs_of_pos (exp_pos _)]
    exact mul_le_mul (W.restrict ht).exp_bound.1 (hb t (W.restrict ht)) (abs_nonneg _) hB.le
  rw [abs_mul,abs_of_pos (exp_pos _)] at A
  calc
    _ = exp (-(2*x*z))*(exp (2*x*z)*|F z|) := by
      rw [← mul_assoc,← exp_add,neg_add_cancel,exp_zero,one_mul]
    _ ≤ B*(B*C*B) := mul_le_mul W.exp_bound.2
      (A.trans (mul_le_mul_of_nonneg_left W.size (by positivity))) (by positivity) hB.le
    _ = C*B^3 := by ring

end Window

def first (x h t : ℝ) := -x*t^2 - h*t^3/3

theorem first_deriv (x h t : ℝ) : HasDerivAt (first x h) (-2*x*t-h*t^2) t := by
  convert (((hasDerivAt_id' t).pow 2).const_mul (-x)).sub
    ((((hasDerivAt_id' t).pow 3).const_mul h).div_const 3) using 1
  · rfl
  ring

namespace Profile

theorem deviation (H : Profile x h G) (W : Window x h B z) :
    |G z-z| ≤ 3*(|x|+h)*B^3 := by
  have hB := W.pos
  have h1 := W.one
  have hh := W.height
  have A : |G z-z| ≤ (2*|x| *B+h*B^2)*|z| := by
    apply from_zero (F := fun t ↦ G t-t) (by simp [H.zero])
      (fun t ↦ (H.ode t).sub (hasDerivAt_id' t))
    intro t ht
    rw [curvature,show 1-2*x*G t-h*G t^2-1 = -(2*x*G t+h*G t^2) by ring,abs_neg]
    apply (abs_add_le _ _).trans
    rw [abs_mul,abs_mul,abs_of_pos (by norm_num : (0:ℝ)<2),abs_mul,abs_of_nonneg hh,abs_pow]
    have := (W.restrict ht).slope H
    gcongr
  calc
    _ ≤ (2*|x| *B+h*B^2)*B := A.trans (by gcongr; exact W.size)
    _ ≤ (2*|x| *B^2+h*B^2)*B := by gcongr; nlinarith
    _ ≤ _ := by nlinarith only [show 0 ≤ |x| *B^3 by positivity,show 0 ≤ h*B^3 by positivity]

theorem square_error (H : Profile x h G) (W : Window x h B z) :
    |G z ^ 2-z^2-2*z*first x h z| ≤ 33*(|x|+h)^2*B^6 := by
  have hB := W.pos
  have h1 := W.one
  have hh := W.height
  let d := |x|+h
  have hd : 0 ≤ d := by unfold d; positivity
  have A : |G z-z-first x h z| ≤ (2*|x| *(3*d*B^3)+h*(3*d*B^3*(2*B)))*|z| := by
    apply from_zero (F := fun t ↦ G t-t-first x h t) (by simp [H.zero,first])
      (fun t ↦ ((H.ode t).sub (hasDerivAt_id' t)).sub (first_deriv x h t))
    intro t ht
    have V := W.restrict ht
    rw [show curvature x h (G t)-1-(-2*x*t-h*t^2) =
      -(2*x*(G t-t)+h*((G t-t)*(G t+t))) by unfold curvature; ring,abs_neg]
    apply (abs_add_le _ _).trans
    simp only [abs_mul,abs_of_nonneg hh,abs_of_pos (by norm_num : (0:ℝ)<2)]
    have hd' : |G t-t| ≤ 3*d*B^3 := H.deviation V
    have hs : |G t+t| ≤ 2*B := (abs_add_le _ _).trans (by linarith [V.slope H,V.size])
    gcongr
  have A' : |G z-z-first x h z| ≤ 12*d^2*B^5 := by
    have hx : |x| ≤ d := le_add_of_nonneg_right hh
    have hu : h ≤ d := le_add_of_nonneg_left (abs_nonneg _)
    calc
      _ ≤ (2*d*(3*d*B^4)+d*(3*d*B^3*(2*B)))*B := A.trans (by
        have hz := W.size
        have hp : B^3 ≤ B^4 := pow_le_pow_right₀ h1 (by decide)
        gcongr)
      _ = _ := by ring
  rw [show G z^2-z^2-2*z*first x h z = (G z-z)^2+2*z*(G z-z-first x h z) by ring]
  apply (abs_add_le _ _).trans
  rw [abs_pow,abs_mul,abs_mul,abs_of_pos (by norm_num : (0:ℝ)<2)]
  calc
    _ ≤ (3*d*B^3)^2+2*B*(12*d^2*B^5) := by
      have hz := W.size
      have H' : |G z-z| ≤ 3*d*B^3 := H.deviation W
      gcongr
    _ = _ := by unfold d; ring

end Profile

def gammaSlope (x t : ℝ) := t-x*t^2+2*x^2*t^3/3
def extraSlope (x h t : ℝ) := -h*t^3/3+2*x*h*t^4/3+2*h^2*t^5/15

theorem gammaSlope_deriv (x t : ℝ) :
    HasDerivAt (gammaSlope x) (1-2*x*t+2*x^2*t^2) t := by
  have D := hasDerivAt_id' t
  convert (D.sub ((D.pow 2).const_mul x)).add (((D.pow 3).const_mul (2*x^2)).div_const 3)
    using 1
  · rfl
  ring

theorem extraSlope_deriv (x h t : ℝ) :
    HasDerivAt (extraSlope x h) (-h*t^2+8*x*h*t^3/3+2*h^2*t^4/3) t := by
  have D := hasDerivAt_id' t
  convert ((((D.pow 3).const_mul (-h)).div_const 3).add
    (((D.pow 4).const_mul (2*x*h)).div_const 3)).add
    (((D.pow 5).const_mul (2*h^2)).div_const 15) using 1
  · rfl
  ring

theorem gamma_slope_error (H : Profile x 0 G) (W : Window x h B z) :
    |G z-gammaSlope x z| ≤ 2*|x|^3*B^6 := by
  have hB := W.pos
  rw [show 2*|x|^3*B^6 = (2*|x|^3*B^3)*B^3 by ring]
  apply W.linear_bound (F := fun t ↦ G t-gammaSlope x t) (by positivity)
    (by simp [H.zero,gammaSlope]) (fun t ↦ (H.ode t).sub (gammaSlope_deriv x t))
  intro t V
  rw [show curvature x 0 (G t)-(1-2*x*t+2*x^2*t^2)+2*x*(G t-gammaSlope x t) =
    -(4/3)*x^3*t^3 by unfold curvature gammaSlope; ring]
  simp only [abs_mul,abs_pow,abs_neg,abs_of_pos (show (0:ℝ)<4/3 by norm_num)]
  have ht := V.size
  gcongr
  norm_num

theorem extra_slope_error {G₀ : ℝ → ℝ} (H : Profile x h G) (H₀ : Profile x 0 G₀)
    (W : Window x h B z) :
    |G z-G₀ z-extraSlope x h z| ≤ 35*h*(|x|+h)^2*B^9 := by
  have hB := W.pos
  have hh := W.height
  let d := |x|+h
  have hd : 0 ≤ d := by unfold d; positivity
  rw [show 35*h*(|x|+h)^2*B^9 = (35*h*d^2*B^6)*B^3 by unfold d; ring]
  apply W.linear_bound (F := fun t ↦ G t-G₀ t-extraSlope x h t) (by positivity)
    (by simp [H.zero,H₀.zero,extraSlope])
    (fun t ↦ ((H.ode t).sub (H₀.ode t)).sub (extraSlope_deriv x h t))
  intro t V
  have ht := V.size
  have hx : |x| ≤ d := le_add_of_nonneg_right hh
  have hh' : h ≤ d := le_add_of_nonneg_left (abs_nonneg _)
  have he : |2*x*h*t^4/3+2*h^2*t^5/15| ≤ d*h*B^6 := by
    apply (abs_add_le _ _).trans
    simp only [abs_div,abs_mul,abs_pow,abs_of_nonneg hh,abs_of_pos (show (0:ℝ)<2 by norm_num),
      abs_of_pos (show (0:ℝ)<3 by norm_num),abs_of_pos (show (0:ℝ)<15 by norm_num)]
    have h4 : |t|^4 ≤ B^6 := (pow_le_pow_left₀ (abs_nonneg _) ht 4).trans
      (pow_le_pow_right₀ W.one (by decide))
    have h5 : |t|^5 ≤ B^6 := (pow_le_pow_left₀ (abs_nonneg _) ht 5).trans
      (pow_le_pow_right₀ W.one (by decide))
    rw [sq h]
    calc
      _ ≤ 2*d*h*B^6/3+2*(d*h)*B^6/15 := by gcongr
      _ ≤ _ := by linarith only [show 0 ≤ d*h*B^6 by positivity]
  rw [show curvature x h (G t)-curvature x 0 (G₀ t)-(-h*t^2+8*x*h*t^3/3+2*h^2*t^4/3)+
      2*x*(G t-G₀ t-extraSlope x h t) =
      -(h*(G t^2-t^2-2*t*first x h t)+2*x*(2*x*h*t^4/3+2*h^2*t^5/15)) by
        unfold curvature extraSlope first; ring,abs_neg]
  apply (abs_add_le _ _).trans
  rw [abs_mul,abs_of_nonneg hh,abs_mul,abs_mul,abs_of_pos (by norm_num : (0:ℝ)<2)]
  have ha : |G t^2-t^2-2*t*first x h t| ≤ 33*d^2*B^6 := H.square_error V
  calc
    _ ≤ h*(33*d^2*B^6)+2*d*(d*h*B^6) := by gcongr
    _ = _ := by ring

def loss (x h z : ℝ) := standardLog x h 0 - standardLog x h z
def gammaLoss (x z : ℝ) := z^2/2 - x*z^3/3 + x^2*z^4/6
def extraLoss (x h z : ℝ) := -h*z^4/12 + 2*x*h*z^5/15 + h^2*z^6/45

theorem loss_deriv (H : Profile x h G) (t : ℝ) : HasDerivAt (loss x h) (G t) t := by
  have D := (H.slope t).const_sub (standardLog x h 0)
  rw [neg_neg] at D
  exact D

theorem gammaLoss_deriv (x t : ℝ) : HasDerivAt (gammaLoss x) (gammaSlope x t) t := by
  have D := hasDerivAt_id' t
  convert (((D.pow 2).div_const 2).sub (((D.pow 3).const_mul x).div_const 3)).add
    (((D.pow 4).const_mul (x^2)).div_const 6) using 1
  · rfl
  unfold gammaSlope
  ring

theorem extraLoss_deriv (x h t : ℝ) : HasDerivAt (extraLoss x h) (extraSlope x h t) t := by
  have D := hasDerivAt_id' t
  convert ((((D.pow 4).const_mul (-h)).div_const 12).add
    (((D.pow 5).const_mul (2*x*h)).div_const 15)).add
    (((D.pow 6).const_mul (h^2)).div_const 45) using 1
  · rfl
  unfold extraSlope
  ring

theorem gamma_loss_error (W : Window x h B z) :
    |loss x 0 z - gammaLoss x z| ≤ 2*|x|^3*B^7 := by
  obtain ⟨g,H⟩ := profile x le_rfl
  have hB := W.pos
  have A := from_zero (z := z) (F := fun t ↦ loss x 0 t - gammaLoss x t)
    (by simp [loss,gammaLoss]) (fun t ↦ (loss_deriv H t).sub (gammaLoss_deriv x t))
    (fun _ ht ↦ gamma_slope_error H (W.restrict ht))
  exact A.trans ((mul_le_mul_of_nonneg_left W.size (by positivity)).trans_eq (by ring))

theorem extra_loss_error (W : Window x h B z) :
    |loss x h z - loss x 0 z - extraLoss x h z| ≤ 35*h*(|x|+h)^2*B^10 := by
  obtain ⟨g,H⟩ := profile x W.height
  obtain ⟨g₀,H₀⟩ := profile x le_rfl
  have hB := W.pos
  have hh := W.height
  have A := from_zero (z := z) (F := fun t ↦ loss x h t-loss x 0 t-extraLoss x h t)
    (by simp [loss,extraLoss])
    (fun t ↦ ((loss_deriv H t).sub (loss_deriv H₀ t)).sub (extraLoss_deriv x h t))
    (fun _ ht ↦ extra_slope_error H H₀ (W.restrict ht))
  exact A.trans ((mul_le_mul_of_nonneg_left W.size (by positivity)).trans_eq (by ring))

/-- Quadratic in signed skew and height, with the normal density as origin. -/
def expansion (x h z : ℝ) :=
  -log (2*π)/2 - z^2/2 + x*z^3/3 + h*(z^4-3)/12 -
    x^2*(1/3+z^4/6) - 2*x*h*z^5/15 - h^2*z^6/45

def error (x h z : ℝ) := standardLog x h z - expansion x h z

theorem error_eq (z x : ℝ) (hh : 0 ≤ h) :
    error x h z = -residual x h - (loss x 0 z - gammaLoss x z) -
      (loss x h z-loss x 0 z-extraLoss x h z) := by
  unfold error expansion residual loss gammaLoss extraLoss
  rw [standard_peak x hh]
  ring

theorem error_bound :
    ∃ C : ℝ, 0 ≤ C ∧ ∀ x h z : ℝ, 0 ≤ h → |error x h z| ≤
      C*(x^2+h)^3 + 37*(|x|+h)^3*(env (radius x h) z)^10 := by
  obtain ⟨C,hC,H⟩ := residual_cubic
  refine ⟨C,hC,fun x h z hh ↦ ?_⟩
  have W := Window.canonical x z hh
  let B := env (radius x h) z
  have hb : 0 < B := W.pos
  have hp : B^7 ≤ B^10 := pow_le_pow_right₀ W.one (by decide)
  have hx : |x| ≤ |x|+h := le_add_of_nonneg_right hh
  have ht : h ≤ |x|+h := le_add_of_nonneg_left (abs_nonneg _)
  rw [error_eq z x hh]
  refine (abs_sub _ _).trans ((add_le_add (abs_sub _ _) (extra_loss_error W)).trans ?_)
  rw [abs_neg]
  have ha : |loss x 0 z - gammaLoss x z| ≤ 2*(|x|+h)^3*B^10 :=
    (gamma_loss_error W).trans (by change 2*|x|^3*B^7 ≤ _; gcongr)
  have he : 35*h*(|x|+h)^2*B^10 ≤ 35*(|x|+h)*(|x|+h)^2*B^10 := by gcongr
  change _ + 35*h*(|x|+h)^2*B^10 ≤ _ + 37*(|x|+h)^3*B^10
  linarith only [ha,he,H x h hh]

/-- The error of the likelihood difference vanishes proportionally to
height, with no lower bound on the positive height. -/
theorem error_retract {ε : ℝ} (he : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ x h z : ℝ, 0 ≤ h → x^2+h < δ →
      |error x h z - error x 0 z| ≤
        h*(ε*(x^2+h) + 35*(|x|+h)^2*(env (radius x h) z)^10) := by
  obtain ⟨δ,hd,H⟩ := residual_retract he
  refine ⟨δ,hd,fun x h z hh hr ↦ ?_⟩
  have A := abs_le.mp (extra_loss_error (Window.canonical x z hh))
  have B := abs_le.mp (H x h hh hr)
  rw [error_eq z x hh,error_eq z x le_rfl,abs_le]
  simp only [extraLoss,neg_zero,zero_mul,mul_zero,zero_div,add_zero] at A ⊢
  constructor <;> linarith only [A.1,A.2,B.1,B.2]

theorem gamma_error_move (W : Window x h B z) {w : ℝ} (hw : |w| ≤ |z|) :
    |error x 0 z - error x 0 w| ≤ 2*|x|^3*B^6*|z-w| := by
  obtain ⟨g,H⟩ := profile x le_rfl
  let F := fun t ↦ loss x 0 t - gammaLoss x t
  have D (t : ℝ) : HasDerivAt F (g t-gammaSlope x t) t :=
    (loss_deriv H t).sub (gammaLoss_deriv x t)
  have K : |F z-F w| ≤ 2*|x|^3*B^6*|z-w| :=
    Convex.norm_image_sub_le_of_norm_deriv_le
      (fun t _ ↦ (D t).differentiableAt)
      (fun t (ht : t ∈ Icc (-|z|) |z|) ↦ by
        rw [(D t).deriv]; exact gamma_slope_error H (W.restrict (abs_le.mpr ht)))
      (convex_Icc _ _) (abs_le.mp hw) (abs_le.mp le_rfl)
  rw [error_eq z x le_rfl,error_eq w x le_rfl,abs_le]
  unfold F at K
  simp [extraLoss]
  constructor <;> linarith only [(abs_le.mp K).1,(abs_le.mp K).2]

/-- Moving to height zero at fixed adjusted log scale sends z to
exp(-h/2) z. The bound holds for this actual comparison as well. -/
theorem adjusted_error {ε : ℝ} (he : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ x h z : ℝ, 0 ≤ h → x^2+h < δ →
      |error x h z - error x 0 (exp (-h/2)*z)| ≤
        h*(ε*(x^2+h) + 36*(|x|+h)^2*(env (radius x h) z)^10) := by
  obtain ⟨δ,hd,H⟩ := error_retract he
  refine ⟨min δ 1,by positivity,fun x h z hh hr ↦ ?_⟩
  obtain ⟨hδ,h1⟩ := lt_min_iff.mp hr
  have hx : |x| ≤ 1 := by nlinarith [sq_abs x,abs_nonneg x]
  have hc : exp (-h/2) ≤ 1 := exp_le_one_iff.mpr (by linarith)
  have hw : |exp (-h/2)*z| ≤ |z| := by
    rw [abs_mul,abs_of_pos (exp_pos _)]
    exact mul_le_of_le_one_left (abs_nonneg _) hc
  let B := env (radius x h) z
  have W : Window x h B z := Window.canonical x z hh
  have hB := W.pos
  have hm : |z-exp (-h/2)*z| ≤ h/2*B := by
    rw [← one_sub_mul,abs_mul,abs_of_nonneg (sub_nonneg.mpr hc)]
    exact mul_le_mul (by linarith [add_one_le_exp (-h/2)]) W.size (abs_nonneg _) (by positivity)
  have hk : |x|^3 ≤ (|x|+h)^2 := by
    rw [pow_succ]
    exact (mul_le_of_le_one_right (sq_nonneg _) hx).trans (by gcongr; linarith)
  have hb : B^7 ≤ B^10 := pow_le_pow_right₀ W.one (by decide)
  have A := gamma_error_move W hw
  have A' : |error x 0 z-error x 0 (exp (-h/2)*z)| ≤ h*(|x|+h)^2*B^10 := by
    calc
      _ ≤ 2*|x|^3*B^6*(h/2*B) := A.trans (by gcongr)
      _ = h*|x|^3*B^7 := by ring
      _ ≤ _ := by gcongr
  have he' := H x h z hh hδ
  apply (abs_sub_le _ (error x 0 z) _).trans
  unfold B at A'
  linarith only [A',he']

end
end Asymptotics.GB2Normal
end
