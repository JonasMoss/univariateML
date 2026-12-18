module

public import Asymptotics.Families.GB2NormalPeak
public import Asymptotics.Families.LeftGB2ModeJets
public import Asymptotics.Families.GB2GammaCompletion
import all Asymptotics.Special.Binet
import all Asymptotics.Families.GB2PowerConfine
import all UnivariateML.Family.GBTGB2

set_option linter.style.header false

/-! # The physical GB2 likelihood in signed skew and height

All three branches have unit curvature in standardized log observations.
The same Binet cost gives their exact modal value. No ratio of divergent
shapes appears in the cost.

## Deviations

The chart uses log observations, or logs of excesses above a held minimum.
The sample Jacobian is constant across trials. Height is nonnegative.
-/

@[expose] public section
open Real Set
namespace Asymptotics.GB2Normal
open GB2 Binet LeftGB2ModeJets
noncomputable section

def shape (x h : ℝ) := (invShape x h)⁻¹
def shift (x h : ℝ) := -log (shape x h / shape (-x) h) / (2 * radius x h)
def gammaShape (x : ℝ) := (4*x^2)⁻¹

def standardLog (x h z : ℝ) :=
  if 0 < h then GB2LogLaw.logDensity (shift x h) (2*radius x h) (shape x h) (shape (-x) h) z
  else if x = 0 then -log (2*π)/2 - z^2/2
  else log (2*|x|) - log (Gamma (gammaShape x)) +
    gammaShape x * (log (gammaShape x) - 2*x*z) - gammaShape x * exp (-2*x*z)

def logDensity (M S x h y : ℝ) := standardLog x h ((y-M)/S) - log S

variable {x h S : ℝ}

theorem shape_pos (x : ℝ) (hh : 0 < h) : 0 < shape x h := inv_pos.mpr (invShape_pos x hh)

theorem power_pos (x : ℝ) (hh : 0 < h) : 0 < 2 * radius x h := by
  unfold radius; positivity

theorem shape_mul (x : ℝ) (hh : 0 < h) :
    2 * radius x h * shape x h * h = radius x h + x := by
  have he : (radius x h + x)*(radius x h - x) = h := by
    nlinarith only [radius_sq x hh.le]
  have hi := (invShape_pos x hh).ne'
  rw [shape,mul_right_comm,← div_eq_mul_inv,div_eq_iff hi,invShape]
  linear_combination -2 * radius x h * he

theorem shape_sum (x : ℝ) (hh : 0 < h) :
    shape x h + shape (-x) h = h⁻¹ := by
  have he := shape_mul (-x) hh
  rw [radius_neg] at he
  apply mul_left_cancel₀ (power_pos x hh).ne'
  apply mul_right_cancel₀ hh.ne'
  rw [mul_add,add_mul,shape_mul x hh,he,mul_assoc,inv_mul_cancel₀ hh.ne']
  ring

theorem shape_precision (x : ℝ) (hh : 0 < h) :
    precision (2*radius x h) (shape x h) (shape (-x) h) = 1 := by
  rw [precision,shape_sum x hh,div_eq_iff (inv_ne_zero hh.ne'),one_mul,
    shape,shape,mul_assoc,← mul_inv,invShape_mul x hh.le,mul_inv_rev]
  rw [show (2*radius x h)^2 = 4*(x^2+h) by rw [mul_pow,radius_sq x hh.le]; ring]
  field_simp

theorem shape_mode (x h : ℝ) :
    mode (shift x h) (2*radius x h) (shape x h) (shape (-x) h) = 0 := by
  unfold shift mode
  ring

/-- Physical power, two beta shapes and raw scale on the positive excess. -/
def physical (M S x h : ℝ) : GB2.Parameter :=
  !₂[2*radius x h/S,shape x h,shape (-x) h,exp (M+S*shift x h)]

theorem physical_mem (M x : ℝ) (hS : 0 < S) (hh : 0 < h) :
    physical M S x h ∈ GB2.domain :=
  ⟨div_pos (power_pos x hh) hS,shape_pos x hh,shape_pos (-x) hh,exp_pos _⟩

theorem finite_eq (M x y : ℝ) (hS : 0 < S) (hh : 0 < h) :
    logDensity M S x h y = GB2.logDensity y (physical M S x h) := by
  rw [logDensity,standardLog,ite_eq_left hh]
  change _ = GB2LogLaw.logDensity (log (exp (M+S*shift x h))) (2*radius x h/S)
    (shape x h) (shape (-x) h) y
  rw [log_exp,GB2LogLaw.logDensity_eq,GB2LogLaw.logDensity_eq,
    log_div (power_pos x hh).ne' hS.ne',
    show 2*radius x h/S*(y-(M+S*shift x h)) =
      2*radius x h*((y-M)/S-shift x h) by field_simp; ring]
  ring

/-- Either log-gamma orientation. The positive skew branch uses reflected data. -/
theorem gamma_eq (M y : ℝ) (hS : 0 < S) (hx : x ≠ 0) {e : ℝ}
    (he : |x| * e = -x) :
    logDensity M S x 0 y = GB2GammaCompletion.baseLog (e*y)
      (2*|x|/S,gammaShape x,e*M,0) := by
  simp only [logDensity,standardLog,lt_self_iff_false,hx,ite_false,
    GB2GammaCompletion.baseLog,GB2GammaCompletion.Y]
  rw [log_div (by positivity) hS.ne',
    show 2*|x|/S*(e*y-e*M) = -2*x*((y-M)/S) by
      rw [← mul_sub,div_mul_eq_mul_div,mul_assoc 2,← mul_assoc |x|,he]; ring]
  rw [show -2*x*((y-M)/S) = -(2*x*((y-M)/S)) by ring]
  ring

private theorem peak_identity {a p q : ℝ} (v : ℝ) (ha : 0 < a) (hp : 0 < p) (hq : 0 < q) :
    GB2LogLaw.logDensity v a p q (mode v a p q) =
      log (precision a p q)/2 - log (2*π)/2 -
        (remainder p + remainder q - remainder (p+q)) := by
  have hs := add_pos hp hq
  have he : a*(mode v a p q-v) = log (p/q) := by unfold mode; field_simp; ring
  rw [GB2LogLaw.logDensity_eq,he,exp_log (div_pos hp hq),
    show 1+p/q = (p+q)/q by field_simp; ring,
    log_div hp.ne' hq.ne',log_div hs.ne' hq.ne']
  unfold UnivariateML.Beta.logBeta UnivariateML.Beta.normalizer precision remainder
  rw [log_div (mul_pos (Gamma_pos_of_pos hp) (Gamma_pos_of_pos hq)).ne'
    (Gamma_pos_of_pos hs).ne',
    log_mul (Gamma_pos_of_pos hp).ne' (Gamma_pos_of_pos hq).ne',
    log_div (by positivity) hs.ne',
    log_mul (by positivity : a^2*p≠0) hq.ne',log_mul (by positivity : a^2≠0) hp.ne',
    log_pow]
  ring

theorem cost_face (x : ℝ) : cost x 0 = seam (4*x^2) := by
  have h : radius x 0 = |x| := by simp [radius,sqrt_sq_eq_abs]
  simp only [cost,invShape,radius_neg,h,seam_zero,sub_zero]
  rcases le_total 0 x with hx|hx
  · rw [abs_of_nonneg hx,sub_self,mul_zero,seam_zero,zero_add]
    congr 1; ring
  rw [abs_of_nonpos hx,sub_self,mul_zero,seam_zero,add_zero]
  congr 1; ring

theorem standard_peak (x : ℝ) (hh : 0 ≤ h) :
    standardLog x h 0 = -log (2*π)/2 - cost x h := by
  rcases hh.eq_or_lt with rfl|hp
  · rw [cost_face]
    by_cases hx : x = 0
    · simp [standardLog,hx,seam_zero]
    have hx2 : 0 < 4*x^2 := by positivity
    have hg : log (4*x^2) = 2*log (2*|x|) := by
      rw [show 4*x^2 = (2*|x|)^2 by rw [mul_pow,sq_abs]; ring,log_pow]; norm_num
    simp only [standardLog,lt_self_iff_false,hx,ite_false,gammaShape,mul_zero,
      sub_zero,exp_zero,mul_one,← remainder_identity hx2,remainder,log_inv,hg]
    ring
  have he := peak_identity (shift x h) (power_pos x hp) (shape_pos x hp) (shape_pos (-x) hp)
  rw [shape_mode,shape_precision x hp,log_one,shape_sum x hp,
    remainder_identity hp,shape,shape,remainder_identity (invShape_pos x hp),
    remainder_identity (invShape_pos (-x) hp)] at he
  rw [standardLog,ite_eq_left hp]
  unfold cost
  unfold shape
  rw [he]
  ring

theorem peak (M S x : ℝ) (hh : 0 ≤ h) :
    logDensity M S x h M = -log (2*π)/2 - log S - x^2/3 - h/4 - residual x h := by
  rw [logDensity,sub_self,zero_div,standard_peak x hh,residual]
  ring

/-- Every finite physical trial occurs in the chart, including arbitrarily
unbalanced shapes. The reported height is the reciprocal total shape. -/
theorem covers (q : GB2.Parameter) (hq : q ∈ GB2.domain) :
    ∃ M S x : ℝ, 0 < S ∧ physical M S x ((q 1 + q 2)⁻¹) = q := by
  obtain ⟨ha,hp,hb,hb'⟩ := hq
  let r := √((q 1 + q 2)/(4*q 1*q 2))
  let t := (q 1 - q 2)/(q 1 + q 2)
  let x := r*t
  let h := (q 1 + q 2)⁻¹
  have hs := add_pos hp hb
  have hr : 0 < r := by unfold r; positivity
  have hsq : r^2 = (q 1 + q 2)/(4*q 1*q 2) := sq_sqrt (by positivity)
  have he : radius x h = r := by
    have H : x^2 + h = r^2 := by
      rw [show x^2 = r^2*t^2 by exact mul_pow _ _ _,hsq]
      unfold t h
      field_simp
      ring
    rw [radius,H,sqrt_sq hr.le]
  have h1 : shape x h = q 1 := by
    rw [shape,invShape,he,inv_eq_iff_eq_inv]
    change 2*r*(r-r*t) = _
    rw [show 2*r*(r-r*t) = 2*r^2*(1-t) by ring,hsq]
    unfold t; field_simp; ring
  have h2 : shape (-x) h = q 2 := by
    have H := shape_sum x (show 0 < h by unfold h; positivity)
    rw [h1,show h = (q 1 + q 2)⁻¹ from rfl,inv_inv] at H
    linarith
  let S := 2*r/q 0
  refine ⟨log (q 3)-S*shift x h,S,x,by unfold S; positivity,?_⟩
  change physical _ _ _ h = q
  ext i
  fin_cases i
  · change 2*radius x h/S = q 0
    rw [he]; unfold S; field_simp
  · exact h1
  · exact h2
  · change exp (log (q 3)-S*shift x h+S*shift x h) = q 3
    rw [sub_add_cancel,exp_log hb']

end
end Asymptotics.GB2Normal
end
