module
public import Asymptotics.Families.BhattHeldNormalWidth
import all Asymptotics.Families.BhattHeldNormalWidth
import all Asymptotics.Families.BhattNormalLogTaylor
import all Asymptotics.Families.BhattNormalContrast
import all Asymptotics.Families.Bhatt
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.Calculus.Deriv.Prod
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ContDiff ENNReal NNReal
namespace Asymptotics.Supp3BhattVarianceChart
open Bhatt BhattNormalContrast BhattNormalLogTaylor BhattHeldNormalWidth

noncomputable def scale (t : ℝ) := (sqrt (1+t^2/3))⁻¹
noncomputable def width (t : ℝ) := t*scale t
noncomputable def score (x : ℝ) := -(x^4-6*x^2+3)/180

theorem scale_pos (t : ℝ) : 0<scale t := by unfold scale; positivity

theorem variance_identity (t : ℝ) :
    (scale t)^2+(width t)^2/3=1 := by
  have h : 0<1+t^2/3 := by positivity
  unfold width
  simp only [mul_pow,scale,inv_pow,sq_sqrt h.le]
  field_simp

/-- Exact cancellation of the second-order width contribution after
variance matching. The remaining quartic coefficient is the negative
fourth Hermite polynomial divided by 180. -/
theorem matched_polynomial (x t : ℝ) :
    let z := x*sqrt (1+t^2/3)
    t^2*widthSqScore z+t^4*quartic z-x^2*t^2/6+t^2/6-t^4/36 =
      t^4*score x-t^6*(x^4+2*x^2)/270-t^8*x^4/1620 := by
  dsimp only
  rw [quartic_eq]
  unfold widthSqScore score
  have hs := sq_sqrt (show 0≤1+t^2/3 by positivity)
  have hz : (x*sqrt (1+t^2/3))^2=x^2*(1+t^2/3) := by rw [mul_pow,hs]
  rw [show (x*sqrt (1+t^2/3))^4=((x*sqrt (1+t^2/3))^2)^2 by ring,hz]
  ring

theorem physical_contrast {t : ℝ} (ht : 0≤t) (x : ℝ) :
    fitLog x (width t,0,scale t)-fitLog x (0,0,1)=
      H (x*sqrt (1+t^2/3)) t-x^2*t^2/6+log (1+t^2/3)/2 := by
  have hs := scale_pos t
  have hp : 0<1+t^2/3 := by positivity
  have hsp : 0<sqrt (1+t^2/3) := sqrt_pos.mpr hp
  have hw : 0≤width t := mul_nonneg ht hs.le
  rw [standardize_log hs hw]
  have hwidth : width t/scale t=t := by unfold width; field_simp
  have hz : (x-0)/scale t=x*sqrt (1+t^2/3) := by simp [scale,div_inv_eq_mul]
  rw [hwidth,hz]
  let z := x*sqrt (1+t^2/3)
  have hC := contrast_eq ht z
  change ℓ z t-ℓ z 0=H z t at hC
  have hN (y : ℝ) : ℓ y 0= -y^2/2-log (sqrt (2*π)) := by
    unfold ℓ fitLog
    rw [normal_member]
    simp only [sub_zero,div_one]
    rw [UnivariateML.SkewLSGaussian.phi_formula]
    rw [log_mul (by positivity : (1 / sqrt (2 * π)) ≠ 0) (exp_pos _).ne', log_div one_ne_zero (sqrt_pos.mpr (by positivity)).ne',log_one,log_exp]
    ring
  have hN' : fitLog x (0,0,1)=ℓ x 0 := rfl
  rw [hN']
  have hlog : log (scale t)=-log (1+t^2/3)/2 := by
    unfold scale
    rw [log_inv,log_sqrt hp.le]
    ring
  change ℓ z t-log (scale t)-ℓ x 0=_
  rw [hlog,hN x]
  have hz2 : z^2=x^2*(1+t^2/3) := by dsimp [z]; rw [mul_pow,sq_sqrt hp.le]
  rw [hN z] at hC
  linarith only [hC,hz2]

theorem log_second_bound {u : ℝ} (hu : 0≤u) (hu1 : u≤1) :
    |log (1+u)-u+u^2/2|≤u^3 := by
  rcases hu.eq_or_lt with h|h
  · subst u; norm_num
  have hR := Binet.logQuot_remainder_bound hu
  rw [Binet.logQuot_formula h.ne'] at hR
  have hmul := mul_le_mul_of_nonneg_right hR hu
  rw [←abs_of_nonneg hu,←abs_mul,abs_of_nonneg hu] at hmul
  have he : (log (1+u)/u-(1-u/2+u^2/3))*u =
      log (1+u)-u+u^2/2-u^3/3 := by field_simp [h.ne']; ring
  rw [he] at hmul
  have hL := abs_sub_le (log (1+u)-u+u^2/2) (u^3/3) 0
  rw [sub_zero,sub_zero,abs_of_nonneg (by positivity : 0≤u^3/3)] at hL
  have hp : u^4≤u^3 := by
    rw [pow_succ]
    exact mul_le_of_le_one_right (by positivity) hu1
  nlinarith only [hmul,hL,hp]

/-- Actual log likelihood, with the variance fixed to one, has the
quartic Hermite score and an observation-dependent fifth-order error. -/
theorem quartic_log_bound {t : ℝ} (ht : t∈Icc (0:ℝ) 1) (x : ℝ) :
    |fitLog x (width t,0,scale t)-fitLog x (0,0,1)-t^4*score x|≤
      (500*(B (x*sqrt (1+t^2/3)))^5+(x^4+2*x^2)/270+x^4/1620+1)*t^5 := by
  let z := x*sqrt (1+t^2/3)
  have hT := log_taylor_bound (z:=z) ht
  have hP := matched_polynomial x t
  change t^2*widthSqScore z+t^4*quartic z-x^2*t^2/6+t^2/6-t^4/36 =
      t^4*score x-t^6*(x^4+2*x^2)/270-t^8*x^4/1620 at hP
  have h2 : t^2≤1 := by nlinarith [mul_nonneg ht.1 (sub_nonneg.mpr ht.2)]
  have hL := log_second_bound (u:=t^2/3) (by positivity) (by linarith)
  have hL' : |log (1+t^2/3)/2-t^2/6+t^4/36|≤t^6/54 := by
    have he : log (1+t^2/3)/2-t^2/6+t^4/36 =
        (log (1+t^2/3)-t^2/3+(t^2/3)^2/2)/2 := by ring
    rw [he,abs_div,abs_of_pos (by norm_num : (0:ℝ)<2)]
    calc
      _ ≤ (t^2/3)^3/2 := div_le_div_of_nonneg_right hL (by norm_num)
      _ = _ := by ring
  rw [physical_contrast ht.1]
  change |H z t-x^2*t^2/6+log (1+t^2/3)/2-t^4*score x|≤_
  rw [show H z t-x^2*t^2/6+log (1+t^2/3)/2-t^4*score x=
      (H z t-t^2*widthSqScore z-t^4*quartic z)+
      (log (1+t^2/3)/2-t^2/6+t^4/36)-
      (t^6*(x^4+2*x^2)/270+t^8*x^4/1620) by linarith only [hP]]
  refine (abs_sub _ _).trans ?_
  rw [abs_of_nonneg (by positivity : 0≤t^6*(x^4+2*x^2)/270+t^8*x^4/1620)]
  have h6 : t^6≤t^5 := pow_le_pow_of_le_one ht.1 ht.2 (by norm_num)
  have h8 : t^8≤t^5 := pow_le_pow_of_le_one ht.1 ht.2 (by norm_num)
  have hE := (abs_add_le _ _).trans (add_le_add hT hL')
  have hE6 := mul_le_mul_of_nonneg_right h6 (show 0≤(x^4+2*x^2)/270 by positivity)
  have hE8 := mul_le_mul_of_nonneg_right h8 (show 0≤x^4/1620 by positivity)
  change _ ≤ (500*(B z)^5+(x^4+2*x^2)/270+x^4/1620+1)*t^5
  nlinarith only [hE,hE6,hE8,h6,pow_nonneg ht.1 5]

theorem score_moments :
    (∫ x, score x ∂gaussianReal 0 1)=0 ∧
    (∫ x, (x^2-1)*score x ∂gaussianReal 0 1)=0 ∧
    (∫ x, (score x)^2 ∂gaussianReal 0 1)=1/1350 := by
  obtain ⟨m2,m4,m6,m8⟩ := Face.StudentT.gaussian_even_moments
  let μ := gaussianReal 0 1
  have i2 := Face.StudentT.gaussian_power_integrable 2
  have i4 := Face.StudentT.gaussian_power_integrable 4
  have i6 := Face.StudentT.gaussian_power_integrable 6
  have i8 := Face.StudentT.gaussian_power_integrable 8
  have ic (a : ℝ) : Integrable (fun _ : ℝ ↦ a) μ := integrable_const _
  have h42 := i4.sub (i2.const_mul 6)
  have h64 := i6.sub (i4.const_mul 7)
  have h642 := h64.add (i2.const_mul 9)
  have h86 := i8.sub (i6.const_mul 12)
  have h864 := h86.add (i4.const_mul 42)
  have h8642 := h864.sub (i2.const_mul 36)
  have e42 := integral_add h42 (ic 3)
  have e642 := integral_sub h642 (ic 3)
  have e64 := integral_add h64 (i2.const_mul 9)
  have e8642 := integral_add h8642 (ic 9)
  have e864 := integral_sub h864 (i2.const_mul 36)
  have e86 := integral_add h86 (i4.const_mul 42)
  simp only [Pi.sub_apply,Pi.add_apply] at e42 e642 e64 e8642 e864 e86
  refine ⟨?_,?_,?_⟩
  · rw [show score=fun x ↦ (-1/180)*(x^4-6*x^2+3) by funext x; unfold score;ring,
      integral_const_mul,e42,integral_sub i4 (i2.const_mul 6),
      integral_const_mul,m4,m2,integral_const]
    norm_num
  · rw [show (fun x ↦ (x^2-1)*score x)=fun x ↦ (-1/180)*(x^6-7*x^4+9*x^2-3) by
        funext x; unfold score;ring,
      integral_const_mul,e642,e64,
      integral_sub i6 (i4.const_mul 7),integral_const_mul,integral_const_mul,m6,m4,m2,integral_const]
    norm_num
  · rw [show (fun x ↦ (score x)^2)=fun x ↦ (1/32400)*(x^8-12*x^6+42*x^4-36*x^2+9) by
        funext x; unfold score;ring,
      integral_const_mul,e8642,e864,
      e86,integral_sub i8 (i6.const_mul 12),
      integral_const_mul,integral_const_mul,integral_const_mul,m8,m6,m4,m2,integral_const]
    norm_num

theorem H_joint_smooth (n : ℕ∞) :
    ContDiff ℝ n (fun p : ℝ×ℝ ↦ H p.1 p.2) := by
  let f (q : ℝ×ℝ) (u : ℝ) := kernel q.1 q.2 u
  have hF : ContDiff ℝ n f.uncurry := by unfold f Function.uncurry kernel; fun_prop
  have hi := hF.parametric_integral (μ:=volume) isCompact_Icc
    (show Ioc (-1:ℝ) 1⊆Icc (-1:ℝ) 1 from Ioc_subset_Icc_self)
    (by simp : volume (Ioc (-1:ℝ) 1)≠⊤)
  have ha : ContDiff ℝ n (fun p : ℝ×ℝ ↦ average p.1 p.2) := by
    have h := hi.div_const (2:ℝ)
    convert h using 1
    funext q
    unfold BhattNormalContrast.average
    rw [intervalIntegral.integral_of_le (by norm_num : (-1:ℝ)≤1)]
  exact ha.log (fun q ↦ (average_pos q.1 q.2).ne')

/-- The width derivative itself has a uniform third-order expansion.
This is stronger than differentiating a pointwise remainder bound. -/
theorem width_derivative_taylor {z t : ℝ} (ht : t∈Icc (0:ℝ) 1) :
    |R1 z t-2*t*widthSqScore z-4*t^3*quartic z|≤500*(B z)^5*t^4 := by
  have hD1 : deriv (R1 z)=H2 z := funext fun t ↦ (H1_deriv z t).deriv
  have hD2 : deriv (H2 z)=H3 z := funext fun t ↦ (H2_deriv z t).deriv
  have hD3 : deriv (H3 z)=H4 z := funext fun t ↦ (H3_deriv z t).deriv
  have hD4 : deriv (H4 z)=H5 z := funext fun t ↦ (H4_deriv z t).deriv
  have hdiff : ContDiff ℝ 4 (R1 z) := by
    have h := H_contDiff_five z
    rw [show (5:ℕ∞ω)=4+1 by rfl,contDiff_succ_iff_deriv,
      show deriv (BhattNormalLogTaylor.H z)=R1 z from funext fun t ↦ (H_deriv z t).deriv] at h
    exact h.2.2
  have hwithin (j : ℕ) (hj : j≤4) (u : ℝ) (hu : u∈Icc (0:ℝ) 1) :
      iteratedDerivWithin j (R1 z) (Icc 0 1) u=iteratedDeriv j (R1 z) u :=
    iteratedDerivWithin_eq_iteratedDeriv (uniqueDiffOn_Icc (by norm_num))
      (hdiff.of_le (by exact_mod_cast hj)).contDiffAt hu
  have hiter (u : ℝ) : iteratedDeriv 4 (R1 z) u=H5 z u := by
    rw [iteratedDeriv_succ',iteratedDeriv_succ',iteratedDeriv_succ',iteratedDeriv_one,hD1,hD2,hD3,hD4]
  have hbound (u : ℝ) (hu : u∈Icc (0:ℝ) 1) :
      ‖iteratedDerivWithin 4 (R1 z) (Icc 0 1) u‖≤500*(B z)^5 := by
    rw [hwithin 4 le_rfl u hu,hiter,Real.norm_eq_abs]
    exact H5_bound (by rw [abs_of_nonneg hu.1]; exact hu.2)
  have h := taylor_mean_remainder_bound (n:=3) hdiff.contDiffOn ht hbound
  obtain ⟨_,h1,h2,h3,h4⟩ := H_zero_derivs z
  have hpoly : taylorWithinEval (R1 z) 3 (Icc 0 1) 0 t =
      2*t*widthSqScore z+4*t^3*quartic z := by
    rw [taylor_within_apply]
    simp only [Finset.sum_range_succ,Finset.sum_range_zero,zero_add]
    rw [hwithin 0 (by decide) 0 (by constructor <;> norm_num),
      hwithin 1 (by decide) 0 (by constructor <;> norm_num),
      hwithin 2 (by decide) 0 (by constructor <;> norm_num),
      hwithin 3 (by decide) 0 (by constructor <;> norm_num)]
    simp only [iteratedDeriv_succ',iteratedDeriv_one,iteratedDeriv_zero,hD1,hD2,hD3]
    norm_num [h1,h2,h3,h4,widthSqScore,quartic,smul_eq_mul]
    ring
  rw [hpoly,Real.norm_eq_abs] at h
  rw [show R1 z t-2*t*widthSqScore z-4*t^3*quartic z =
    R1 z t-(2*t*widthSqScore z+4*t^3*quartic z) by ring]
  norm_num [Nat.factorial] at h
  exact h.trans (div_le_self (by have := ht.1; have := B_pos z; positivity) (by norm_num))

noncomputable def moment1 (z t : ℝ) :=
  ((∫ u in (-1:ℝ)..1,u*kernel z t u)/2)/BhattNormalContrast.average z t

noncomputable def momentD (z t : ℝ) :=
  ((∫ u in (-1:ℝ)..1,u*kernelD z t u)/2)/BhattNormalContrast.average z t

noncomputable def momentDD (z t : ℝ) :=
  ((∫ u in (-1:ℝ)..1,u*kernelDD z t u)/2)/BhattNormalContrast.average z t

theorem moment1_deriv (z t : ℝ) :
    HasDerivAt (moment1 z) (momentD z t-moment1 z t*R1 z t) t := by
  have h := differentiate_average (F:=fun t u ↦ u*kernel z t u)
    (G:=fun t u ↦ u*kernelD z t u)
    (by unfold kernel; fun_prop) (by unfold kernelD kernel; fun_prop)
    (fun t u ↦ (kernel_deriv z t u).const_mul u) t
  unfold moment1 momentD
  exact ratio_deriv (z:=z) (t:=t)
    (F:=fun t ↦ (∫ u in (-1:ℝ)..1,u*kernel z t u)/2)
    (G:=fun t ↦ (∫ u in (-1:ℝ)..1,u*kernelD z t u)/2) h

theorem momentD_deriv (z t : ℝ) :
    HasDerivAt (momentD z) (momentDD z t-momentD z t*R1 z t) t := by
  have h := differentiate_average (F:=fun t u ↦ u*kernelD z t u)
    (G:=fun t u ↦ u*kernelDD z t u)
    (by unfold kernelD kernel; fun_prop) (by unfold kernelDD kernel; fun_prop)
    (fun t u ↦ (kernelD_deriv z t u).const_mul u) t
  unfold momentD momentDD
  exact ratio_deriv (z:=z) (t:=t)
    (F:=fun t ↦ (∫ u in (-1:ℝ)..1,u*kernelD z t u)/2)
    (G:=fun t ↦ (∫ u in (-1:ℝ)..1,u*kernelDD z t u)/2) h

noncomputable def momentPrime (z t : ℝ) := momentD z t-moment1 z t*R1 z t
noncomputable def momentSecond (z t : ℝ) :=
  momentDD z t-2*momentD z t*R1 z t+moment1 z t*(R1 z t)^2-moment1 z t*H2 z t

theorem momentPrime_deriv (z t : ℝ) :
    HasDerivAt (momentPrime z) (momentSecond z t) t := by
  convert (momentD_deriv z t).sub ((moment1_deriv z t).mul (H1_deriv z t)) using 1
  · rfl
  · unfold momentSecond
    ring

theorem moment_bounds {z t : ℝ} (ht : |t|≤1) :
    |moment1 z t|≤1 ∧ |momentD z t|≤B z ∧ |momentDD z t|≤2*(B z)^2 := by
  refine ⟨?_,?_,?_⟩
  · unfold moment1
    apply average_ratio_bound (by unfold kernel; fun_prop)
    intro u hu
    rw [abs_mul,abs_of_nonneg (show 0≤kernel z t u from (exp_pos _).le)]
    exact mul_le_mul_of_nonneg_right (abs_le.mpr hu) (exp_pos _).le
  · unfold momentD
    apply average_ratio_bound (by unfold kernelD kernel;fun_prop)
    intro u hu
    unfold kernelD
    rw [abs_mul,abs_mul,abs_of_nonneg (show 0≤kernel z t u from (exp_pos _).le),←mul_assoc]
    exact mul_le_mul_of_nonneg_right
      ((mul_le_mul_of_nonneg_right (abs_le.mpr hu) (abs_nonneg _)).trans (by simpa using slope_bound ht hu))
      (exp_pos _).le
  · unfold momentDD
    apply average_ratio_bound (by unfold kernelDD kernel;fun_prop)
    intro u hu
    unfold kernelDD
    rw [abs_mul,abs_mul,abs_of_nonneg (show 0≤kernel z t u from (exp_pos _).le),←mul_assoc]
    apply mul_le_mul_of_nonneg_right _ (exp_pos _).le
    have hu' : |u|≤1 := abs_le.mpr hu
    have h : |(-z*u-t*u^2)^2-u^2|≤(B z)^2+1 := by
      refine (abs_sub _ _).trans (add_le_add ?_ ?_)
      · rw [abs_pow]; exact pow_le_pow_left₀ (abs_nonneg _) (slope_bound ht hu) 2
      · rw [abs_pow]; simpa using pow_le_pow_left₀ (abs_nonneg _) hu' 2
    have hB : 1≤B z := B_ge_one z
    calc
      _ ≤ 1*|(-z*u-t*u^2)^2-u^2| := mul_le_mul_of_nonneg_right hu' (abs_nonneg _)
      _ ≤ 2*(B z)^2 := by rw [one_mul]; nlinarith only [h,one_le_pow₀ (n:=2) hB]

theorem moment_second_bound {z t : ℝ} (ht : |t|≤1) :
    |momentSecond z t|≤8*(B z)^2 := by
  obtain ⟨h0,h1,h2⟩ := moment_bounds (z:=z) ht
  obtain ⟨r1,r2,_,_,_⟩ := R_bounds (z:=z) ht
  have hH : |H2 z t|≤3*(B z)^2 := by
    unfold H2
    exact (abs_sub _ _).trans (by rw [abs_pow]; nlinarith only [r2,pow_le_pow_left₀ (abs_nonneg _) r1 2])
  unfold momentSecond
  refine (abs_sub _ _).trans ((add_le_add (abs_add_le _ _) le_rfl).trans ?_)
  refine (add_le_add (add_le_add (abs_sub _ _) le_rfl) le_rfl).trans ?_
  simp only [abs_mul,abs_pow]
  norm_num
  have h12 : |momentD z t| * |R1 z t|≤(B z)^2 := by
    rw [pow_two]
    exact mul_le_mul h1 r1 (abs_nonneg _) (B_pos z).le
  have hr : |R1 z t|^2≤(B z)^2 := pow_le_pow_left₀ (abs_nonneg _) r1 2
  have hm : |moment1 z t| * |R1 z t|^2≤(B z)^2 :=
    (mul_le_mul_of_nonneg_right h0 (sq_nonneg _)).trans_eq (one_mul _)|>.trans hr
  have hm' : |moment1 z t| * |H2 z t|≤3*(B z)^2 :=
    ((mul_le_mul_of_nonneg_right h0 (abs_nonneg _)).trans_eq (one_mul _)).trans hH
  rw [sq_abs] at hm
  nlinarith only [h2,h12,hm,hm']

theorem moment_at_zero (z : ℝ) : moment1 z 0=0 ∧ momentPrime z 0= -z/3 := by
  have hker (u : ℝ) : kernel z 0 u=1 := by simp [kernel]
  have hkerD (u : ℝ) : u*kernelD z 0 u= -z*u^2 := by simp [kernelD,hker]; ring
  have h0 : moment1 z 0=0 := by
    unfold moment1
    simp_rw [hker,mul_one]
    rw [average_zero,integral_id]
    norm_num
  refine ⟨h0,?_⟩
  unfold momentPrime momentD
  rw [h0,zero_mul,sub_zero]
  simp_rw [hkerD]
  rw [average_zero,intervalIntegral.integral_const_mul,integral_pow]
  norm_num
  ring

theorem moment_taylor {z t : ℝ} (ht : t∈Icc (0:ℝ) 1) :
    |moment1 z t+z*t/3|≤8*(B z)^2*t^2 := by
  obtain ⟨h0,h1⟩ := moment_at_zero z
  have hb (u : ℝ) (hu : u∈Icc (0:ℝ) t) : |momentPrime z u+z/3|≤8*(B z)^2*t := by
    have hBd (v : ℝ) (hv : v∈Icc (0:ℝ) t) : ‖momentSecond z v‖≤8*(B z)^2 := by
      rw [Real.norm_eq_abs]
      exact moment_second_bound (z:=z) (t:=v) (by rw [abs_of_nonneg hv.1]; exact hv.2.trans ht.2)
    have h := (convex_Icc (0:ℝ) t).norm_image_sub_le_of_norm_hasDerivWithin_le
      (f:=momentPrime z) (f':=momentSecond z) (C:=8*(B z)^2)
      (fun v _ ↦ (momentPrime_deriv z v).hasDerivWithinAt) hBd
      (show (0:ℝ)∈Icc 0 t from ⟨le_rfl,ht.1⟩) hu
    rw [h1,neg_div,sub_neg_eq_add,sub_zero,Real.norm_eq_abs,Real.norm_of_nonneg hu.1] at h
    exact h.trans (mul_le_mul_of_nonneg_left (by simpa using hu.2) (by positivity))
  have h := (convex_Icc (0:ℝ) t).norm_image_sub_le_of_norm_hasDerivWithin_le
    (fun v _ ↦ ((moment1_deriv z v).add (((hasDerivAt_id v).const_mul z).div_const 3)).hasDerivWithinAt)
    (fun v hv ↦ by simpa [Real.norm_eq_abs,momentPrime] using hb v hv)
    (show (0:ℝ)∈Icc 0 t from ⟨le_rfl,ht.1⟩) (show t∈Icc 0 t from ⟨ht.1,le_rfl⟩)
  change ‖moment1 z t+z*t/3-(moment1 z 0+z*0/3)‖≤8*(B z)^2*t*‖t-0‖ at h
  rw [h0,mul_zero,zero_div,add_zero,sub_zero,sub_zero,Real.norm_eq_abs,Real.norm_of_nonneg ht.1] at h
  simpa [pow_two,mul_assoc] using h

theorem observation_derivative (z t : ℝ) :
    HasDerivAt (fun z ↦ H z t) (-t*moment1 z t) z := by
  have h := differentiate_average (F:=fun z u ↦ kernel z t u)
    (G:=fun z u ↦ (-t*u)*kernel z t u)
    (by unfold kernel; fun_prop) (by unfold kernel; fun_prop)
    (fun z u ↦ by
      have hh : HasDerivAt (fun v : ℝ ↦ -v*t*u-t^2*u^2/2) (-t*u) z := by
        convert ((hasDerivAt_id z).mul_const (-t*u)).sub_const (t^2*u^2/2) using 1
        · funext v; simp [id_eq]; ring
        · simp
      convert hh.exp using 1
      · rfl
      · unfold kernel; ring) z
  have h' := h.log (average_pos z t).ne'
  convert h' using 1
  · rfl
  · unfold moment1 BhattNormalContrast.average
    have he (u : ℝ) : (-t*u)*kernel z t u = -t*(u*kernel z t u) := by ring
    simp_rw [he,intervalIntegral.integral_const_mul]
    ring

theorem H_joint_derivative (z t : ℝ) :
    HasFDerivAt (fun q : ℝ×ℝ ↦ H q.1 q.2)
      ((-t*moment1 z t) • ContinuousLinearMap.fst ℝ ℝ ℝ+
        R1 z t • ContinuousLinearMap.snd ℝ ℝ ℝ) (z,t) := by
  let f := fun q : ℝ×ℝ ↦ H q.1 q.2
  let D := fderiv ℝ f (z,t)
  have hd : HasFDerivAt f D (z,t) :=
    ((H_joint_smooth 1).differentiable (by norm_num) (z,t)).hasFDerivAt
  have hfst : D (1,0)=-t*moment1 z t := by
    have h := hd.comp_hasDerivAt z (HasDerivAt.prodMk (hasDerivAt_id z) (hasDerivAt_const z t))
    exact h.unique (observation_derivative z t)
  have hsnd : D (0,1)=R1 z t := by
    have h := hd.comp_hasDerivAt t (HasDerivAt.prodMk (hasDerivAt_const t z) (hasDerivAt_id t))
    exact h.unique (H_deriv z t)
  apply hd.congr_fderiv
  apply ContinuousLinearMap.ext
  intro v
  rcases v with ⟨a,b⟩
  have h : ((a,b):ℝ×ℝ)=a • ((1,0):ℝ×ℝ)+b • ((0,1):ℝ×ℝ) := by ext <;> simp
  conv_lhs => rw [h,map_add,map_smul,map_smul,hfst,hsnd]
  simp [ContinuousLinearMap.add_apply,ContinuousLinearMap.smul_apply,smul_eq_mul]
  ring

noncomputable def matched (x t : ℝ) :=
  H (x*sqrt (1+t^2/3)) t-x^2*t^2/6+log (1+t^2/3)/2

noncomputable def matchedD (x t : ℝ) :=
  R1 (x*sqrt (1+t^2/3)) t-
    t*moment1 (x*sqrt (1+t^2/3)) t*(x*t/(3*sqrt (1+t^2/3)))-
    x^2*t/3+t/(3*(1+t^2/3))

theorem matched_derivative (x t : ℝ) : HasDerivAt (matched x) (matchedD x t) t := by
  have hw : 0<1+t^2/3 := by positivity
  have hwD : HasDerivAt (fun v : ℝ ↦ 1+v^2/3) (2*t/3) t := by
    convert (((hasDerivAt_id t).pow 2).div_const 3).const_add 1 using 1 <;> simp <;> ring
  have hz : HasDerivAt (fun v : ℝ ↦ x*sqrt (1+v^2/3))
      (x*t/(3*sqrt (1+t^2/3))) t := by
    convert (hwD.sqrt hw.ne').const_mul x using 1
    field_simp [(sqrt_pos.mpr hw).ne']
  have hpair : HasDerivAt (fun v : ℝ ↦ (x*sqrt (1+v^2/3),v))
      (x*t/(3*sqrt (1+t^2/3)),1) t := HasDerivAt.prodMk hz (hasDerivAt_id t)
  let z := x*sqrt (1+t^2/3)
  let d := x*t/(3*sqrt (1+t^2/3))
  have hH : HasDerivAt (fun v : ℝ ↦ H (x*sqrt (1+v^2/3)) v)
      ((-t*moment1 z t)*d+R1 z t) t := by
    have hh := (H_joint_derivative z t).comp_hasDerivAt_of_eq t hpair rfl
    apply hh.congr_deriv
    simp [ContinuousLinearMap.add_apply,ContinuousLinearMap.smul_apply,smul_eq_mul,d]
  have hx : HasDerivAt (fun v : ℝ ↦ x^2*v^2/6) (x^2*t/3) t := by
    convert ((((hasDerivAt_id t).pow 2).const_mul (x^2)).div_const 6) using 1 <;> simp <;> ring
  have hl : HasDerivAt (fun v : ℝ ↦ log (1+v^2/3)/2) (t/(3*(1+t^2/3))) t := by
    apply ((hwD.log hw.ne').div_const 2).congr_deriv
    field_simp [hw.ne']
  have h := (hH.sub hx).add hl
  apply h.congr_deriv
  unfold matchedD
  change (-t*moment1 z t)*d+R1 z t-x^2*t/3+t/(3*(1+t^2/3))=
    R1 z t-t*moment1 z t*d-x^2*t/3+t/(3*(1+t^2/3))
  ring


theorem matched_derivative_polynomial (x t : ℝ) :
    let z := x*sqrt (1+t^2/3)
    2*t*widthSqScore z+4*t^3*quartic z+x^2*t^3/9-x^2*t/3+
      t/(3*(1+t^2/3))-4*t^3*score x =
      -t^5*(2*x^4+4*x^2)/135-t^7*x^4/405+t^5/(27*(1+t^2/3)) := by
  dsimp only
  rw [quartic_eq]
  unfold widthSqScore score
  have hw : 0<1+t^2/3 := by positivity
  have hz : (x*sqrt (1+t^2/3))^2=x^2*(1+t^2/3) := by rw [mul_pow,sq_sqrt hw.le]
  rw [show (x*sqrt (1+t^2/3))^4=((x*sqrt (1+t^2/3))^2)^2 by ring,hz]
  field_simp [hw.ne']
  ring

/-- Uniform remainder for the derivative along the matched-variance
chart. The first three powers cancel, leaving the fourth Hermite score
in the fourth-power width coordinate. -/
theorem matched_derivative_bound {t : ℝ} (ht : t∈Icc (0:ℝ) 1) (x : ℝ) :
    |matchedD x t-4*t^3*score x|≤
      (500*(B (x*sqrt (1+t^2/3)))^5+8*|x| *(B (x*sqrt (1+t^2/3)))^2+
        (2*x^4+4*x^2)/135+x^4/405+1)*t^4 := by
  have ht0 : 0≤t := ht.1
  let s := sqrt (1+t^2/3)
  let z := x*s
  let w := 1+t^2/3
  have hw : 0<w := by dsimp [w]; positivity
  have hs : 0<s := sqrt_pos.mpr hw
  have hs1 : 1≤s := by
    apply (Real.le_sqrt (by norm_num) hw.le).2
    dsimp [w]; nlinarith [sq_nonneg t]
  have hR := width_derivative_taylor (z:=z) ht
  have hM := moment_taylor (z:=z) ht
  have hcoef : |t*(x*t/(3*s))|≤|x| *t^2 := by
    rw [abs_mul,abs_div,abs_mul,abs_of_nonneg ht.1,abs_of_pos (mul_pos (by norm_num) hs)]
    rw [←mul_div_assoc]
    have h : t*(|x| *t)=|x| *t^2 := by ring
    rw [h]
    exact div_le_self (by positivity) (by linarith)
  have hME : |t*(moment1 z t+z*t/3)*(x*t/(3*s))|≤8*|x| *(B z)^2*t^4 := by
    rw [show t*(moment1 z t+z*t/3)*(x*t/(3*s))=
      (t*(x*t/(3*s)))*(moment1 z t+z*t/3) by ring,abs_mul]
    exact (mul_le_mul hcoef hM (abs_nonneg _) (by positivity)).trans_eq (by ring)
  have hmain : t*(z*t/3)*(x*t/(3*s))=x^2*t^3/9 := by
    dsimp [z]
    field_simp [hs.ne']
    ring
  have hp := matched_derivative_polynomial x t
  change 2*t*widthSqScore z+4*t^3*quartic z+x^2*t^3/9-x^2*t/3+t/(3*w)-4*t^3*score x=
      -t^5*(2*x^4+4*x^2)/135-t^7*x^4/405+t^5/(27*w) at hp
  have hE : matchedD x t-4*t^3*score x =
      (R1 z t-2*t*widthSqScore z-4*t^3*quartic z)-
      t*(moment1 z t+z*t/3)*(x*t/(3*s))+
      (-t^5*(2*x^4+4*x^2)/135-t^7*x^4/405+t^5/(27*w)) := by
    unfold matchedD
    change R1 z t-t*moment1 z t*(x*t/(3*s))-x^2*t/3+t/(3*w)-4*t^3*score x=_
    linarith only [hp,hmain]
  have h5 : t^5≤t^4 := pow_le_pow_of_le_one ht.1 ht.2 (by norm_num)
  have h7 : t^7≤t^4 := pow_le_pow_of_le_one ht.1 ht.2 (by norm_num)
  have hP : |(-t^5*(2*x^4+4*x^2)/135-t^7*x^4/405+t^5/(27*w))|≤
      ((2*x^4+4*x^2)/135+x^4/405+1)*t^4 := by
    have h1 : 0≤t^5*(2*x^4+4*x^2)/135 := by positivity
    have h2 : 0≤t^7*x^4/405 := by positivity
    have h3 : 0≤t^5/(27*w) := by positivity
    have h4 : t^5/(27*w)≤t^4 :=
      (div_le_self (by positivity) (by dsimp [w]; nlinarith [sq_nonneg t])).trans h5
    refine (abs_add_le _ _).trans ?_
    rw [show -t^5*(2*x^4+4*x^2)/135-t^7*x^4/405=
      -(t^5*(2*x^4+4*x^2)/135+t^7*x^4/405) by ring,abs_neg,
      abs_of_nonneg (add_nonneg h1 h2),abs_of_nonneg h3]
    nlinarith only [h4,mul_le_mul_of_nonneg_right h5 (show 0≤(2*x^4+4*x^2)/135 by positivity),
      mul_le_mul_of_nonneg_right h7 (show 0≤x^4/405 by positivity)]
  rw [hE]
  refine (abs_add_le _ _).trans ((add_le_add (abs_sub _ _) le_rfl).trans ?_)
  change _ ≤ (500*(B z)^5+8*|x| *(B z)^2+(2*x^4+4*x^2)/135+x^4/405+1)*t^4
  nlinarith only [hR,hME,hP]

noncomputable def tOfU (u : ℝ) := sqrt (sqrt u)

theorem tOfU_fourth {u : ℝ} (hu : 0≤u) : (tOfU u)^4=u := by
  unfold tOfU
  rw [show (sqrt (sqrt u))^4=((sqrt (sqrt u))^2)^2 by ring,
    sq_sqrt (sqrt_nonneg u),sq_sqrt hu]

theorem tOfU_pos {u : ℝ} (hu : 0<u) : 0<tOfU u :=
  sqrt_pos.mpr (sqrt_pos.mpr hu)

/-- Actual variance-matched log likelihood is differentiable from
the right in the fourth-power width coordinate at the normal face. -/
theorem fourth_power_score (x : ℝ) :
    Tendsto (fun u : ℝ ↦ matched x (tOfU u)/u) (𝓝[>] 0) (𝓝 (score x)) := by
  have ht : Tendsto tOfU (𝓝[>] 0) (𝓝 0) := by
    have h : ContinuousAt tOfU 0 := by unfold tOfU; fun_prop
    have h' := h.continuousWithinAt (s:=Ioi 0)
    change Tendsto tOfU (𝓝[>] 0) (𝓝 (tOfU 0)) at h'
    simpa [tOfU] using h'
  let P (t : ℝ) := 500*(B (x*sqrt (1+t^2/3)))^5+(x^4+2*x^2)/270+x^4/1620+1
  have hP : Continuous P := by unfold P B; fun_prop
  have hPt : Tendsto (fun u ↦ P (tOfU u)*tOfU u) (𝓝[>] 0) (𝓝 0) := by
    have h := (hP.continuousAt.tendsto.comp ht).mul ht
    rw [mul_zero] at h
    exact h
  apply tendsto_iff_dist_tendsto_zero.mpr
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hPt
  · exact Eventually.of_forall fun _ ↦ dist_nonneg
  · filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ)),ht.eventually (Iio_mem_nhds (by norm_num : (0:ℝ)<1))]
      with u hu hut
    have hu' : 0<u := hu
    let t := tOfU u
    have ht0 : 0<t := tOfU_pos hu'
    have ht1 : t≤1 := hut.le
    have h := quartic_log_bound ⟨ht0.le,ht1⟩ x
    rw [physical_contrast ht0.le] at h
    change |matched x t-t^4*score x|≤P t*t^5 at h
    have he : t^4=u := tOfU_fourth hu'.le
    rw [Real.dist_eq,show matched x (tOfU u)/u-score x=(matched x t-u*score x)/u by change matched x t/u-score x=_; field_simp [hu'.ne'],
      abs_div,abs_of_pos hu']
    apply (div_le_iff₀ hu').2
    change |matched x t-u*score x|≤P t*t*u
    rw [←he]
    exact h.trans_eq (by ring)

theorem quartic_score_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (s : IIDSample P (law (0,0,1))) :
    TendstoInDistribution (normalizedScore s score)
      atTop id (fun _ ↦ P) (gaussianReal 0 ((1/1350:ℝ).toNNReal)) := by
  let : IsProbabilityMeasure (law (0,0,1)) := by rw [standard_normal_law]; infer_instance
  obtain ⟨hm,_,hprod⟩ := score_moments
  have hs : Measurable score := by unfold score;fun_prop
  have h2 : MemLp score 2 (law (0,0,1)) := by
    rw [standard_normal_law]
    exact (memLp_two_iff_integrable_sq hs.aestronglyMeasurable).2
      (Integrable.of_integral_ne_zero (by rw [hprod]; norm_num))
  have hm : (∫ x,score x ∂law (0,0,1))=0 := by rw [standard_normal_law]; exact hm
  have hv : Var[score;law (0,0,1)]=1/1350 := by
    rw [variance_eq_sub h2,hm,standard_normal_law]
    simpa [Pi.pow_apply] using hprod
  have hg : Measurable score := by unfold score; fun_prop
  let X : ℕ→Ω→ℝ := fun i w ↦ score (s.obs i w)
  have hmean : (∫ w,X 0 w ∂P)=0 := ((s.law 0).integral_comp h2.aestronglyMeasurable).trans hm
  have hvar : Var[X 0;P]=1/1350 := by
    change Var[score ∘ s.obs 0;P]=_
    rw [←variance_map hg.aemeasurable (s.law 0).aemeasurable,(s.law 0).map_eq,hv]
  have hG : HasLaw (id : ℝ→ℝ) (gaussianReal 0 Var[X 0;P].toNNReal)
      (gaussianReal 0 ((1/1350:ℝ).toNNReal)) := ⟨measurable_id.aemeasurable,by simp [hvar]⟩
  have hc := tendstoInDistribution_inv_sqrt_mul_sum_sub hG ((s.law 0).memLp_comp h2)
    (s.independent.comp (fun _ ↦ score) (fun _ ↦ hg))
    (fun i ↦ (s.identDistrib i 0).comp hg)
  change TendstoInDistribution (fun (n : ℕ) w ↦ (sqrt n)⁻¹*(∑ i∈Finset.range n,X i w-
    (n:ℝ)*(∫ w,X 0 w ∂P))) atTop id (fun _ ↦ P) _ at hc
  rw [hmean] at hc
  refine hc.congr (fun n ↦ ae_of_all P fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp [normalizedScore,X,smul_eq_mul]

#print axioms quartic_score_clt
#print axioms fourth_power_score
#print axioms matched_derivative_bound
#print axioms matched_derivative
#print axioms H_joint_derivative
#print axioms observation_derivative
#print axioms moment_taylor
#print axioms moment_second_bound
#print axioms moment_at_zero
#print axioms width_derivative_taylor
#print axioms H_joint_smooth
#print axioms score_moments
#print axioms log_second_bound
#print axioms quartic_log_bound
#print axioms physical_contrast
#print axioms variance_identity
#print axioms matched_polynomial
end Asymptotics.Supp3BhattVarianceChart
