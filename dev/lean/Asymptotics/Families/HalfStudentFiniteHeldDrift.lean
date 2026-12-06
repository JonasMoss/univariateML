module
public import Asymptotics.Families.HalfStudentFiniteTruth
public import Asymptotics.Families.HalfStudentNormalHeldGeometry
public import Asymptotics.Families.HalfStudentBothHeldReport
import Mathlib.Analysis.SpecialFunctions.Gamma.BohrMollerup
import Mathlib.Analysis.Real.Pi.Bounds

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HalfStudentFiniteHeldDrift
open TwoPieceStudentRegular (V kernel halfOrdExt halfOrdExt_identity halfOrd)
open HalfStudentNormalHeldGeometry (C L h_pos)
open UnivariateML.TwoPieceStudent (halfMoment)

theorem gamma_midpoint {x : ℝ} (hx : 0<x) :
    (Gamma (x+1/2))^2≤x*(Gamma x)^2 := by
  have h := convexOn_log_Gamma.2 (show x∈Ioi (0:ℝ) from hx)
    (show x+1∈Ioi (0:ℝ) from by change 0<x+1; positivity)
    (by norm_num : 0≤(1/2:ℝ)) (by norm_num : 0≤(1/2:ℝ))
    (by norm_num : (1/2:ℝ)+1/2=1)
  simp only [smul_eq_mul,Function.comp_apply] at h
  rw [show (1/2:ℝ)*x+1/2*(x+1)=x+1/2 by ring,Gamma_add_one hx.ne',
    log_mul hx.ne' (Gamma_pos_of_pos hx).ne'] at h
  have hh : log ((Gamma (x+1/2))^2)≤log (x*(Gamma x)^2) := by
    rw [log_pow,log_mul hx.ne' (pow_ne_zero _ (Gamma_pos_of_pos hx).ne'),log_pow]
    linarith
  exact (log_le_log_iff (sq_pos_of_pos (Gamma_pos_of_pos (by positivity))) (by positivity [Gamma_pos_of_pos hx])).mp hh

theorem kernel_peak_formula {t : ℝ} (ht : 0<t) :
    kernel t 0=Gamma ((t⁻¹+1)/2)/(sqrt (t⁻¹*π)*Gamma (t⁻¹/2)) := by
  have hν : 0<t⁻¹ := inv_pos.mpr ht
  have h1 := Gamma_pos_of_pos (show 0<(t⁻¹+1)/2 by positivity)
  have h2 := Gamma_pos_of_pos (show 0<t⁻¹/2 by positivity)
  unfold kernel StudentCommon.density
  change exp (Face.StudentT.logDensity 0 (WithLp.toLp 2 ![0,0,t]))=_
  unfold Face.StudentT.logDensity
  change exp (if t=0 then _ else -0-log (2*π)/2+log (Gamma ((t⁻¹+1)/2))-
      log (Gamma (t⁻¹/2))-log (t⁻¹/2)/2-(t⁻¹+1)*log (1+t*((0-0)*exp (-0))^2)/2)=_
  rw [if_neg ht.ne']
  simp only [sub_self,zero_mul,zero_pow (by norm_num : 2≠0),mul_zero,add_zero,log_one,zero_div,sub_zero,neg_zero,zero_sub]
  apply log_injOn_pos (show 0<exp _ from exp_pos _) (div_pos h1 (mul_pos (sqrt_pos.mpr (by positivity)) h2))
  rw [log_exp,log_div h1.ne' (mul_pos (sqrt_pos.mpr (by positivity : 0<t⁻¹*π)) h2).ne',
    log_mul (sqrt_pos.mpr (by positivity : 0<t⁻¹*π)).ne' h2.ne',
    log_sqrt (by positivity),log_mul hν.ne' pi_pos.ne',log_div hν.ne' two_ne_zero,
    log_mul two_ne_zero pi_pos.ne']
  ring

theorem kernel_peak_sq {t : ℝ} (ht : 0<t) :
    (kernel t 0)^2≤1/(2*π) := by
  rw [kernel_peak_formula ht,div_pow,mul_pow,sq_sqrt (by positivity)]
  have hx : 0<t⁻¹/2 := by positivity
  have h := gamma_midpoint hx
  rw [show t⁻¹/2+1/2=(t⁻¹+1)/2 by ring] at h
  apply (div_le_iff₀ (show 0<t⁻¹*π*Gamma (t⁻¹/2)^2 by positivity [Gamma_pos_of_pos hx])).mpr
  calc
    _ ≤ t⁻¹/2*Gamma (t⁻¹/2)^2 := h
    _ = _ := by field_simp [pi_pos.ne'] <;> ring

theorem mean_peak_identity {t : ℝ} (ht : 0<t) (ht2 : t<1/2) :
    halfOrdExt t=2*kernel t 0/(1-t) := by
  have hν : 2<t⁻¹ := by rw [← one_div,lt_div_iff₀ ht]; linarith
  have hv : 0<t⁻¹ := by positivity
  have hx : 0<(t⁻¹-1)/2 := by linarith
  rw [halfOrdExt_identity ht (by linarith),kernel_peak_formula ht,halfOrd,halfMoment,
    show (t⁻¹+1)/2=(t⁻¹-1)/2+1 by ring,Gamma_add_one hx.ne',sqrt_mul hv.le]
  have hG := (Gamma_pos_of_pos (show 0<t⁻¹/2 by positivity)).ne'
  have hS := (sqrt_pos.mpr hv).ne'
  have hP := (sqrt_pos.mpr pi_pos).ne'
  field_simp [hG,hS,hP,ht.ne',show 1-t≠0 by linarith]
  have hs : t*sqrt (1/t)^2=1 := by rw [sq_sqrt (by positivity)]; field_simp
  rw [hs,one_mul] 


/-- The finite-shape two-moment chart has strictly negative expected
surviving-half drift. In reciprocal-df coordinates, the uniform bound
reduces to (3−5t)/(1−t)^2 ≤ 25/8 < π. -/
theorem drift_negative {t : ℝ} (ht : 0<t) (ht2 : t<1/2) :
    0<C t ∧
    (2*kernel t 0)*halfOrdExt t*(1/(1-2*t))/(2*C t)<1 := by
  let k := kernel t 0
  let h := halfOrdExt t
  have hk : 0<k := HalfStudentNormalConfine.kernel_pos _ _
  have hh : 0<h := h_pos _
  have ht1 : 0<1-t := by linarith
  have ht3 : 0<1-2*t := by linarith
  have hId : h=2*k/(1-t) := mean_peak_identity ht ht2
  have hK : k^2≤1/(2*π) := kernel_peak_sq ht
  have hpoly : 3-5*t≤(25/8:ℝ)*(1-t)^2 := by nlinarith [sq_nonneg (5*t-1)]
  have hp : 3-5*t>0 := by linarith
  have hineq : 2*k^2*(3-5*t)<(1-t)^2 := by
    calc
      _ ≤ 2*(1/(2*π))*(3-5*t) := by gcongr
      _ = (3-5*t)/π := by field_simp [pi_pos.ne']
      _ ≤ ((25/8:ℝ)*(1-t)^2)/π := div_le_div_of_nonneg_right hpoly pi_pos.le
      _ < _ := by
        apply (div_lt_iff₀ pi_pos).mpr
        nlinarith [mul_pos (show 0<π-25/8 by linarith [pi_gt_d2]) (sq_pos_of_pos ht1)]
  have h1 : (1-2*t)*h^2+k*h<1 := by
    rw [hId]
    field_simp [ht1.ne']
    nlinarith only [hineq]
  have hC : 0<C t := by
    unfold C
    change 0<1/(1-2*t)-h^2
    apply sub_pos.mpr
    apply (lt_div_iff₀ ht3).mpr
    nlinarith [mul_pos hk hh]
  refine ⟨hC,?_⟩
  apply (div_lt_iff₀ (by positivity : 0<2*C t)).mpr
  unfold C
  change (2*k)*h*(1/(1-2*t))<1*(2*(1/(1-2*t)-h^2))
  field_simp [ht3.ne']
  nlinarith


open HalfStudentFiniteTruth (Q H H_pos H_integral H_bound integral_Q probability H_cont)

noncomputable def locScore (b t x : ℝ) := (1+t)*x/(b^2+t*x^2)
noncomputable def scaleFactor (b t x : ℝ) := (1+t)*x^2/(b^2+t*x^2)

theorem score_bound {b t : ℝ} (hb : 0<b) (ht : 0<t) (x : ℝ) :
    |locScore b t x|≤(1+t)*(1/b^2+1/t) ∧ |scaleFactor b t x|≤(1+t)/t := by
  have hd : 0<b^2+t*x^2 := by positivity
  have h1 : |x|≤1+x^2 := by nlinarith [sq_abs x,sq_nonneg (|x|-1)]
  unfold locScore scaleFactor
  rw [abs_div,abs_of_pos hd,abs_mul,abs_of_nonneg (by positivity : 0≤1+t),abs_div,abs_of_pos hd,abs_of_nonneg (by positivity : 0≤(1+t)*x^2)]
  constructor
  · apply (div_le_iff₀ hd).mpr
    have h2 : (1+t)*|x|≤(1+t)*(1+x^2) := mul_le_mul_of_nonneg_left h1 (by positivity)
    have h3 : (1:ℝ)+x^2≤(1/b^2+1/t)*(b^2+t*x^2) := by
      have h4 : (1/b^2+1/t)*(b^2+t*x^2)=1+x^2+(t*x^2/b^2+b^2/t) := by field_simp [hb.ne',ht.ne']; ring
      rw [h4]
      exact le_add_of_nonneg_right (by positivity)
    nlinarith [mul_le_mul_of_nonneg_left h3 (show 0≤1+t by positivity)]
  · apply (div_le_iff₀ hd).mpr
    have he : (1+t)/t*(b^2+t*x^2)=(1+t)*x^2+(1+t)*b^2/t := by field_simp [ht.ne'];ring
    rw [he]
    exact le_add_of_nonneg_right (by positivity)

theorem scores_integrable {b t : ℝ} (hb : 0<b) (ht : 0<t) (ht1 : t≤1) :
    Integrable (locScore b t) (Q b t) ∧ Integrable (scaleFactor b t) (Q b t) := by
  let _ := probability hb ⟨ht.le,ht1⟩
  have hD (x : ℝ) : b^2+t*x^2≠0 := by positivity
  constructor
  · apply Integrable.of_bound (C:=(1+t)*(1/b^2+1/t))
      ((show Continuous (locScore b t) from by unfold locScore; exact Continuous.div (by fun_prop) (by fun_prop) hD).measurable.aestronglyMeasurable)
    exact ae_of_all _ fun x ↦ by rw [Real.norm_eq_abs]; exact (score_bound hb ht x).1
  · apply Integrable.of_bound (C:=(1+t)/t)
      ((show Continuous (scaleFactor b t) from by unfold scaleFactor; exact Continuous.div (by fun_prop) (by fun_prop) hD).measurable.aestronglyMeasurable)
    exact ae_of_all _ fun x ↦ by rw [Real.norm_eq_abs]; exact (score_bound hb ht x).2

theorem H_derivative {b t : ℝ} (hb : 0<b) (ht : 0<t) (ht1 : t≤1) (x : ℝ) :
    HasDerivAt (H b t) (-H b t x*locScore b t x) x := by
  have ht' : t∈Icc (0:ℝ) 1 := ⟨ht.le,ht1⟩
  have hEq (x : ℝ) : H b t x=2/b*kernel t 0*exp (-Twopiece2HalfJoint.studentLoss t (x/b)) := by
    have h := congrArg exp (HalfStudentNormalRate.kernel_log ht' (x/b))
    rw [exp_log (HalfStudentNormalConfine.kernel_pos _ _),exp_sub,exp_log (HalfStudentNormalConfine.kernel_pos _ _)] at h
    unfold H
    rw [h,exp_neg]; ring
  have hd : HasDerivAt (fun y : ℝ ↦ log (1+t*(y/b)^2)) ((2*t*x/b^2)/(1+t*(x/b)^2)) x := by
    have h := ((((hasDerivAt_id x).div_const b).pow 2).const_mul t).const_add 1
    convert h.log (by positivity : 1+t*(x/b)^2≠0) using 1
    · rfl
    · simp; ring
  have h := ((hd.const_mul (-((1+t)/(2*t)))).exp.const_mul (2/b*kernel t 0))
  have hf : H b t=fun y ↦ 2/b*kernel t 0*exp (-((1+t)/(2*t))*log (1+t*(y/b)^2)) := by
    funext y
    rw [hEq,Twopiece2HalfJoint.studentLoss,if_neg ht.ne']
    congr 1
    ring
  rw [hf]
  convert h using 1
  unfold locScore
  have hden : b^2+t*x^2≠0 := by positivity
  have hden' : 1+t*(x/b)^2≠0 := by positivity
  field_simp [hb.ne',ht.ne',hden,hden'] <;> ring

theorem score_means {b t : ℝ} (hb : 0<b) (ht : 0<t) (ht1 : t≤1) :
    (∫ x,locScore b t x ∂Q b t)=H b t 0 ∧
    (∫ x,scaleFactor b t x ∂Q b t)=1 := by
  have ht' : t∈Icc (0:ℝ) 1 := ⟨ht.le,ht1⟩
  obtain ⟨K,hK,hbound⟩ := H_bound hb ht'
  have hlim : Tendsto (H b t) atTop (𝓝 0) := by
    have hu : Tendsto (fun x : ℝ ↦ K/(1+x^2)) atTop (𝓝 0) := by
      simpa [div_eq_mul_inv] using (tendsto_inv_atTop_zero.comp (tendsto_atTop_add_const_left _ 1 (tendsto_pow_atTop (by norm_num : 2≠0)))).const_mul K
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hu
      (Eventually.of_forall fun x ↦ (H_pos hb t x).le)
      (Eventually.of_forall fun x ↦ by simpa [rpow_neg_one,div_eq_mul_inv] using hbound x)
  have hi := scores_integrable hb ht ht1
  have integrable_prod {f : ℝ→ℝ} (hf : Integrable f (Q b t)) :
      IntegrableOn (fun x ↦ H b t x*f x) (Ioi 0) := by
    unfold Q at hf
    rw [integrable_withDensity_iff_integrable_smul' (H_cont (b:=b) ht').measurable.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hf
    apply hf.congr
    exact ae_of_all _ fun x ↦ by
      change (ENNReal.ofReal (H b t x)).toReal*f x=H b t x*f x
      rw [ENNReal.toReal_ofReal (H_pos hb t x).le]
  have hloc := integrable_prod hi.1
  have hscale := integrable_prod hi.2
  have hderiv (x : ℝ) : HasDerivAt (fun x ↦ -(H b t x)) (H b t x*locScore b t x) x := by
    convert (H_derivative hb ht ht1 x).neg using 1 <;> ring
  have hlocint := integral_Ioi_of_hasDerivAt_of_tendsto' (a:=0) (fun x _ ↦ hderiv x) hloc hlim.neg
  have hprodlim : Tendsto (fun x ↦ x*H b t x) atTop (𝓝 0) := by
    have hu : Tendsto (fun x : ℝ ↦ K/x) atTop (𝓝 0) := by
      simpa [div_eq_mul_inv] using (tendsto_inv_atTop_zero.const_mul K)
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hu
    · filter_upwards [eventually_ge_atTop (0:ℝ)] with x hx
      exact mul_nonneg hx (H_pos hb t x).le
    · filter_upwards [eventually_gt_atTop (0:ℝ)] with x hx
      have h := mul_le_mul_of_nonneg_left (hbound x) hx.le
      apply h.trans
      rw [rpow_neg_one]
      apply (le_div_iff₀ hx).mpr
      have hq : x^2/(1+x^2)≤1 := (div_le_one (by positivity)).mpr (by linarith)
      rw [show x*(K*(1+x^2)⁻¹)*x=K*(x^2/(1+x^2)) by ring]
      exact mul_le_of_le_one_right hK.le hq
  have hH : IntegrableOn (H b t) (Ioi 0) :=
    Integrable.of_integral_ne_zero ((H_integral hb ht.le).trans_ne one_ne_zero)
  have hdiff := hH.sub hscale
  have hderiv' (x : ℝ) : HasDerivAt (fun x ↦ x*H b t x)
      (H b t x-H b t x*scaleFactor b t x) x := by
    convert (hasDerivAt_id x).mul (H_derivative hb ht ht1 x) using 1 <;> try simp [locScore,scaleFactor] <;> ring
    rfl
  have hscaleint := integral_Ioi_of_hasDerivAt_of_tendsto' (a:=0) (fun x _ ↦ hderiv' x) hdiff hprodlim
  constructor
  · rw [integral_Q hb ht']
    linarith
  · rw [integral_Q hb ht',← H_integral hb ht.le]
    rw [integral_sub hH hscale,zero_mul,sub_zero] at hscaleint
    linarith


open HalfStudentNormalHeldGeometry (mean variance)
open HalfStudentFiniteTruth (truth)
open HalfStudentNormalConfine (D density kernel_pos)

noncomputable def moment2 (t : ℝ) := 1/(1-2*t)
noncomputable def fractionVar (t w : ℝ) := C t*(1-2*w)^2+moment2 t*w*(1-w)
noncomputable def total (b t w : ℝ) := b*sqrt (C t/fractionVar t w)
noncomputable def rightWidth (b t w : ℝ) := (1-w)*total b t w
noncomputable def join (b t w : ℝ) := halfOrdExt t*(b-(1-2*w)*total b t w)
noncomputable def chart (b t w : ℝ) : V :=
  WithLp.toLp 2 ![join b t w,w*total b t w,rightWidth b t w,t]
noncomputable def fraction (q : V) := q 1/(q 1+q 2)

theorem total_zero {b t : ℝ} (hC : 0<C t) : total b t 0=b := by
  simp [total,fractionVar,hC.ne']

theorem right_zero {b t : ℝ} (hC : 0<C t) : rightWidth b t 0=b := by
  simp [rightWidth,total_zero hC]

theorem join_zero {b t : ℝ} (hC : 0<C t) : join b t 0=0 := by
  simp [join,total_zero hC]

theorem chart_zero {b t : ℝ} (hC : 0<C t) : chart b t 0=truth b t := by
  simp [chart,truth,total_zero hC,right_zero hC,join_zero hC]

theorem fraction_mem {q : V} (hq : q∈D) : fraction q∈Icc (0:ℝ) 1 := by
  exact ⟨div_nonneg hq.1 hq.2.2.1.le,(div_le_one hq.2.2.1).mpr (by linarith [hq.2.1])⟩

theorem chart_exact {b t : ℝ} (hb : 0<b) (hC : 0<C t) {q : V} (hq : q∈D) (ht : q 3=t)
    (hm : mean q=b*halfOrdExt t) (hv : HalfStudentNormalHeldGeometry.variance q=b^2*C t) :
    q=chart b t (fraction q) := by
  let w := fraction q
  let W := q 1+q 2
  have hW : 0<W := hq.2.2.1
  have ha : w*W=q 1 := by change (q 1/W)*W=q 1; exact div_mul_cancel₀ _ hW.ne'
  have hr : (1-w)*W=q 2 := by linarith [ha,show W=q 1+q 2 from rfl]
  have hv' : W^2*fractionVar t w=b^2*C t := by
    rw [← hv,HalfStudentNormalHeldGeometry.variance_expand,ht]
    unfold fractionVar moment2 C L
    rw [← ha,← hr]
    ring
  have hF : 0<fractionVar t w := by
    by_contra! hn
    have hh := mul_nonpos_of_nonneg_of_nonpos (sq_nonneg W) hn
    rw [hv'] at hh
    exact (not_le_of_gt (mul_pos (sq_pos_of_pos hb) hC)) hh
  have hT : total b t w=W := by
    have hp : 0<total b t w := mul_pos hb (sqrt_pos.mpr (div_pos hC hF))
    have hsq : (total b t w)^2=W^2 := by
      unfold total
      rw [mul_pow,sq_sqrt (div_nonneg hC.le hF.le),← mul_div_assoc]
      apply (div_eq_iff hF.ne').mpr
      linarith only [hv']
    nlinarith [sq_nonneg (total b t w-W)]
  unfold mean at hm
  rw [ht] at hm
  ext i
  fin_cases i
  · change q 0=join b t w
    unfold join
    rw [hT]
    nlinarith [congrArg (fun z : ℝ ↦ halfOrdExt t*z) ha,congrArg (fun z : ℝ ↦ halfOrdExt t*z) hr]
  · exact (by change q 1=w*total b t w; rw [hT,ha])
  · exact (by change q 2=(1-w)*total b t w; rw [hT,hr])
  · exact ht

noncomputable def Tprime (b t : ℝ) := b*(4*C t-moment2 t)/(2*C t)
noncomputable def Rprime (b t : ℝ) := Tprime b t-b
noncomputable def Jprime (b t : ℝ) := halfOrdExt t*(2*b-Tprime b t)

theorem total_derivative {b t : ℝ} (hC : 0<C t) :
    HasDerivAt (total b t) (Tprime b t) 0 := by
  have hf : HasDerivAt (fractionVar t) (moment2 t-4*C t) 0 := by
    unfold fractionVar
    convert (((((hasDerivAt_id (0:ℝ)).const_mul 2).const_sub 1).pow 2).const_mul (C t)).add
      (((hasDerivAt_id (0:ℝ)).mul ((hasDerivAt_id (0:ℝ)).const_sub 1)).const_mul (moment2 t)) using 1
    · funext w; simp; ring
    · simp; ring
  have hf0 : fractionVar t 0=C t := by simp [fractionVar]
  have hh := (hasDerivAt_const (0:ℝ) (C t)).div hf (by rw [hf0]; exact hC.ne')
  have hs := hh.sqrt (by change C t/fractionVar t 0≠0; rw [hf0,div_self hC.ne']; norm_num)
  convert hs.const_mul b using 1
  · rfl
  · change Tprime b t=b*((0*fractionVar t 0-C t*(moment2 t-4*C t))/(fractionVar t 0)^2/(2*sqrt (C t/fractionVar t 0)))
    rw [hf0,div_self hC.ne',sqrt_one]
    unfold Tprime
    field_simp [hC.ne'] <;> ring

theorem right_derivative {b t : ℝ} (hC : 0<C t) :
    HasDerivAt (rightWidth b t) (Rprime b t) 0 := by
  convert ((hasDerivAt_id (0:ℝ)).const_sub 1).mul (total_derivative (b:=b) hC) using 1
  · rfl
  · simp [total_zero hC,Rprime]; ring

theorem join_derivative {b t : ℝ} (hC : 0<C t) :
    HasDerivAt (join b t) (Jprime b t) 0 := by
  convert (((((hasDerivAt_id (0:ℝ)).const_mul 2).const_sub 1).mul (total_derivative (b:=b) hC)).const_sub b).const_mul (halfOrdExt t) using 1
  · funext w; simp [join]
  · simp [total_zero hC,Jprime]; ring <;> simp

theorem Jprime_eq {b t : ℝ} (hC : 0<C t) :
    Jprime b t=halfOrdExt t*b*moment2 t/(2*C t) := by
  unfold Jprime Tprime
  field_simp [hC.ne'] <;> ring


noncomputable def survivor (b t x w : ℝ) :=
  log b-log (total b t w)+Twopiece2HalfJoint.studentLoss t (x/b)-
    Twopiece2HalfJoint.studentLoss t ((x-join b t w)/rightWidth b t w)
noncomputable def tangent (b t x : ℝ) :=
  -Tprime b t/b+Jprime b t*locScore b t x+Rprime b t/b*scaleFactor b t x

theorem survivor_derivative {b t : ℝ} (hb : 0<b) (ht : 0<t) (hC : 0<C t) (x : ℝ) :
    HasDerivAt (survivor b t x) (tangent b t x) 0 := by
  have hT := total_derivative (b:=b) hC
  have hR := right_derivative (b:=b) hC
  have hJ := join_derivative (b:=b) hC
  have hres := ((hJ.const_sub x).div hR (by rw [right_zero hC]; exact hb.ne'))
  have hlog := (((hres.pow 2).const_mul t).const_add 1).log (by change 1+t*((x-join b t 0)/rightWidth b t 0)^2≠0; rw [join_zero hC,right_zero hC]; positivity)
  have hloss := hlog.const_mul ((1+t)/(2*t))
  have hnorm := (hT.log (by rw [total_zero hC]; exact hb.ne')).const_sub (log b)
  have hh := (hnorm.add_const (Twopiece2HalfJoint.studentLoss t (x/b))).sub hloss
  convert hh using 1
  · funext w
    unfold survivor Twopiece2HalfJoint.studentLoss
    simp [ht.ne']
  · simp only [Pi.div_apply,Pi.pow_apply,total_zero hC,right_zero hC,join_zero hC,sub_zero,zero_sub]
    unfold tangent locScore scaleFactor
    have hden : b^2+t*x^2≠0 := by positivity
    have hden' : 1+t*(x/b)^2≠0 := by positivity
    field_simp [ht.ne',hb.ne',hden,hden'] <;> ring <;> field_simp [hb.ne'] <;> ring

theorem survivor_zero {b t : ℝ} (hC : 0<C t) (x : ℝ) :
    survivor b t x 0=0 := by
  simp [survivor,total_zero hC,right_zero hC,join_zero hC]

theorem tangent_integrable {b t : ℝ} (hb : 0<b) (ht : 0<t) (ht2 : t<1/2) :
    Integrable (tangent b t) (Q b t) := by
  have ht1 : t≤1 := by linarith
  let _ := probability hb ⟨ht.le,ht1⟩
  have hi := scores_integrable hb ht ht1
  exact ((integrable_const _).add (hi.1.const_mul _)).add (hi.2.const_mul _)

theorem tangent_mean_negative {b t : ℝ} (hb : 0<b) (ht : 0<t) (ht2 : t<1/2) :
    (∫ x,tangent b t x ∂Q b t)<0 := by
  have ht1 : t≤1 := by linarith
  let _ := probability hb ⟨ht.le,ht1⟩
  have hi := scores_integrable hb ht ht1
  have hs := score_means hb ht ht1
  obtain ⟨hC,hneg⟩ := drift_negative ht ht2
  unfold tangent
  change (∫ x, ((fun _ : ℝ ↦ -Tprime b t/b)+(fun x ↦ Jprime b t*locScore b t x)) x + (Rprime b t/b)*scaleFactor b t x ∂Q b t)<0
  rw [integral_add ((integrable_const _).add (hi.1.const_mul _)) (hi.2.const_mul _)]
  simp only [Pi.add_apply]
  rw [integral_add (integrable_const _) (hi.1.const_mul _),integral_const,integral_const_mul,integral_const_mul,
    hs.1,hs.2]
  simp only [probReal_univ,one_smul,mul_one]
  rw [Jprime_eq hC]
  unfold H moment2 Rprime
  simp only [zero_div]
  have he : -Tprime b t/b+halfOrdExt t*b*(1/(1-2*t))/(2*C t)*(2/b*kernel t 0)+(Tprime b t-b)/b=
      -1+(2*kernel t 0)*halfOrdExt t*(1/(1-2*t))/(2*C t) := by
    field_simp [hb.ne',hC.ne',show 1-2*t≠0 by linarith] <;> ring
  rw [he]
  linarith

/-- The smooth survivor is an upper bound on the actual log ratio when
the left width is no larger than the right width. Crossed observations
can only lower that ratio. -/
theorem survivor_upper {b t w x : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) (1/2))
    (hq : chart b t w∈D) (hr : 0<rightWidth b t w) (ha : w*total b t w≤rightWidth b t w)
    (hx : 0<density x (chart b t w)) :
    log (density x (chart b t w))-log (H b t x)≤survivor b t x w := by
  let q := chart b t w
  have hT : 0<total b t w := by
    have h := hq.2.2.1
    change 0<w*total b t w+(1-w)*total b t w at h
    linarith
  have hW : q 1+q 2=total b t w := by change w*total b t w+(1-w)*total b t w=_;ring
  have ht' : t∈Icc (0:ℝ) 1 := ⟨ht.1,ht.2.trans (by norm_num)⟩
  have hD : density x q≤2/total b t w*kernel t ((x-join b t w)/rightWidth b t w) := by
    unfold HalfStudentNormalConfine.density HalfStudentNormalConfine.side
    change (if x<q 0 then _ else _)≤_
    split
    · split
      · positivity [kernel_pos t ((x-join b t w)/rightWidth b t w)]
      · rename_i hleft hn
        have hpos : 0<q 1 := lt_of_le_of_ne hq.1 (Ne.symm hn)
        have hsq : ((x-q 0)/q 2)^2≤((x-q 0)/q 1)^2 := by
          rw [div_pow,div_pow]
          exact div_le_div_of_nonneg_left (sq_nonneg _) (sq_pos_of_pos hpos)
            (pow_le_pow_left₀ hpos.le ha 2)
        have hL := HalfStudentNormalRate.loss_mono ht.1 hsq
        have hk : kernel t ((x-q 0)/q 1)≤kernel t ((x-q 0)/q 2) := by
          apply (log_le_log_iff (kernel_pos _ _) (kernel_pos _ _)).mp
          rw [HalfStudentNormalRate.kernel_log ht' ((x-q 0)/q 1),HalfStudentNormalRate.kernel_log ht' ((x-q 0)/q 2)]
          linarith
        rw [hW]
        exact mul_le_mul_of_nonneg_left hk (by positivity)
    · split
      · rw [if_neg (show q 2≠0 from hr.ne'),hW]
        rfl
      · rename_i h1 h2
        have he : x=q 0 := by linarith
        rw [hW]
        change 2/total b t w*kernel t 0≤_
        rw [show x-join b t w=0 from sub_eq_zero.mpr he,zero_div]
  have hl := log_le_log hx hD
  rw [log_mul (by positivity) (kernel_pos _ _).ne',log_div two_ne_zero hT.ne',
    HalfStudentNormalRate.kernel_log ht'] at hl
  unfold H at *
  rw [log_mul (by positivity) (kernel_pos _ _).ne',log_div two_ne_zero hb.ne',HalfStudentNormalRate.kernel_log ht']
  unfold survivor
  linarith


theorem log_near_one_bound {y : ℝ} (hy : |y-1|≤1/2) : |log y|≤2*|y-1| := by
  have hy0 : 0<y := by linarith [neg_abs_le (y-1)]
  by_cases h : 1≤y
  · rw [abs_of_nonneg (log_nonneg h),abs_of_nonneg (sub_nonneg.mpr h)]
    linarith [log_le_sub_one_of_pos hy0]
  · have h' : y≤1 := le_of_not_ge h
    rw [abs_of_nonpos (log_nonpos hy0.le h'),abs_of_nonpos (sub_nonpos.mpr h')]
    have hh := log_le_sub_one_of_pos (inv_pos.mpr hy0)
    rw [log_inv] at hh
    apply hh.trans
    have hyl : 1/2≤y := by linarith [neg_abs_le (y-1)]
    have hEq : y⁻¹-1=(1-y)/y := by field_simp [hy0.ne'] <;> ring
    rw [hEq]
    apply (div_le_iff₀ hy0).mpr
    nlinarith [mul_nonneg (sub_nonneg.mpr h') (sub_nonneg.mpr hyl)]

set_option maxHeartbeats 1000000 in
theorem slope_bound {b t : ℝ} (hb : 0<b) (ht : 0<t) (hC : 0<C t) :
    ∃ δ>0,δ≤1/2 ∧ ∃ B>0,∀ w∈Ioo (0:ℝ) δ,∀ x : ℝ,
      survivor b t x w/w≤B := by
  let T := total b t
  let R := rightWidth b t
  let J := join b t
  have hT := total_derivative (b:=b) hC
  have hR := right_derivative (b:=b) hC
  have hJ := join_derivative (b:=b) hC
  have hT0 : T 0=b := total_zero hC
  have hR0 : R 0=b := right_zero hC
  have hJ0 : J 0=0 := join_zero hC
  have hNorm : Tendsto (fun w ↦ (log b-log (T w))/w) (𝓝[>] (0:ℝ)) (𝓝 (-Tprime b t/b)) := by
    have hh := (hT.log (by change T 0≠0; rw [hT0]; exact hb.ne')).const_sub (log b)
    simpa [T,hT0,total_zero hC,smul_eq_mul,div_eq_mul_inv,mul_comm] using hh.tendsto_slope_zero_right
  have hP : HasDerivAt (fun w ↦ b^2/(R w)^2-1) (-2*Rprime b t/b) 0 := by
    have hh := ((hasDerivAt_const (0:ℝ) (b^2)).div (hR.pow 2) (by change (rightWidth b t 0)^2≠0; rw [right_zero hC]; positivity)).sub_const 1
    convert hh using 1
    simp only [Pi.pow_apply,right_zero hC]
    field_simp [hb.ne'] <;> ring
  have hP' : Tendsto (fun w ↦ (b^2/(R w)^2-1)/w) (𝓝[>] (0:ℝ)) (𝓝 (-2*Rprime b t/b)) := by
    simpa [R,right_zero hC,hb.ne',smul_eq_mul,div_eq_mul_inv,mul_comm] using hP.tendsto_slope_zero_right
  have hJ' : Tendsto (fun w ↦ J w/w) (𝓝[>] (0:ℝ)) (𝓝 (Jprime b t)) := by
    simpa [J,join_zero hC,smul_eq_mul,div_eq_mul_inv,mul_comm] using hJ.tendsto_slope_zero_right
  let K := |Tprime b t/b|+|2*Rprime b t/b|+|Jprime b t|+2
  have hK : 0<K := by dsimp [K]; positivity
  have hnear : ∀ᶠ w in 𝓝[>] (0:ℝ),
      |(log b-log (T w))/w|<K ∧ |(b^2/(R w)^2-1)/w|<K ∧ |J w/w|<K ∧
      b/2<R w ∧ 0<T w ∧ w<1 := by
    have hkn : |-Tprime b t/b|<K := by dsimp [K]; rw [neg_div,abs_neg]; linarith [abs_nonneg (2*Rprime b t/b),abs_nonneg (Jprime b t)]
    have hkp : |-2*Rprime b t/b|<K := by dsimp [K]; rw [neg_mul,neg_div,abs_neg]; linarith [abs_nonneg (Tprime b t/b),abs_nonneg (Jprime b t)]
    have hkj : |Jprime b t|<K := by dsimp [K]; linarith [abs_nonneg (Tprime b t/b),abs_nonneg (2*Rprime b t/b)]
    have hr : Tendsto R (𝓝[>] (0:ℝ)) (𝓝 b) := by simpa [R,right_zero hC] using hR.continuousAt.continuousWithinAt.tendsto
    have ht' : Tendsto T (𝓝[>] (0:ℝ)) (𝓝 b) := by simpa [T,total_zero hC] using hT.continuousAt.continuousWithinAt.tendsto
    filter_upwards [hNorm.abs.eventually (Iio_mem_nhds hkn),hP'.abs.eventually (Iio_mem_nhds hkp),
      hJ'.abs.eventually (Iio_mem_nhds hkj),hr.eventually (Ioi_mem_nhds (by linarith : b/2<b)),
      ht'.eventually (Ioi_mem_nhds hb),mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds (by norm_num : (0:ℝ)<1))]
      with w h1 h2 h3 h4 h5 h6
    exact ⟨h1,h2,h3,h4,h5,h6⟩
  obtain ⟨δ,hδ,hδ'⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp hnear
  let A := K+8*t*K*(1/b^2+1/t)+4*t*K^2/b^2
  have hA : 0<A := by dsimp [A]; positivity
  let e := min δ (min (1/2) (1/(2*A)))
  have he : 0<e := lt_min hδ (lt_min (by norm_num) (by positivity))
  refine ⟨e,he,(min_le_right _ _).trans (min_le_left _ _),
    K+((1+t)/(2*t))*2*A,by positivity,?_⟩
  intro w hw x
  have hwpos : 0<w := hw.1
  have hw' : w∈Ioo (0:ℝ) δ := ⟨hw.1,hw.2.trans_le (min_le_left _ _)⟩
  obtain ⟨hN,hP,hJw,hRr,hTt,hw1⟩ := hδ' hw'
  have hRpos : 0<R w := (half_pos hb).trans hRr
  have hJle : |J w|≤K*w := by
    rw [abs_div,abs_of_pos hw.1] at hJw
    exact (div_le_iff₀ hw.1).mp hJw.le
  have hPle : |b^2/(R w)^2-1|≤K*w := by
    rw [abs_div,abs_of_pos hw.1] at hP
    exact (div_le_iff₀ hw.1).mp hP.le
  have hRrat : b^2/(R w)^2≤4 := by
    apply (div_le_iff₀ (sq_pos_of_pos hRpos)).mpr
    nlinarith [sq_nonneg (R w-b/2)]
  let Y := (1+t*((x-J w)/R w)^2)/(1+t*(x/b)^2)
  have hden : 0<b^2+t*x^2 := by positivity
  have hY : Y-1=(b^2/(R w)^2-1)*(t*x^2/(b^2+t*x^2))-
      2*t*(b^2/(R w)^2)*J w*(x/(b^2+t*x^2))+
      t*(b^2/(R w)^2)*(J w)^2/(b^2+t*x^2) := by
    dsimp [Y]
    field_simp [hb.ne',hRpos.ne',hden.ne',show 1+t*(x/b)^2≠0 by positivity] <;> ring
  have hX : |x/(b^2+t*x^2)|≤1/b^2+1/t := by
    have hs := (score_bound hb ht x).1
    unfold locScore at hs
    rw [show (1+t)*x/(b^2+t*x^2)=(1+t)*(x/(b^2+t*x^2)) by ring,
      abs_mul,abs_of_pos (show 0<1+t by positivity)] at hs
    exact (mul_le_mul_iff_of_pos_left (show 0<1+t by positivity)).mp hs
  have hX2 : |t*x^2/(b^2+t*x^2)|≤1 := by
    rw [abs_of_nonneg (by positivity)]
    exact (div_le_one hden).mpr (by linarith [sq_nonneg b])
  have hJ2 : (J w)^2≤K^2*w := by
    calc
      _ = |J w|^2 := (sq_abs _).symm
      _ ≤ (K*w)^2 := pow_le_pow_left₀ (abs_nonneg _) hJle 2
      _ = K^2*w^2 := by ring
      _ ≤ _ := by
        apply mul_le_mul_of_nonneg_left _ (sq_nonneg K)
        nlinarith [mul_nonneg hw.1.le (sub_nonneg.mpr hw1.le)]
  have h0 : |(b^2/(R w)^2-1)*(t*x^2/(b^2+t*x^2))|≤K*w := by
    rw [abs_mul]
    exact (mul_le_mul hPle hX2 (abs_nonneg _) (by positivity)).trans_eq (mul_one _)
  have h1 : |2*t*(b^2/(R w)^2)*J w*(x/(b^2+t*x^2))|≤8*t*K*(1/b^2+1/t)*w := by
    simp only [abs_mul,abs_of_nonneg (by norm_num : 0≤(2:ℝ)),abs_of_pos ht,
      abs_of_nonneg (show 0≤b^2/(R w)^2 by positivity)]
    calc
      _ ≤ (2*t*4*(K*w))*(1/b^2+1/t) := by gcongr
      _ = _ := by ring
  have h2 : |t*(b^2/(R w)^2)*(J w)^2/(b^2+t*x^2)|≤4*t*K^2/b^2*w := by
    rw [abs_of_nonneg (by positivity)]
    calc
      _ ≤ (t*4*(K^2*w))/b^2 := by
        apply div_le_div₀ (by positivity) (by gcongr) (by positivity) (by linarith [mul_nonneg ht.le (sq_nonneg x)])
      _ = _ := by ring
  have hYb : |Y-1|≤A*w := by
    rw [hY]
    dsimp [A]
    calc
      _ ≤ |(b^2/(R w)^2-1)*(t*x^2/(b^2+t*x^2))-
          2*t*(b^2/(R w)^2)*J w*(x/(b^2+t*x^2))|+
          |t*(b^2/(R w)^2)*(J w)^2/(b^2+t*x^2)| := abs_add_le _ _
      _ ≤ _ := by linarith only [h0,h1,h2,abs_sub ((b^2/(R w)^2-1)*(t*x^2/(b^2+t*x^2))) (2*t*(b^2/(R w)^2)*J w*(x/(b^2+t*x^2)))]
  have hYsmall : |Y-1|≤1/2 := hYb.trans (by
    have hwA : w≤1/(2*A) := hw.2.le.trans ((min_le_right _ _).trans (min_le_right _ _))
    have hh := (le_div_iff₀ (by positivity : 0<2*A)).mp hwA
    nlinarith only [hh])
  have hlog := log_near_one_bound hYsmall
  have hlog' : -log Y≤2*A*w := by linarith [neg_abs_le (log Y),hYb]
  have hNorm' : log b-log (T w)≤K*w := by
    rw [abs_div,abs_of_pos hw.1] at hN
    exact (le_abs_self _).trans ((div_le_iff₀ hw.1).mp hN.le)
  have hEq : survivor b t x w=log b-log (T w)-((1+t)/(2*t))*log Y := by
    unfold survivor Twopiece2HalfJoint.studentLoss
    simp only [if_neg ht.ne']
    dsimp [T,R,J,Y]
    rw [log_div (by positivity : 1+t*((x-join b t w)/rightWidth b t w)^2≠0)
      (by positivity : 1+t*(x/b)^2≠0)]
    ring
  rw [hEq]
  apply (div_le_iff₀ hw.1).mpr
  nlinarith only [hNorm',mul_le_mul_of_nonneg_left hlog' (show 0≤(1+t)/(2*t) by positivity)]


theorem fractionVar_pos {t w : ℝ} (ht : t<1/2) (hC : 0<C t) (hw : w∈Ioo (0:ℝ) 1) :
    0<fractionVar t w := by
  have hM : 0<moment2 t := by unfold moment2; positivity [show 0<1-2*t by linarith]
  exact add_pos_of_nonneg_of_pos (mul_nonneg hC.le (sq_nonneg _))
    (mul_pos (mul_pos hM hw.1) (sub_pos.mpr hw.2))

theorem chart_local {b t w : ℝ} (hb : 0<b) (ht : t∈Ioo (0:ℝ) (1/2))
    (hC : 0<C t) (hw : w∈Ioo (0:ℝ) (1/2)) :
    chart b t w∈D ∧ 0<rightWidth b t w ∧ w*total b t w≤rightWidth b t w := by
  have hW : 0<total b t w := mul_pos hb (sqrt_pos.mpr (div_pos hC
    (fractionVar_pos ht.2 hC ⟨hw.1,hw.2.trans (by norm_num)⟩)))
  have hR : 0<rightWidth b t w := mul_pos (by linarith [hw.2]) hW
  refine ⟨⟨mul_nonneg hw.1.le hW.le,hR.le,add_pos_of_nonneg_of_pos (mul_nonneg hw.1.le hW.le) hR,
    ht.1.le,ht.2.le⟩,hR,?_⟩
  exact mul_le_mul_of_nonneg_right (by linarith [hw.2]) hW.le

theorem slope_envelope {b t : ℝ} (hb : 0<b) (ht : 0<t) (ht2 : t<1/2) :
    ∃ δ>0,δ≤1/2 ∧ ∃ g : ℝ→ℝ,Measurable g ∧ Integrable g (Q b t) ∧
      (∀ᵐ x ∂Q b t,∀ w∈Ioo (0:ℝ) δ,survivor b t x w/w≤g x) ∧
      (∫ x,g x ∂Q b t)<0 := by
  let _ := probability hb ⟨ht.le,by linarith⟩
  have hC := (drift_negative ht ht2).1
  obtain ⟨δ,hδ,hδ2,B,hB,hbound⟩ := slope_bound hb ht hC
  have hm (w : ℝ) : Measurable (fun x ↦ survivor b t x w/w) := by
    unfold survivor Twopiece2HalfJoint.studentLoss
    simp only [if_neg ht.ne']
    fun_prop
  have hc (x : ℝ) : ContinuousOn (fun w ↦ survivor b t x w/w) (Ioo (0:ℝ) δ) := by
    intro w hw
    have hw' : w∈Ioo (0:ℝ) (1/2) := ⟨hw.1,hw.2.trans_le hδ2⟩
    obtain ⟨hq,hr,ha⟩ := chart_local hb ⟨ht,ht2⟩ hC hw'
    have hF := fractionVar_pos ht2 hC ⟨hw.1,hw.2.trans ((hδ2).trans_lt (by norm_num))⟩
    have hW : 0<total b t w := by
      have h := hq.2.2.1
      change 0<w*total b t w+(1-w)*total b t w at h
      linarith
    have hT : ContinuousAt (total b t) w := by unfold total fractionVar; fun_prop (disch := exact hF.ne')
    have hR : ContinuousAt (rightWidth b t) w := (by fun_prop : ContinuousAt (fun x : ℝ ↦ 1-x) w).mul hT
    have hJ : ContinuousAt (join b t) w := by
      unfold join
      exact continuousAt_const.mul (continuousAt_const.sub ((by fun_prop : ContinuousAt (fun x : ℝ ↦ 1-2*x) w).mul hT))
    apply ContinuousAt.continuousWithinAt
    unfold survivor Twopiece2HalfJoint.studentLoss
    simp only [if_neg ht.ne']
    have hDen : 1+t*((x-join b t w)/rightWidth b t w)^2≠0 := by positivity
    fun_prop (disch := first | exact hW.ne' | exact hr.ne' | exact hDen | exact hw.1.ne')
  have hf : Measurable (tangent b t) := by unfold tangent locScore scaleFactor; fun_prop
  obtain ⟨U,g,hU,h0,hgm,hgi,hgb,hgg⟩ :=
    exists_integrable_neighborhood_envelope (z:=(0:ℝ)) (domain:=Ioo 0 δ) (embed:=id)
      (L:=fun x w ↦ survivor b t x w/w) (floor:=tangent b t) (upper:=fun _ ↦ B)
      (fun w _ ↦ hm w) hc hf (tangent_integrable hb ht ht2) (integrable_const B)
      (ae_of_all _ fun x w hw ↦ hbound w hw x) (by
        filter_upwards [] with x ε hε
        have hlim : Tendsto (fun w ↦ survivor b t x w/w) (𝓝[>] (0:ℝ)) (𝓝 (tangent b t x)) := by
          simpa [survivor_zero hC,smul_eq_mul,div_eq_mul_inv,mul_comm] using
            (survivor_derivative hb ht hC x).tendsto_slope_zero_right
        have hnear := hlim.eventually (Iio_mem_nhds (lt_add_of_pos_right _ hε))
        obtain ⟨W,hW,hsub⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp hnear
        exact ⟨W,hW,fun w hw ↦ (hsub ⟨hw.2,hw.1.1⟩).le⟩)
      (tangent_mean_negative hb ht ht2)
  obtain ⟨e,he,hsub⟩ := Metric.mem_nhds_iff.mp (hU.mem_nhds h0)
  refine ⟨min e δ,lt_min he hδ,(min_le_right _ _).trans hδ2,g,hgm,hgi,?_,hgg⟩
  filter_upwards [hgb] with x hx w hw
  apply hx w
  refine ⟨⟨hw.1,hw.2.trans_le (min_le_right _ _)⟩,hsub ?_⟩
  simpa [Metric.mem_ball,Real.dist_eq,abs_of_pos hw.1] using hw.2.trans_le (min_le_left e δ)

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def fit {b t : ℝ} (s : IIDSample P (Q b t)) (n : ℕ) (ω : Ω) (q : V) :=
  HalfStudentFiniteTruth.fit s n ω q ∧ q 3=t ∧ mean q=b*halfOrdExt t ∧
    HalfStudentNormalHeldGeometry.variance q=b^2*C t

theorem fraction_cont {b t : ℝ} (hb : 0<b) : ContinuousAt fraction (truth b t) := by
  unfold fraction
  apply ContinuousAt.div
  · exact (PiLp.continuous_apply 2 _ 1).continuousAt
  · exact ((PiLp.continuous_apply 2 _ 1).add (PiLp.continuous_apply 2 _ 2)).continuousAt
  · change 0+b≠0
    simpa using hb.ne'

/-- At a finite Student half truth, fixing both moments and degrees of
freedom makes the exact closed-domain maximum equal to the truth with
probability tending to one. Hence every normalization has the degenerate
limit; no conditional local optimizer premise is needed. -/
theorem global_exact {b t : ℝ} (hb : 0<b) (ht : 0<t) (ht2 : t<1/2)
    (s : IIDSample P (Q b t)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬fit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | m.estimate n ω≠truth b t}) atTop (𝓝 0) := by
  have ht' : t∈Icc (0:ℝ) (1/2) := ⟨ht.le,ht2.le⟩
  have ht1 : t∈Icc (0:ℝ) 1 := ⟨ht.le,by linarith⟩
  let _ := probability hb ht1
  have hc := HalfStudentFiniteTruth.likelihood_consistent hb ht' s m
    (tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hf (Eventually.of_forall fun _ ↦ bot_le)
      (Eventually.of_forall fun n ↦ measure_mono (fun ω hbad hgood ↦ hbad hgood.1)))
  obtain ⟨δ,hδ,hδ2,g,hgm,hgi,hgb,hgg⟩ := slope_envelope hb ht ht2
  let L (x w : ℝ) := if w=0 then 0 else survivor b t x w/w
  have h0 (x : ℝ) : L x 0=0 := by simp [L]
  obtain ⟨η,hη,G,hG,hgap⟩ := excludes_of_envelope s (L:=L) (truth:=0) (S:=Ioo 0 δ)
    (by simp_rw [h0]; exact measurable_const) (by simp_rw [h0]; exact integrable_zero _ _ _) hgm hgi
    (by filter_upwards [hgb] with x hx w hw; simpa [L,hw.1.ne'] using hx w hw)
    (by simpa [h0] using hgg)
  have hr : ∃ ε>0,∀ q : V,dist q (truth b t)<ε→fraction q<δ := by
    have h := fraction_cont hb (t:=t)
    have he : fraction (truth b t)=0 := by simp [fraction,truth]
    have hh := h (Iio_mem_nhds (show fraction (truth b t)<δ by rw [he];exact hδ))
    exact Metric.mem_nhds_iff.mp hh
  obtain ⟨ε,hε,hε'⟩ := hr
  have hcons := (tendstoInMeasure_iff_dist.mp hc) ε hε
  have hz : P {ω | ¬∀ i,0<s.obs i ω}=0 := ae_iff.mp (HalfStudentFiniteTruth.positive_sample s)
  have hC := (drift_negative ht ht2).1
  have hlim := (((hcons.add hG).add hf).add (tendsto_const_nhds (x:=(0:ℝ≥0∞))))
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (by simpa using hlim)
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  calc
    _ ≤ P ((({ω | ε≤dist (m.estimate n ω) (truth b t)}∪(G n)ᶜ)∪
        {ω | ¬fit s n ω (m.estimate n ω)})∪{ω | ¬∀ i,0<s.obs i ω}) := by
      apply measure_mono
      intro ω hbad
      by_contra hn
      simp only [mem_union,mem_compl_iff,mem_setOf_eq,not_or,not_not,not_le] at hn
      obtain ⟨⟨⟨hnear,hgood⟩,hfit⟩,hobs⟩ := hn
      let q := m.estimate n ω
      let w := fraction q
      have hq := hfit.1.1
      have hqe : q=chart b t w := chart_exact hb hC hq hfit.2.1 hfit.2.2.1 hfit.2.2.2
      have hw0 : 0<w := by
        have hw := (fraction_mem hq).1
        by_contra! hz
        have he : w=0 := le_antisymm hz hw
        apply hbad
        change q=truth b t
        rw [hqe,he,chart_zero hC]
      have hw : w∈Ioo (0:ℝ) δ := ⟨hw0,hε' q hnear⟩
      have hneg := hgap n ω hgood w hw
      unfold meanGap at hneg
      simp only [h0,empiricalMean,Finset.sum_const,smul_eq_mul,nsmul_eq_mul,mul_zero,zero_sub] at hneg
      have hL (x : ℝ) : L x w=survivor b t x w/w := by simp [L,hw0.ne']
      simp_rw [hL,← Finset.sum_div] at hneg
      have hsneg : (∑ i∈Finset.range n,survivor b t (s.obs i ω) w)<0 := by
        by_contra! hnon
        have hnn := mul_nonneg (inv_nonneg.mpr (Nat.cast_nonneg n)) (div_nonneg hnon hw0.le)
        linarith
      let z (i : ℕ) := density (s.obs i ω) q/H b t (s.obs i ω)
      have hprod : 1≤∏ i∈Finset.range n,z i := hfit.1.2
      have hzpos (i : ℕ) (hi : i∈Finset.range n) : 0<z i := by
        apply lt_of_le_of_ne (div_nonneg (HalfStudentNormalConfine.density_nonneg hq _) (H_pos hb t _).le)
        intro he
        rw [Finset.prod_eq_zero hi he.symm] at hprod
        norm_num at hprod
      obtain ⟨hchart,hr,ha⟩ := chart_local hb ⟨ht,ht2⟩ hC ⟨hw0,hw.2.trans_le hδ2⟩
      have hsum : (∑ i∈Finset.range n,log (z i))≤∑ i∈Finset.range n,survivor b t (s.obs i ω) w := by
        apply Finset.sum_le_sum
        intro i hi
        have hpos : 0<density (s.obs i ω) q := by
          have h := hzpos i hi
          change 0<density (s.obs i ω) q/H b t (s.obs i ω) at h
          simpa using (lt_div_iff₀ (H_pos hb t _)).mp h
        change log (density (s.obs i ω) q/H b t (s.obs i ω))≤_
        rw [log_div hpos.ne' (H_pos hb t _).ne',hqe]
        exact survivor_upper hb ht' hchart hr ha (hqe ▸ hpos)
      have hlog : 0≤∑ i∈Finset.range n,log (z i) := by
        rw [← log_prod (fun i hi ↦ (hzpos i hi).ne')]
        exact log_nonneg hprod
      linarith
    _ ≤ _ := by
      let A : Set Ω := {ω | ε≤dist (m.estimate n ω) (truth b t)}
      let F : Set Ω := {ω | ¬fit s n ω (m.estimate n ω)}
      let E : Set Ω := {ω | ¬∀ i,0<s.obs i ω}
      change P (((A∪(G n)ᶜ)∪F)∪E)≤P A+P (G n)ᶜ+P F
      have HH : P E=0 := hz
      calc
        _ ≤ P (((A∪(G n)ᶜ)∪F))+P E := measure_union_le _ _
        _ ≤ (P (A∪(G n)ᶜ)+P F)+P E := add_le_add_left (measure_union_le _ _) _
        _ ≤ (P A+P (G n)ᶜ+P F)+P E := add_le_add_left (add_le_add_left (measure_union_le _ _) _) _
        _ = _ := by rw [HH,add_zero]

end Sample


open HalfStudentNormalReported (inwardParam outwardParam inwardEstimator inward_mem outward_mem inward_outward density_inward)
open HalfHeldCrossingRate (toInward toPhysical inward_physical)

noncomputable def translatedLaw (right : Bool) (e b t : ℝ) :=
  (Q b t).map (toPhysical right e)

noncomputable def physicalHeld (right : Bool) (e b t : ℝ) (q : V) : Prop :=
  q 3=t ∧ mean q=toPhysical right e (b*halfOrdExt t) ∧
    HalfStudentNormalHeldGeometry.variance q=b^2*C t

theorem physicalHeld_inward (right : Bool) (e b t : ℝ) (q : V) :
    physicalHeld right e b t q ↔
      inwardParam right e q 3=t ∧ mean (inwardParam right e q)=b*halfOrdExt t ∧
        HalfStudentNormalHeldGeometry.variance (inwardParam right e q)=b^2*C t := by
  unfold physicalHeld
  rw [HalfStudentBothHeldReport.mean_inward,HalfStudentBothHeldReport.variance_inward]
  have he : inwardParam right e q 3=q 3 := rfl
  rw [he]
  cases right <;> simp [toInward,toPhysical] <;> intro ht' hv <;> constructor <;> intro h <;> linarith

theorem physical_truth_held (right : Bool) (e b t : ℝ) :
    physicalHeld right e b t (outwardParam right e (truth b t)) := by
  apply (physicalHeld_inward right e b t _).mpr
  rw [inward_outward]
  simp [truth,mean,HalfStudentNormalHeldGeometry.variance,C] <;> ring <;> simp

section Translated
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def inwardSample (right : Bool) (e : ℝ) {b t : ℝ}
    (s : IIDSample P (translatedLaw right e b t)) : IIDSample P (Q b t) := by
  have hmap : (translatedLaw right e b t).map (toInward right e)=Q b t := by
    unfold translatedLaw
    rw [Measure.map_map (HalfHeldCrossingRate.inward_measurable right e) (HalfHeldCrossingRate.physical_measurable right e)]
    have he : toInward right e ∘ toPhysical right e=id := funext (inward_physical right e)
    rw [he,Measure.map_id]
  refine {obs:=fun i ω ↦ toInward right e (s.obs i ω)
          independent:=s.independent.comp (fun _ ↦ toInward right e) (fun _ ↦ HalfHeldCrossingRate.inward_measurable right e)
          law:=?_}
  intro i
  have h := (s.mapObservations (HalfHeldCrossingRate.inward_measurable right e)).law i
  change HasLaw (fun ω ↦ toInward right e (s.obs i ω)) ((translatedLaw right e b t).map (toInward right e)) P at h
  rw [hmap] at h
  exact h

noncomputable def translatedFit {b t : ℝ} (right : Bool) (e : ℝ)
    (s : IIDSample P (translatedLaw right e b t)) (n : ℕ) (ω : Ω) (q : V) :=
  q∈D ∧ physicalHeld right e b t q ∧ ∀ p∈D,physicalHeld right e b t p→
    (∏ i∈Finset.range n,density (s.obs i ω) p)≤∏ i∈Finset.range n,density (s.obs i ω) q

theorem fit_inward {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) (1/2))
    (right : Bool) (e : ℝ) (s : IIDSample P (translatedLaw right e b t)) (n : ℕ) (ω : Ω)
    {q : V} (hf : translatedFit right e s n ω q)
    (hobs : ∀ i,0<(inwardSample right e s).obs i ω) :
    fit (inwardSample right e s) n ω (inwardParam right e q) := by
  refine ⟨⟨inward_mem right e hf.1,?_⟩,(physicalHeld_inward right e b t q).mp hf.2.1⟩
  have hp := outward_mem right e (HalfStudentFiniteTruth.truth_mem hb ht)
  have hc := hf.2.2 (outwardParam right e (truth b t)) hp (physical_truth_held right e b t)
  rw [Finset.prod_div_distrib]
  apply (one_le_div (Finset.prod_pos fun i _ ↦ H_pos hb t _)).mpr
  have he (i : ℕ) : density ((inwardSample right e s).obs i ω) (truth b t)=
      density (s.obs i ω) (outwardParam right e (truth b t)) := by
    change density (toInward right e (s.obs i ω)) (truth b t)=_
    calc
      _ = density (toInward right e (s.obs i ω)) (inwardParam right e (outwardParam right e (truth b t))) := by rw [inward_outward]
      _ = _ := density_inward right e _ _
  have he' (i : ℕ) : density ((inwardSample right e s).obs i ω) (inwardParam right e q)=
      density (s.obs i ω) q := density_inward right e _ _
  have hH (i : ℕ) : H b t ((inwardSample right e s).obs i ω)=density ((inwardSample right e s).obs i ω) (truth b t) :=
    (HalfStudentFiniteTruth.truth_density hb (hobs i)).symm
  simp_rw [hH,he,he']
  exact hc

/-- Complete all-three-held finite Student half-face result, for either
translation/reflection. The global estimator equals the physical
boundary truth with probability tending to one. -/
theorem translated_global_exact (right : Bool) (e : ℝ) {b t : ℝ}
    (hb : 0<b) (ht : 0<t) (ht2 : t<1/2)
    (s : IIDSample P (translatedLaw right e b t)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬translatedFit right e s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | m.estimate n ω≠outwardParam right e (truth b t)}) atTop (𝓝 0) := by
  let s' := inwardSample right e s
  let m' := inwardEstimator right e m
  have hobs : P {ω | ¬∀ i,0<s'.obs i ω}=0 := ae_iff.mp (HalfStudentFiniteTruth.positive_sample s')
  have hf' : Tendsto (fun n ↦ P {ω | ¬fit s' n ω (m'.estimate n ω)}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa using hf.add (tendsto_const_nhds (x:=(0:ℝ≥0∞)))) (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    calc
      _ ≤ P ({ω | ¬translatedFit right e s n ω (m.estimate n ω)}∪{ω | ¬∀ i,0<s'.obs i ω}) := by
        apply measure_mono
        intro ω hw
        by_contra! hbad
        simp only [mem_union,not_or,mem_setOf_eq,not_not] at hbad
        exact hw (fit_inward hb ⟨ht.le,ht2.le⟩ right e s n ω hbad.1 (fun i ↦ lt_of_not_ge (fun hh ↦ hbad.2 ⟨i,hh⟩)))
      _ ≤ _ := by
        have h := measure_union_le (μ:=P) {ω | ¬translatedFit right e s n ω (m.estimate n ω)} {ω | ¬∀ i,0<s'.obs i ω}
        rw [hobs,add_zero] at h
        exact h
  have H := global_exact hb ht ht2 s' m' hf'
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hbad heq
  apply hbad
  have he : inwardParam right e (m.estimate n ω)=inwardParam right e (outwardParam right e (truth b t)) := by
    rw [inward_outward]
    exact heq
  have hout (q : V) : outwardParam right e (inwardParam right e q)=q := by
    ext i
    cases right <;> fin_cases i <;> simp [outwardParam,inwardParam,toPhysical,toInward] <;> ring
  have hi : Function.Injective (inwardParam right e) := fun p q h ↦ by
    have hh := congrArg (outwardParam right e) h
    rwa [hout,hout] at hh
  exact hi he

end Translated

#print axioms translated_global_exact
#print axioms global_exact
#print axioms slope_envelope
#print axioms slope_bound
#print axioms survivor_derivative
#print axioms tangent_mean_negative
#print axioms survivor_upper
#print axioms chart_exact
#print axioms join_derivative
#print axioms score_means
#print axioms drift_negative
end Asymptotics.HalfStudentFiniteHeldDrift
end
