module

public import Asymptotics.Families.SkewStudentNormalFace
public import Asymptotics.Families.SkewNormalInteriorMoments
import all Asymptotics.Face.StudentTUnconditional
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped Interval ENNReal ContDiff InnerProductSpace
open RealInnerProductSpace

namespace Asymptotics.SkewStudentNormalCDF

open UnivariateML.SkewLSGaussian (φ Φ phi_formula phi_hasDerivAt cdf_hasDerivAt cdf_zero)

noncomputable def kernelExt (s x : ℝ) :=
  exp (-(log (2*π)/2)+Binet.tRatioExt s-(1+s)*x^2*Binet.logQuot (s*x^2)/2)

noncomputable def kernelDeriv (s x : ℝ) :=
  kernelExt s x*(deriv Binet.tRatioExt s-x^2*Binet.logQuot (s*x^2)/2-
    (1+s)*x^4*deriv Binet.logQuot (s*x^2)/2)

theorem kernel_zero (x : ℝ) : kernelExt 0 x=φ x := by
  unfold kernelExt
  rw [Binet.tRatioExt_zero]
  simp only [zero_mul,Binet.logQuot_zero,add_zero,zero_add,one_mul,mul_one]
  rw [phi_formula,exp_sub,exp_neg (log (2*π)/2),← log_sqrt (by positivity : 0≤2*π),
    exp_log (sqrt_pos.2 (by positivity)),one_div,exp_neg]
  rw [div_eq_mul_inv]
  
theorem kernel_deriv {s x : ℝ} (hs : -1<s) (hx : -1<s*x^2) :
    HasDerivAt (fun t ↦ kernelExt t x) (kernelDeriv s x) s := by
  have hratio : HasDerivAt Binet.tRatioExt (deriv Binet.tRatioExt s) s :=
    (Binet.tRatioExt_hasDeriv hs).differentiableAt.hasDerivAt
  have hq := (Binet.logQuot_analytic hx).differentiableAt.hasDerivAt
  have harg := (hasDerivAt_id s).mul_const (x^2)
  have hq' := hq.comp s harg
  have h := ((hratio.const_add (-(log (2*π)/2))).sub
    ((((hasDerivAt_id s).const_add 1).mul_const (x^2)).mul hq' |>.div_const 2)).exp
  convert h using 1
  · funext t
    simp [kernelExt,Function.comp_def,add_comm]
  · unfold kernelDeriv kernelExt
    simp only [Function.comp_apply,id_eq,Pi.sub_apply,Pi.mul_apply]
    ring

theorem kernelDeriv_zero (x : ℝ) : kernelDeriv 0 x=φ x*((x^4-2*x^2-1)/4) := by
  rw [kernelDeriv,kernel_zero,Binet.tRatioExt_first.deriv]
  simp only [zero_mul,Binet.logQuot_zero,Binet.logQuot_first.deriv,zero_add,one_mul,mul_one]
  ring

theorem kernelExt_eq {s : ℝ} (hs : 0<s) (hs' : s≤1) (x : ℝ) :
    kernelExt s x=UnivariateML.TDist.density 0 s⁻¹ 1 x := by
  let q : StudentCommon.V := WithLp.toLp 2 ![0,0,s]
  have hq : q∈Face.StudentT.domain := ⟨hs.le,hs'⟩
  have h := StudentSmallDf.logDensity_eq_tdist x (q:=q) (show 0<q 2 from hs)
  rw [← Face.StudentT.logDensityExt_eq x hq] at h
  simpa [q,Face.StudentT.logDensityExt,kernelExt] using h

def kernelDomain : Set (ℝ×ℝ) := {q | -1<q.1 ∧ -1<q.1*q.2^2}

theorem kernel_continuousOn : ContinuousOn (fun q : ℝ×ℝ ↦ kernelExt q.1 q.2) kernelDomain := by
  intro q hq
  have h1 : ContinuousAt (fun w : ℝ×ℝ ↦ Binet.tRatioExt w.1) q :=
    ((Binet.tRatioExt_hasDeriv hq.1).continuousAt.comp' continuous_fst.continuousAt)
  have h2 : ContinuousAt (fun w : ℝ×ℝ ↦ Binet.logQuot (w.1*w.2^2)) q :=
    ((Binet.logQuot_analytic hq.2).continuousAt.comp'
      (f:=fun w : ℝ×ℝ ↦ w.1*w.2^2) (by fun_prop))
  unfold kernelExt
  exact (((continuousAt_const.add h1).sub
    (((continuous_fst.continuousAt.const_add 1).mul (continuous_snd.continuousAt.pow 2)).mul h2 |>.div_const 2)).rexp).continuousWithinAt

theorem kernelDeriv_continuousOn : ContinuousOn (fun q : ℝ×ℝ ↦ kernelDeriv q.1 q.2) kernelDomain := by
  intro q hq
  have h1 : ContinuousAt (fun w : ℝ×ℝ ↦ deriv Binet.tRatioExt w.1) q :=
    (Face.StudentT.ratioDeriv_cont hq.1).comp' continuous_fst.continuousAt
  have h2 : ContinuousAt (fun w : ℝ×ℝ ↦ Binet.logQuot (w.1*w.2^2)) q :=
    (Face.StudentT.logQuot_cont hq.2).comp' (f:=fun w : ℝ×ℝ ↦ w.1*w.2^2) (by fun_prop)
  have h3 : ContinuousAt (fun w : ℝ×ℝ ↦ deriv Binet.logQuot (w.1*w.2^2)) q :=
    (Face.StudentT.logQuotDeriv_cont hq.2).comp' (f:=fun w : ℝ×ℝ ↦ w.1*w.2^2) (by fun_prop)
  unfold kernelDeriv
  exact (kernel_continuousOn q hq).mul
    ((h1.sub ((continuous_snd.continuousAt.pow 2).mul h2 |>.div_const 2)).sub
      (((continuous_fst.continuousAt.const_add 1).mul (continuous_snd.continuousAt.pow 4)).mul h3 |>.div_const 2)).continuousWithinAt


noncomputable def ordinaryCDFExt (s z : ℝ) :=
  1/2+z*(∫ u in Ioc (0:ℝ) 1,kernelExt s (z*u))

theorem ordinaryCDFExt_zero (z : ℝ) : ordinaryCDFExt 0 z=Φ z := by
  unfold ordinaryCDFExt
  simp_rw [kernel_zero]
  rw [← intervalIntegral.integral_of_le (by norm_num : (0:ℝ)≤1)]
  have h := intervalIntegral.smul_integral_comp_mul_right (f:=φ) (a:=0) (b:=1) z
  simp only [zero_mul,one_mul,smul_eq_mul] at h
  simp_rw [mul_comm _ z] at h
  rw [h,← cdf_zero,UnivariateML.SkewLSGaussian.cdf_integral 0,
    UnivariateML.SkewLSGaussian.cdf_integral z,
    ← intervalIntegral.integral_Iic_sub_Iic UnivariateML.SkewLSGaussian.phi_integrable.integrableOn
      UnivariateML.SkewLSGaussian.phi_integrable.integrableOn]
  ring

theorem ordinaryCDFExt_interior {s : ℝ} (hs : 0<s) (hs' : s≤1) (z : ℝ) :
    ordinaryCDFExt s z=UnivariateML.StudentSkew.studentCDF s⁻¹ z := by
  unfold ordinaryCDFExt
  simp_rw [kernelExt_eq hs hs']
  exact (SkewStudentCDF.cdf_unit (inv_pos.mpr hs) z).symm

theorem kernelDeriv_integral (z : ℝ) :
    z*(∫ u in Ioc (0:ℝ) 1,kernelDeriv 0 (z*u))= -φ z*(z^3+z)/4 := by
  rw [← intervalIntegral.integral_of_le (by norm_num : (0:ℝ)≤1)]
  have h := intervalIntegral.smul_integral_comp_mul_right (f:=kernelDeriv 0) (a:=0) (b:=1) z
  simp only [zero_mul,one_mul,smul_eq_mul] at h
  simp_rw [mul_comm _ z] at h
  rw [h]
  let F (y : ℝ) := -φ y*(y^3+y)/4
  have hFd (y : ℝ) : HasDerivAt F (kernelDeriv 0 y) y := by
    have h := (((phi_hasDerivAt y).neg.mul
      (((hasDerivAt_id y).pow 3).add (hasDerivAt_id y))).div_const 4)
    convert h using 1
    · rfl
    · rw [kernelDeriv_zero]
      simp only [id_eq,Pi.add_apply,Pi.pow_apply,Pi.neg_apply]
      ring
  have hc : Continuous (kernelDeriv 0) := by
    change Continuous (fun x ↦ kernelDeriv 0 x)
    simp_rw [kernelDeriv_zero]
    exact ((continuous_iff_continuousAt.mpr fun x ↦ (phi_hasDerivAt x).continuousAt).mul
      (((continuous_id.pow 4).sub (continuous_const.mul (continuous_id.pow 2))).sub continuous_const |>.div_const 4))
  rw [intervalIntegral.integral_eq_sub_of_hasDerivAt (fun y _ ↦ hFd y) (hc.intervalIntegrable _ _)]
  simp [F]

theorem ordinaryCDFExt_derivative (z : ℝ) :
    HasDerivAt (fun s ↦ ordinaryCDFExt s z) (-φ z*(z^3+z)/4) 0 := by
  let δ := 1/(2*(1+z^2))
  have hδ : 0<δ := by dsimp [δ]; positivity
  let K := Icc (-δ) δ ×ˢ Icc (-|z|) |z|
  have hK : IsCompact K := isCompact_Icc.prod isCompact_Icc
  have hKD : K⊆kernelDomain := by
    intro q hq
    have h1 : -δ≤q.1 := hq.1.1
    have h2 : |q.2|≤|z| := abs_le.mpr hq.2
    have hsq := pow_le_pow_left₀ (abs_nonneg q.2) h2 2
    rw [sq_abs,sq_abs] at hsq
    have hδle : δ≤1/2 := by
      dsimp [δ]
      apply (div_le_iff₀ (by positivity : 0<2*(1+z^2))).2
      nlinarith [sq_nonneg z]
    have hδz : δ*z^2≤1/2 := by
      dsimp [δ]
      rw [div_mul_eq_mul_div]
      apply (div_le_iff₀ (by positivity : 0<2*(1+z^2))).2
      linarith
    have h := mul_le_mul_of_nonneg_right h1 (sq_nonneg q.2)
    have hh := mul_le_mul_of_nonneg_left hsq hδ.le
    exact ⟨by linarith,by nlinarith only [h,hh,hδz]⟩
  obtain ⟨C,hC⟩ := (hK.image_of_continuousOn (kernelDeriv_continuousOn.mono hKD)).isBounded.exists_norm_le
  obtain ⟨D,hD⟩ := (hK.image_of_continuousOn (kernel_continuousOn.mono hKD)).isBounded.exists_norm_le
  let S := Icc (-δ) δ
  have hS : S∈𝓝 (0:ℝ) := Icc_mem_nhds (neg_neg_of_pos hδ) hδ
  have hm (s : ℝ) (hs : s∈S) (u : ℝ) (hu : u∈Ioc (0:ℝ) 1) : (s,z*u)∈K := by
    refine ⟨hs,abs_le.mp ?_⟩
    rw [abs_mul,abs_of_nonneg hu.1.le]
    exact mul_le_of_le_one_right (abs_nonneg _) hu.2
  have h0 : (0:ℝ)∈S := ⟨by linarith,hδ.le⟩
  have hmeas (s : ℝ) (hs : s∈S) : AEStronglyMeasurable (fun u ↦ kernelExt s (z*u))
      (volume.restrict (Ioc (0:ℝ) 1)) :=
    (kernel_continuousOn.comp (by fun_prop : ContinuousOn (fun u : ℝ ↦ (s,z*u)) (Ioc 0 1))
      (fun u hu ↦ hKD (hm s hs u hu))).aestronglyMeasurable measurableSet_Ioc
  have hi : Integrable (fun u ↦ kernelExt 0 (z*u)) (volume.restrict (Ioc (0:ℝ) 1)) := by
    apply (integrable_const (|D|+1:ℝ)).mono' (hmeas 0 h0)
    filter_upwards [ae_restrict_mem measurableSet_Ioc] with u hu
    exact (hD _ (mem_image_of_mem _ (hm 0 h0 u hu))).trans (by linarith [le_abs_self D])
  have hdm : AEStronglyMeasurable (fun u ↦ kernelDeriv 0 (z*u)) (volume.restrict (Ioc (0:ℝ) 1)) :=
    (kernelDeriv_continuousOn.comp (by fun_prop : ContinuousOn (fun u : ℝ ↦ ((0:ℝ),z*u)) (Ioc 0 1))
      (fun u hu ↦ hKD (hm 0 h0 u hu))).aestronglyMeasurable measurableSet_Ioc
  obtain ⟨_,hder⟩ := hasDerivAt_integral_of_dominated_loc_of_deriv_le
    (F:=fun s u ↦ kernelExt s (z*u)) (F':=fun s u ↦ kernelDeriv s (z*u))
    (μ:=volume.restrict (Ioc (0:ℝ) 1)) (x₀:=0) (s:=S) (bound:=fun _ ↦ |C|+1)
    hS (Filter.Eventually.mono hS hmeas) hi hdm
    (by
      filter_upwards [ae_restrict_mem measurableSet_Ioc] with u hu
      intro s hs
      exact (hC _ (mem_image_of_mem _ (hm s hs u hu))).trans (by linarith [le_abs_self C]))
    (integrable_const _)
    (by
      filter_upwards [ae_restrict_mem measurableSet_Ioc] with u hu
      intro s hs
      exact kernel_deriv (hKD (hm s hs u hu)).1 (hKD (hm s hs u hu)).2)
  have hh := (hder.const_mul z).const_add (1/2:ℝ)
  rw [kernelDeriv_integral z] at hh
  exact hh


theorem cdfInv_eq {t : ℝ} (ht : 0≤t) (z : ℝ) :
    SkewStudentCDF.cdfInv t z=ordinaryCDFExt (t/(1+t)) z := by
  rcases ht.eq_or_lt with h|h
  · simp [← h,SkewStudentCDF.cdfInv,ordinaryCDFExt_zero]
  · rw [SkewStudentCDF.cdfInv,if_neg h.ne',ordinaryCDFExt_interior (div_pos h (by positivity))
      ((div_le_one (by positivity : 0<1+t)).2 (by linarith))]
    congr 1
    field_simp [h.ne']

theorem cdfInv_shape_derivative (z : ℝ) :
    HasDerivWithinAt (fun t ↦ SkewStudentCDF.cdfInv t z)
      (-φ z*(z^3+z)/4) (Ici (0:ℝ)) 0 := by
  have harg : HasDerivAt (fun t : ℝ ↦ t/(1+t)) 1 0 := by
    convert ((hasDerivAt_id (0:ℝ)).div ((hasDerivAt_id (0:ℝ)).const_add 1) (by norm_num)) using 1
    · funext t
      simp [add_comm]
    · norm_num
  have h := ordinaryCDFExt_derivative z
  have h' : HasDerivAt (fun s ↦ ordinaryCDFExt s z) (-φ z*(z^3+z)/4) (0/(1+0)) := by simpa using h
  have hh := h'.comp 0 harg
  have hfin : HasDerivAt (fun t : ℝ ↦ ordinaryCDFExt (t/(1+t)) z)
      (-φ z*(z^3+z)/4) 0 := by simpa [Function.comp_def] using hh
  apply hfin.hasDerivWithinAt.congr
  · intro t ht
    exact cdfInv_eq ht z
  · exact cdfInv_eq le_rfl z


theorem kernelDomain_open : IsOpen kernelDomain := by
  change IsOpen ({q : ℝ×ℝ | -1<q.1}∩{q : ℝ×ℝ | -1<q.1*q.2^2})
  exact (isOpen_lt continuous_const continuous_fst).inter
    (isOpen_lt continuous_const (show Continuous (fun q : ℝ×ℝ ↦ q.1*q.2^2) by fun_prop))

theorem ratio_contDiff : ContDiffOn ℝ 1 Binet.tRatioExt (Ioi (-1:ℝ)) := by
  rw [show (1:ℕ∞ω)=(0:ℕ∞ω)+1 by simp,contDiffOn_succ_iff_deriv_of_isOpen isOpen_Ioi]
  refine ⟨fun t ht ↦ (Binet.tRatioExt_hasDeriv ht).differentiableAt.differentiableWithinAt,?_,?_⟩
  · simp
  · rw [contDiffOn_zero]
    exact fun t ht ↦ (Face.StudentT.ratioDeriv_cont ht).continuousWithinAt

theorem kernel_contDiff : ContDiffOn ℝ 1 (fun q : ℝ×ℝ ↦ kernelExt q.1 q.2) kernelDomain := by
  have ht : ContDiffOn ℝ 1 (fun q : ℝ×ℝ ↦ q.1) kernelDomain := contDiff_fst.contDiffOn
  have hx : ContDiffOn ℝ 1 (fun q : ℝ×ℝ ↦ q.2) kernelDomain := contDiff_snd.contDiffOn
  have hr := ratio_contDiff.comp ht (fun q hq ↦ hq.1)
  have harg := ht.mul (hx.pow 2)
  have hq : ContDiffOn ℝ 1 Binet.logQuot (Ioi (-1:ℝ)) := by
    intro t ht
    exact (Binet.logQuot_analytic ht).contDiffAt.contDiffWithinAt
  have hl := hq.comp harg (fun q hq ↦ hq.2)
  unfold kernelExt
  exact ((contDiffOn_const.add hr).sub (((((contDiffOn_const (c:=(1:ℝ))).add ht).mul (hx.pow 2)).mul hl).div_const 2)).exp

theorem ordinaryCDFExt_contDiff :
    ContDiffOn ℝ 1 (fun q : ℝ×ℝ ↦ ordinaryCDFExt q.1 q.2) kernelDomain := by
  let f (q : ℝ×ℝ) (u : ℝ) := kernelExt q.1 (q.2*u)
  have hf : ContDiffOn ℝ 1 f.uncurry (kernelDomain ×ˢ Icc (0:ℝ) 1) := by
    have h : ContDiffOn ℝ 1 (fun qu : (ℝ×ℝ)×ℝ ↦ (qu.1.1,qu.1.2*qu.2))
        (kernelDomain ×ˢ Icc (0:ℝ) 1) := by fun_prop
    apply kernel_contDiff.comp h
    intro qu hqu
    refine ⟨hqu.1.1,?_⟩
    have h1 := hqu.1.2
    have hu : qu.2∈Icc (0:ℝ) 1 := hqu.2
    have hu2 : qu.2^2≤1 := by nlinarith [mul_nonneg hu.1 (sub_nonneg.mpr hu.2)]
    by_cases ht : 0≤qu.1.1
    · nlinarith [mul_nonneg ht (sq_nonneg (qu.1.2*qu.2))]
    · have h' := mul_le_mul_of_nonpos_left hu2 (mul_nonpos_of_nonpos_of_nonneg (le_of_not_ge ht) (sq_nonneg qu.1.2))
      nlinarith only [h',h1,show qu.1.1*(qu.1.2*qu.2)^2=qu.1.1*qu.1.2^2*qu.2^2 by ring]
  have hi := ContDiffOn.parametric_integral (μ:=volume) kernelDomain_open isCompact_Icc
    (show Ioc (0:ℝ) 1⊆Icc 0 1 from Ioc_subset_Icc_self) hf
    (by simp : volume (Ioc (0:ℝ) 1)≠⊤)
  have h := (contDiffOn_const (c:=(1/2:ℝ))).add (contDiff_snd.contDiffOn.mul hi)
  exact h

/-- Exact joint inverse-df and CDF-argument derivative at the normal seam. -/
theorem ordinaryCDFExt_joint_derivative (z : ℝ) :
    HasFDerivAt (fun q : ℝ×ℝ ↦ ordinaryCDFExt q.1 q.2)
      ((-φ z*(z^3+z)/4) • ContinuousLinearMap.fst ℝ ℝ ℝ+
        φ z • ContinuousLinearMap.snd ℝ ℝ ℝ) (0,z) := by
  have hz : ((0:ℝ),z)∈kernelDomain := by constructor <;> norm_num
  let F (q : ℝ×ℝ) := ordinaryCDFExt q.1 q.2
  have hd := ((ordinaryCDFExt_contDiff.differentiableOn (by norm_num) _ hz).differentiableAt
    (kernelDomain_open.mem_nhds hz)).hasFDerivAt
  have h₁ : HasDerivAt (fun t : ℝ ↦ (t,z)) (1,0) 0 :=
    (hasDerivAt_id (0:ℝ)).prodMk (hasDerivAt_const 0 z)
  have h₂ : HasDerivAt (fun t : ℝ ↦ ((0:ℝ),t)) (0,1) z :=
    (hasDerivAt_const z (0:ℝ)).prodMk (hasDerivAt_id z)
  have hd1 := hd.comp_hasDerivAt 0 h₁
  have hd2 := hd.comp_hasDerivAt z h₂
  have ha : fderiv ℝ F (0,z) (1,0)=-φ z*(z^3+z)/4 := by
    apply hd1.unique
    exact ordinaryCDFExt_derivative z
  have hb : fderiv ℝ F (0,z) (0,1)=φ z := by
    apply hd2.unique
    simp_rw [Function.comp_def,ordinaryCDFExt_zero]
    exact cdf_hasDerivAt z
  refine hd.congr_fderiv ?_
  apply ContinuousLinearMap.ext
  intro v
  change (fderiv ℝ F (0,z)) v=(-φ z*(z^3+z)/4)*v.1+φ z*v.2
  nth_rw 1 [show v=v.1•((1:ℝ),0)+v.2•((0:ℝ),1) by ext <;> simp]
  rw [map_add,map_smul,map_smul,ha,hb]
  simp [smul_eq_mul,mul_comm]


noncomputable def movingArg (α z t : ℝ) :=
  α*z*sqrt ((1+t)/(1+t*z^2))

theorem movingArg_zero (α z : ℝ) : movingArg α z 0=α*z := by simp [movingArg]

theorem movingArg_derivative (α z : ℝ) :
    HasDerivAt (movingArg α z) (α*z*(1-z^2)/2) 0 := by
  have h₁ := (hasDerivAt_id (0:ℝ)).const_add 1
  have h₂ := ((hasDerivAt_id (0:ℝ)).mul_const (z^2)).const_add 1
  have h := h₁.div h₂ (by norm_num)
  have h' := (h.sqrt (by norm_num)).const_mul (α*z)
  convert h' using 1
  · funext t
    simp [movingArg,id_eq]
  · norm_num
    ring

noncomputable def movingCDFExt (α z t : ℝ) :=
  ordinaryCDFExt (t/(1+t)) (movingArg α z t)

theorem movingCDFExt_derivative (α z : ℝ) :
    HasDerivAt (movingCDFExt α z)
      (φ (α*z)*(α*z*(1-(2+α^2)*z^2)/4)) 0 := by
  have harg : HasDerivAt (fun t : ℝ ↦ t/(1+t)) 1 0 := by
    convert ((hasDerivAt_id (0:ℝ)).div ((hasDerivAt_id (0:ℝ)).const_add 1) (by norm_num)) using 1
    · funext t; simp [add_comm]
    · norm_num
  have hp := harg.prodMk (movingArg_derivative α z)
  have hj := ordinaryCDFExt_joint_derivative (α*z)
  have hj' : HasFDerivAt (fun q : ℝ×ℝ ↦ ordinaryCDFExt q.1 q.2)
      ((-φ (α*z)*((α*z)^3+α*z)/4) • ContinuousLinearMap.fst ℝ ℝ ℝ+
        φ (α*z) • ContinuousLinearMap.snd ℝ ℝ ℝ) (0/(1+0),movingArg α z 0) := by
    simpa [movingArg_zero] using hj
  have h := hj'.comp_hasDerivAt 0 hp
  convert h using 1
  · rfl
  · simp [ContinuousLinearMap.add_apply,ContinuousLinearMap.smul_apply,smul_eq_mul]
    ring

noncomputable def shapeScore (α z : ℝ) :=
  (z^4-2*z^2-1)/4+
    (φ (α*z)/Φ (α*z))*(α*z*(1-(2+α^2)*z^2)/4)

noncomputable def shapeChart (m η α t : ℝ) : SkewStudentCDF.Chart :=
  (WithLp.toLp 2 ![m,η,t],α)

theorem shapeChart_density_eq (m η α x t : ℝ) (ht : t∈Icc (0:ℝ) 1) :
    SkewStudentCDF.chartDensity x (shapeChart m η α t)=
      exp (-η)*kernelExt t ((x-m)*exp (-η))*(2*movingCDFExt α ((x-m)*exp (-η)) t) := by
  let q := shapeChart m η α t
  have hq : q.1∈Face.StudentT.domain := ht
  unfold SkewStudentCDF.chartDensity
  have he : SkewStudentCDF.chartArg x q=movingArg α ((x-m)*exp (-η)) t := rfl
  change StudentCommon.density q.1 x*(2*SkewStudentCDF.cdfInv t (SkewStudentCDF.chartArg x q))=_
  rw [he,cdfInv_eq ht.1]
  unfold movingCDFExt StudentCommon.density
  rw [← Face.StudentT.logDensityExt_eq x hq]
  unfold Face.StudentT.logDensityExt kernelExt
  change exp (-η-log (2*π)/2+Binet.tRatioExt t-(1+t)*((x-m)*exp (-η))^2*
    Binet.logQuot (t*((x-m)*exp (-η))^2)/2)*_ = _
  rw [show -η-log (2*π)/2+Binet.tRatioExt t-(1+t)*((x-m)*exp (-η))^2*
    Binet.logQuot (t*((x-m)*exp (-η))^2)/2 =
    -η+ (-(log (2*π)/2)+Binet.tRatioExt t-(1+t)*((x-m)*exp (-η))^2*
      Binet.logQuot (t*((x-m)*exp (-η))^2)/2) by ring,exp_add]

/-- The missing reciprocal-df coordinate of the skew-normal-face score,
including the movement of the skewing CDF argument. -/
theorem chartLog_shape_derivative (m η α x : ℝ) :
    HasDerivWithinAt (fun t ↦ SkewStudentCDF.chartLog x (shapeChart m η α t))
      (shapeScore α ((x-m)*exp (-η))) (Icc (0:ℝ) 1) 0 := by
  let z := (x-m)*exp (-η)
  let f (t : ℝ) := exp (-η)*kernelExt t z*(2*movingCDFExt α z t)
  have hk := kernel_deriv (s:=0) (x:=z) (by norm_num) (by norm_num)
  rw [kernelDeriv_zero] at hk
  have hc := movingCDFExt_derivative α z
  have h := (hk.const_mul (exp (-η))).mul (hc.const_mul 2)
  have hf : HasDerivAt f _ 0 := h
  have hp : 0<f 0 := by
    unfold f movingCDFExt
    rw [kernel_zero,movingArg_zero,show (0:ℝ)/(1+0)=0 by norm_num,ordinaryCDFExt_zero]
    positivity [UnivariateML.SkewLSGaussian.phi_pos z,UnivariateML.SkewLSGaussian.cdf_pos (α*z)]
  have hlog := hf.log hp.ne'
  have hlog' : HasDerivAt (fun t ↦ log (f t)) (shapeScore α z) 0 := by
    convert hlog using 1
    unfold f movingCDFExt shapeScore
    simp only [kernel_zero,movingArg_zero,zero_div,ordinaryCDFExt_zero]
    field_simp [(exp_pos (-η)).ne',(UnivariateML.SkewLSGaussian.phi_pos z).ne',
      (UnivariateML.SkewLSGaussian.cdf_pos (α*z)).ne'] <;> ring
    all_goals field_simp [(UnivariateML.SkewLSGaussian.cdf_pos (z*α)).ne'] <;> ring
  apply hlog'.hasDerivWithinAt.congr
  · intro t ht
    unfold SkewStudentCDF.chartLog
    rw [shapeChart_density_eq m η α x t ht]
  · unfold SkewStudentCDF.chartLog
    rw [shapeChart_density_eq m η α x 0 (by norm_num)]


open Singular.SkewNormal (millsRatio)
open SkewNormalInterior (mills_atTop affine_atTop favorable_mills)

/-- Away from symmetry the quartic shape direction is independent of
the three direct skew-normal nuisance scores and the constant function. -/
theorem standardized_rank {α M S C D k : ℝ} (hα : α≠0)
    (h : ∀ y : ℝ, M*(y-α*millsRatio (α*y))+
      S*(-1+y^2-α*y*millsRatio (α*y))+C*y*millsRatio (α*y)+D*shapeScore α y=k) :
    M=0 ∧ S=0 ∧ C=0 ∧ D=0 := by
  let s : ℝ := if 0≤α then 1 else -1
  have hs2 : s^2=1 := by dsimp [s]; split <;> norm_num
  have hs4 : s^4=1 := by rw [show s^4=(s^2)^2 by ring,hs2]; norm_num
  let m (t : ℝ) := millsRatio (α*s*t)
  have hm : Tendsto m atTop (𝓝 0) := by
    simpa only [m,s,add_zero] using favorable_mills hα 0
  have hp : Tendsto (fun t : ℝ ↦ (t⁻¹,m t)) atTop (𝓝 ((0:ℝ),(0:ℝ))) :=
    tendsto_inv_atTop_zero.prodMk_nhds hm
  let F (q : ℝ×ℝ) := M*(s*q.1^3-α*q.2*q.1^4)+
    S*(-q.1^4+q.1^2-α*s*q.2*q.1^3)+C*s*q.2*q.1^3+
    D*((1-2*q.1^2-q.1^4)/4+q.2*(α*s*(q.1^3-(2+α^2)*q.1))/4)
  have hF : Continuous F := by unfold F; fun_prop
  have hlim : Tendsto (fun t : ℝ ↦ F (t⁻¹,m t)) atTop (𝓝 (D/4)) := by
    simpa [F,Function.comp_def,div_eq_mul_inv] using hF.continuousAt.tendsto.comp hp
  have hz : Tendsto (fun t : ℝ ↦ F (t⁻¹,m t)) atTop (𝓝 0) := by
    apply ((tendsto_inv_atTop_zero.pow 4).const_mul k |>
      (fun hh ↦ show Tendsto (fun t : ℝ ↦ k*t⁻¹^4) atTop (𝓝 0) by simpa using hh)).congr'
    filter_upwards [eventually_gt_atTop (0:ℝ)] with t ht
    have he := h (s*t)
    unfold shapeScore at he
    rw [← show millsRatio (α*(s*t))=φ (α*(s*t))/Φ (α*(s*t)) from rfl] at he
    rw [← mul_assoc α s t] at he
    have he' : M*(s*t-α*m t)+S*(-1+(s*t)^2-α*(s*t)*m t)+C*(s*t)*m t+
      D*(((s*t)^4-2*(s*t)^2-1)/4+m t*(α*(s*t)*(1-(2+α^2)*(s*t)^2)/4))=k := by
      dsimp [m]
      linarith only [he,show α*(s*t)=α*s*t by ring]
    rw [← he']
    dsimp [F]
    simp only [mul_pow,hs4,hs2,one_mul]
    field_simp [ht.ne'] <;> ring
  have hD : D=0 := by linarith [tendsto_nhds_unique hlim hz]
  have he (y : ℝ) : M*(y-α*millsRatio (α*y))+
      S*(-1+y^2-α*y*millsRatio (α*y))+C*y*millsRatio (α*y)=k := by
    simpa [hD] using h y
  let p : SkewNormalInterior.V := WithLp.toLp 2 ![0,1,α]
  let v : SkewNormalInterior.V := WithLp.toLp 2 ![M,S,C]
  have hv : v=0 := by
    apply SkewNormalInterior.gradient_independent (p:=p) (k:=k) (by norm_num [p,Singular.SkewNormal.directDomain]) hα
    intro x
    simpa [SkewNormalInterior.gradient,SkewNormalInterior.scoreCoord,SkewNormalInterior.u,
      SkewNormalInterior.z,p,v,PiLp.inner_apply,Fin.sum_univ_three,Real.inner_apply,mul_comm,
      add_comm,add_left_comm,add_assoc,mul_assoc] using he x
  exact ⟨congrArg (fun v : SkewNormalInterior.V ↦ v 0) hv,
    congrArg (fun v : SkewNormalInterior.V ↦ v 1) hv,
    congrArg (fun v : SkewNormalInterior.V ↦ v 2) hv,hD⟩

end Asymptotics.SkewStudentNormalCDF
