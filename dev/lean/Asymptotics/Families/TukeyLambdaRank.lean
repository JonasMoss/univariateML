module

public import Asymptotics.Families.TukeyLambdaMoments
import all UnivariateML.Family.AE10TukeyLambda
import Mathlib.Analysis.Calculus.ParametricIntegral

set_option linter.style.header false

/-! # Score rank through the differentiated quantile and its tail growth -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
namespace Asymptotics.TukeyLambdaRegular

open UnivariateML.TLHeldScale (Q)
open StudentSmallDf (weight weighted_kernel_integrable)

theorem cdf_eq {p : V} (hp : p∈domain) (x : ℝ) :
    (∫ y in Iio x,density y p)=probCoord x p := by
  have hu := probCoord_fields hp x
  have he : physical p (probCoord x p)=x := by
    unfold physical
    rw [hu.2]
    field_simp [hp.1.ne']
    ring
  have hpc : p∈compactDomain := ⟨fit_wide (truth_fit hp),hp.2.2.le.trans (by norm_num)⟩
  have hh := quantile_integral hpc hu.1
  rw [he] at hh
  exact hh

theorem cdf_fderiv {p : V} (hp : p∈domain) (x : ℝ) :
    fderiv ℝ (probCoord x) p =
      ∫ y in Iio x,density y p • innerSL ℝ (gradient y p) := by
  obtain ⟨r,hr,hball,C,B,hC,hB,hD,hE,hL⟩ := joint_envelopes hp
  let K := Metric.closedBall p r
  let ν := volume.restrict (Iio x)
  let F' (q : V) (y : ℝ) := density y q • innerSL ℝ (gradient y q)
  let E (y : ℝ) := C*B*(weight (1/8:ℝ) y*(1+y^2)^(-1:ℝ))
  have hEi : Integrable E ν := ((weighted_kernel_integrable (b:=1/8) (a:=1) (by norm_num)).const_mul (C*B)).restrict
  have hm (q : V) (hq : q∈K) : AEStronglyMeasurable (fun y ↦ density y q) ν :=
    (truth_density_continuous (hball hq)).aestronglyMeasurable
  have hm' : AEStronglyMeasurable (F' p) ν :=
    ((truth_density_continuous hp).measurable.smul ((innerSL ℝ).continuous.measurable.comp
      (gradient_measurable hp))).aestronglyMeasurable
  have hbound (y : ℝ) (q : V) (hq : q∈K) : ‖F' q y‖≤E y := by
    unfold F' E
    rw [norm_smul,Real.norm_of_nonneg (truth_density_pos (hball hq) y).le,innerSL_apply_norm]
    calc
      _ ≤ (C*(1+y^2)^(-1:ℝ))*(B*weight (1/8:ℝ) y) :=
        mul_le_mul (hD y q hq) (hE y q hq) (norm_nonneg _) (by positivity)
      _ = _ := by ring
  have h := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (F := fun q y ↦ density y q) (F' := F') (μ := ν) (x₀ := p) (s := K)
    (Metric.closedBall_mem_nhds p hr)
    (Filter.eventually_of_mem (Metric.closedBall_mem_nhds p hr) hm)
    ((density_integrable_integral hp).1.restrict)
    hm' (ae_of_all _ hbound) hEi
    (ae_of_all _ fun y q hq ↦ density_deriv y (hball hq))
  have he : (fun q ↦ ∫ y in Iio x,density y q) =ᶠ[𝓝 p] probCoord x := by
    filter_upwards [domain_open.mem_nhds hp] with q hq
    exact cdf_eq hq x
  exact ((h.congr_of_eventuallyEq he.symm).unique (probCoord_analytic hp x).differentiableAt.hasFDerivAt).symm

theorem quantile_center (l : ℝ) : Q l (1/2)=0 := by
  unfold Q UnivariateML.LocScaleTukeyLambda.quantile
  rw [show (1:ℝ)-1/2=1/2 by ring]
  simp

theorem quantL_center (l : ℝ) : quantL l (1/2)=0 := by
  unfold quantL
  rw [quantile_center,show (1:ℝ)-1/2=1/2 by ring]
  simp

theorem quantile_tail_ratio {l u : ℝ} (hl : l<0) (hu : u∈Ioo (0:ℝ) (1/2)) :
    Q l u<0 ∧ quantL l u/Q l u≤log u-1/l := by
  have hv : 0<1-u := by linarith [hu.2]
  have huv : u<1-u := by linarith [hu.2]
  have hd : 0<u^l-(1-u)^l := sub_pos.mpr
    (rpow_lt_rpow_of_neg hu.1 huv hl)
  have hQ : Q l u=(u^l-(1-u)^l)/l := by simp [Q,hl.ne,UnivariateML.LocScaleTukeyLambda.quantile]
  have hneg : Q l u<0 := by rw [hQ]; exact div_neg_of_pos_of_neg hd hl
  refine ⟨hneg,?_⟩
  have he : quantL l u/Q l u =
      (u^l*log u-(1-u)^l*log (1-u))/(u^l-(1-u)^l)-1/l := by
    rw [quantL,hQ]
    field_simp [hl.ne,hd.ne']
  rw [he]
  have hlog : log u≤log (1-u) := log_le_log hu.1 huv.le
  have hh : (u^l*log u-(1-u)^l*log (1-u))/(u^l-(1-u)^l)≤log u := by
    apply (div_le_iff₀ hd).mpr
    nlinarith only [mul_le_mul_of_nonneg_left hlog (rpow_nonneg hv.le l)]
  linarith

theorem quantile_tangent_rank {p v : V} (hp : p∈domain)
    (h : ∀ u∈Ioo (0:ℝ) 1,v 0+v 1*Q (p 2) u+p 1*v 2*quantL (p 2) u=0) : v=0 := by
  have h0 := h (1/2) (by norm_num)
  rw [quantile_center,quantL_center,mul_zero,mul_zero,add_zero,add_zero] at h0
  have h2 : v 2=0 := by
    by_contra hv
    let c := -v 1/(p 1*v 2)
    let t := min (-1:ℝ) (c+1/p 2-1)
    have ht1 : t≤-1 := min_le_left _ _
    have ht2 : t≤c+1/p 2-1 := min_le_right _ _
    let u := exp t
    have hu : u∈Ioo (0:ℝ) (1/2) := by
      refine ⟨exp_pos _,?_⟩
      have he : exp (-1:ℝ)<1/2 := by
        rw [exp_neg]
        rw [← one_div]
        apply (div_lt_iff₀ (exp_pos _)).mpr
        nlinarith [Real.add_one_lt_exp (show (1:ℝ)≠0 by norm_num)]
      exact (exp_le_exp.mpr ht1).trans_lt he
    have hr := quantile_tail_ratio hp.2.2 hu
    have hh := h u ⟨hu.1,hu.2.trans (by norm_num)⟩
    rw [h0,zero_add] at hh
    have he : quantL (p 2) u/Q (p 2) u=c := by
      dsimp [c]
      field_simp [hp.1.ne',hv,hr.1.ne] 
      nlinarith only [hh]
    rw [he,show log u=t from log_exp t] at hr
    linarith [hr.2]
  have h1 : v 1=0 := by
    have hh := h (1/4) (by norm_num)
    rw [h0,h2,zero_add,mul_zero,zero_mul,add_zero] at hh
    exact (mul_eq_zero.mp hh).resolve_right (quantile_tail_ratio hp.2.2 (by norm_num : (1/4:ℝ)∈Ioo 0 (1/2))).1.ne
  ext i
  fin_cases i <;> assumption

theorem gradient_independent {p v : V} (hp : p∈domain) {k : ℝ}
    (h : ∀ x : ℝ, ⟪gradient x p,v⟫_ℝ=k) : v=0 := by
  letI := probability hp
  have hk : k=0 := by
    have hh := score_projection_mean hp v
    simp_rw [h,integral_const,probReal_univ,one_smul] at hh
    exact hh
  have hd (x : ℝ) : fderiv ℝ (probCoord x) p v=0 := by
    rw [cdf_fderiv hp x]
    have hI : Integrable (fun y ↦ density y p • innerSL ℝ (gradient y p)) (volume.restrict (Iio x)) := by
      obtain ⟨r,hr,hball,C,B,hC,hB,hD,hE,hL⟩ := joint_envelopes hp
      let E (y : ℝ) := C*B*(weight (1/8:ℝ) y*(1+y^2)^(-1:ℝ))
      apply (((weighted_kernel_integrable (b:=1/8) (a:=1) (by norm_num)).const_mul (C*B)).restrict).mono'
      · exact ((truth_density_continuous hp).measurable.smul ((innerSL ℝ).continuous.measurable.comp
          (gradient_measurable hp))).aestronglyMeasurable
      · filter_upwards [] with y
        rw [norm_smul,Real.norm_of_nonneg (truth_density_pos hp y).le,innerSL_apply_norm]
        calc
          _ ≤ (C*(1+y^2)^(-1:ℝ))*(B*weight (1/8:ℝ) y) :=
            mul_le_mul (hD y p (Metric.mem_closedBall_self hr.le)) (hE y p (Metric.mem_closedBall_self hr.le))
              (norm_nonneg _) (by positivity)
          _ = _ := by ring
    rw [ContinuousLinearMap.integral_apply hI]
    have he : ∀ y : ℝ,(density y p • innerSL ℝ (gradient y p)) v=0 := by
      intro y
      rw [ContinuousLinearMap.smul_apply,innerSL_apply_apply,h,hk,smul_zero]
    simp_rw [he,integral_zero]
  apply quantile_tangent_rank hp
  intro u hu
  let x := physical p u
  have he : probCoord x p=u := by
    apply UnivariateML.AE10TukeyLambda.interiorCDF_eq hu
    change Q (p 2) u=(x-p 0)/p 1
    unfold x physical
    rw [add_sub_cancel_left,mul_div_cancel_left₀ _ hp.1.ne']
  have hh := hd x
  rw [probCoord_fderiv hp,he] at hh
  have hj := jac_pos (l:=p 2) hu
  have hzero := (div_eq_zero_iff.mp hh).resolve_right hj.ne'
  dsimp [x,physical] at hzero
  rw [add_sub_cancel_left] at hzero
  field_simp [hp.1.ne'] at hzero
  nlinarith only [hzero]

end Asymptotics.TukeyLambdaRegular
