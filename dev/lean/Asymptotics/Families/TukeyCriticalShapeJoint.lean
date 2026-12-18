module
public import Asymptotics.Families.TukeyFixedEndpointShape
public import Asymptotics.Families.TukeyFractionalLocation
import all Asymptotics.Families.TukeyFixedEndpointShape
import all Asymptotics.Families.TukeyFractionalLocation
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian
import all Asymptotics.Endpoint.TriangCharacteristic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular
open Endpoint

local notation "ν" => law (subuniformParam (1/2))
local notation "g" => physicalFixedEndpointShapeScore (1/2) (by norm_num)

theorem criticalShape_cross_integrable :
    Integrable (fun x : ℝ ↦ |x⁻¹| *|g x|) ν := by
  let U := Threshold.uniformLaw 0 1
  let q := subuniformQuantileLevel (1/2) (by norm_num)
  have hU : U=volume.restrict (Ioo (0:ℝ) 1) := by simp [U,Threshold.uniformLaw]
  have hq : HasLaw q U ν :=
    ⟨(subuniformQuantileLevel_measurable (by norm_num : (0:ℝ)<1/2)).aemeasurable,
      subuniformQuantileLevel_law (by norm_num) (by norm_num)⟩
  let B (u : ℝ) := u^(-(3/4:ℝ))+(1-u)^(-(3/4:ℝ))
  have hB : Integrable B U := by
    have h := intervalIntegral.intervalIntegrable_rpow' (a:=0) (b:=1) (r:= -(3/4:ℝ)) (by norm_num)
    have h' : IntervalIntegrable (fun u : ℝ ↦ (1-u)^(-(3/4:ℝ))) volume 0 1 := by
      simpa using h.symm.comp_sub_left 1
    rw [hU,←IntegrableOn,←integrableOn_Ioc_iff_integrableOn_Ioo,
      ←intervalIntegrable_iff_integrableOn_Ioc_of_le (by norm_num : (0:ℝ)≤1)]
    exact h.add h'
  obtain ⟨C,hC,hbound⟩ := fixedEndpointShapeScore_bound (by norm_num : (0:ℝ)<1/2) (by norm_num)
  have hb := (hq.integrable_comp (hB.const_mul (9*C))).congr
    (ae_of_all _ fun x ↦ by rfl)
  apply hb.mono (by have h := physicalFixedEndpointShapeScore_measurable (by norm_num : (0:ℝ)<1/2); fun_prop)
  filter_upwards [subuniform_support (by norm_num : (0:ℝ)<1/2) (by norm_num)] with x hx
  let u := q x
  have hu : u∈Ioo (0:ℝ) 1 := (subuniform_quantile_inverse (by norm_num : (0:ℝ)<1/2) hx).1
  have hphys : physical (subuniformParam (1/2)) u=x := (subuniform_quantile_inverse (by norm_num : (0:ℝ)<1/2) hx).2
  have hv : 0<1-u := sub_pos.mpr hu.2
  have hxge : u^(1/2:ℝ)≤x := by
    rw [subuniform_physical_formula (by norm_num : (0:ℝ)<1/2)] at hphys
    have ht : (1-u)^(1/2:ℝ)≤1 := by
      simpa using rpow_le_rpow hv.le (by linarith [hu.1] : 1-u≤1) (by norm_num : (0:ℝ)≤1/2)
    linarith
  have hxinv : x⁻¹≤u^(-(1/2:ℝ)) := by
    rw [rpow_neg hu.1.le]
    exact (inv_le_inv₀ hx.1 (rpow_pos_of_pos hu.1 _)).mpr hxge
  have hlog (t : ℝ) (ht : t∈Ioc (0:ℝ) 1) : |log t|≤4*t^(-(1/4:ℝ)) := by
    rw [abs_of_nonpos (log_nonpos ht.1.le ht.2)]
    have h := log_le_sub_one_of_pos (rpow_pos_of_pos ht.1 (-(1/4:ℝ)))
    rw [log_rpow ht.1] at h
    linarith
  have hu' : u∈Ioc (0:ℝ) 1 := ⟨hu.1,hu.2.le⟩
  have hv' : 1-u∈Ioc (0:ℝ) 1 := ⟨hv,by linarith [hu.1]⟩
  have hbase : u^(-(1/2:ℝ))≤u^(-(3/4:ℝ)) :=
    rpow_le_rpow_of_exponent_ge hu.1 hu.2.le (by norm_num)
  have hmix : u^(-(1/2:ℝ))*(1-u)^(-(1/4:ℝ))≤B u := by
    by_cases h : u≤1-u
    · calc
        _ ≤ u^(-(1/2:ℝ))*u^(-(1/4:ℝ)) :=
          mul_le_mul_of_nonneg_left (rpow_le_rpow_of_nonpos hu.1 h (by norm_num)) (rpow_nonneg hu.1.le _)
        _ = u^(-(3/4:ℝ)) := by rw [←rpow_add hu.1]; congr 1 <;> norm_num
        _ ≤ _ := le_add_of_nonneg_right (rpow_nonneg hv.le _)
    · calc
        _ ≤ (1-u)^(-(1/2:ℝ))*(1-u)^(-(1/4:ℝ)) :=
          mul_le_mul_of_nonneg_right (rpow_le_rpow_of_nonpos hv (le_of_not_ge h) (by norm_num)) (rpow_nonneg hv.le _)
        _ = (1-u)^(-(3/4:ℝ)) := by rw [←rpow_add hv]; congr 1 <;> norm_num
        _ ≤ _ := le_add_of_nonneg_left (rpow_nonneg hu.1.le _)
  have hself : u^(-(1/2:ℝ))*u^(-(1/4:ℝ))=u^(-(3/4:ℝ)) := by
    rw [←rpow_add hu.1]; congr 1 <;> norm_num
  have hg : |g x|≤C*(1+|log u|+|log (1-u)|) := hbound u hu
  have hG : 0≤9*C*B u := mul_nonneg (by positivity) (add_nonneg (rpow_nonneg hu.1.le _) (rpow_nonneg hv.le _))
  change ‖|x⁻¹| *|g x|‖≤‖9*C*B u‖
  rw [Real.norm_of_nonneg (mul_nonneg (abs_nonneg _) (abs_nonneg _)),Real.norm_of_nonneg hG,
    abs_of_pos (inv_pos.mpr hx.1)]
  calc
    _ ≤ u^(-(1/2:ℝ))*(C*(1+|log u|+|log (1-u)|)) :=
      mul_le_mul hxinv hg (abs_nonneg _) (rpow_nonneg hu.1.le _)
    _ ≤ u^(-(1/2:ℝ))*(C*(1+4*u^(-(1/4:ℝ))+4*(1-u)^(-(1/4:ℝ)))) :=
      mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left (by linarith [hlog u hu',hlog (1-u) hv']) hC.le)
        (rpow_nonneg hu.1.le _)
    _ = C*(u^(-(1/2:ℝ))+4*u^(-(3/4:ℝ))+4*(u^(-(1/2:ℝ))*(1-u)^(-(1/4:ℝ)))) := by
      rw [←hself]; ring
    _ ≤ _ := by
      apply (mul_le_mul_of_nonneg_left (show u^(-(1/2:ℝ))+4*u^(-(3/4:ℝ))+
        4*(u^(-(1/2:ℝ))*(1-u)^(-(1/4:ℝ)))≤9*B u by
          unfold B at hmix ⊢
          linarith [hbase,hmix,rpow_nonneg hv.le (-(3/4:ℝ))]) hC.le).trans_eq
      ring

theorem physicalFixedEndpointShapeScore_reflect {l : ℝ} (hl : 0<l) (h1 : l<1) {x : ℝ} (hx : x∈Ioo 0 2) :
    physicalFixedEndpointShapeScore l hl (2-x)=physicalFixedEndpointShapeScore l hl x := by
  let q := subuniformQuantileLevel l hl x
  let q' := subuniformQuantileLevel l hl (2-x)
  have hx' : 2-x∈Ioo (0:ℝ) 2 := ⟨by linarith [hx.2],by linarith [hx.1]⟩
  have hu : q∈Ioo (0:ℝ) 1 := (subuniform_quantile_inverse hl hx).1
  have hu' : q'∈Ioo (0:ℝ) 1 := (subuniform_quantile_inverse hl hx').1
  have he : physical (subuniformParam l) q=x := (subuniform_quantile_inverse hl hx).2
  have he' : physical (subuniformParam l) q'=2-x := (subuniform_quantile_inverse hl hx').2
  have hq : q'=1-q := by
    apply physical_inj (p:=subuniformParam l) hl hu' (show 1-q∈Ioo 0 1 from ⟨sub_pos.mpr hu.2,by linarith [hu.1]⟩)
    rw [he',subuniform_physical_formula hl,show 1-(1-q)=q by ring]
    rw [subuniform_physical_formula hl] at he
    linarith
  unfold physicalFixedEndpointShapeScore
  change fixedEndpointShapeScore l q'=fixedEndpointShapeScore l q
  rw [hq,fixedEndpointShapeScore_reflect]

theorem criticalShape_right_cross_integrable :
    Integrable (fun x : ℝ ↦ |(2-x)⁻¹| *|g x|) ν := by
  have hr : (ν).map (fun x : ℝ ↦ 2-x)=ν := subuniform_reflect_law (l:=1/2) (by norm_num) (by norm_num)
  have hi : Integrable (fun x : ℝ ↦ |x⁻¹| *|g x|) ((ν).map (fun x : ℝ ↦ 2-x)) := hr.symm ▸ criticalShape_cross_integrable
  have hm := (physicalFixedEndpointShapeScore_measurable (by norm_num : (0:ℝ)<1/2))
  have H := (integrable_map_measure (by fun_prop) (by fun_prop : Measurable (fun x : ℝ ↦ 2-x)).aemeasurable).mp hi
  apply H.congr
  filter_upwards [subuniform_support (by norm_num : (0:ℝ)<1/2) (by norm_num)] with x hx
  change |(2-x)⁻¹| * |g (2-x)|=_
  rw [physicalFixedEndpointShapeScore_reflect (by norm_num) (by norm_num) hx]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Three-coordinate joint score CLT at the critical shape. The two
edge scores are independent of each other and of the regular
fixed-endpoint shape score in the limit. -/
theorem subuniform_critical_shape_joint
    (s : IIDSample P ν) :
    TendstoInDistribution (fun n ω ↦
      (Edge.score ν 2 (criticalRate n) n (fun i ↦ s.obs i ω) 0,
       Edge.score ν 2 (criticalRate n) n (fun i ↦ 2-s.obs i ω) 0,
       normalizedScore s g n ω))
      atTop id (fun _ ↦ P) ((gaussianReal 0 1).prod
        ((gaussianReal 0 1).prod (gaussianReal 0 Var[g;ν].toNNReal))) := by
  let μ := law (subuniformParam (1/2))
  let R := subuniformReflectedSample (by norm_num : (0:ℝ)<1/2) (by norm_num) s
  let := boundedCap_probability (by norm_num : (1/2:ℝ)<1) (subuniformParam_cap (by norm_num) (by norm_num))
  have he := subuniform_edge_law (by norm_num : (0:ℝ)<1/2) (by norm_num)
  have he' : Edge.EdgeLaw μ 1 2 ∧ Edge.EdgeDensity μ 1 2 (fun d ↦ density d (subuniformParam (1/2))) := by
    norm_num at he
    exact he
  let M := ∫ x,x⁻¹ ∂μ
  let f (x : ℝ) := x⁻¹-M
  let fR (x : ℝ) := (2-x)⁻¹-M
  let h := physicalFixedEndpointShapeScore (1/2) (by norm_num)
  let u n := (criticalRate n)⁻¹
  let w (n : ℕ) := (Real.sqrt n)⁻¹
  have hfi : Integrable (fun x : ℝ ↦ x⁻¹) μ := by
    simpa only [pow_one] using Edge.inverse_moment_integrable he'.1 he'.2 1 (by norm_num)
  have hgi : Integrable (fun x : ℝ ↦ (2-x)⁻¹) μ := by
    have hr : μ.map (fun x : ℝ ↦ 2-x)=μ := subuniform_reflect_law (l:=1/2) (by norm_num) (by norm_num)
    have hh : Integrable (fun x : ℝ ↦ x⁻¹) (μ.map (fun x : ℝ ↦ 2-x)) := hr.symm ▸ hfi
    exact (integrable_map_measure (by fun_prop) (by fun_prop : Measurable (fun x : ℝ ↦ 2-x)).aemeasurable).mp hh
  have hcross : Integrable (fun x : ℝ ↦ x⁻¹*(2-x)⁻¹) μ := by
    apply ((hfi.add hgi).div_const 2).congr
    filter_upwards [subuniform_support (by norm_num : (0:ℝ)<1/2) (by norm_num)] with x hx
    change (x⁻¹+(2-x)⁻¹)/2=x⁻¹*(2-x)⁻¹
    field_simp [hx.1.ne',(show 0<2-x by linarith [hx.2]).ne']
    ring
  have hf : Measurable f := by unfold f; fun_prop
  have hg : Measurable fR := by unfold fR; fun_prop
  have hfi' : Integrable f μ := hfi.sub (integrable_const _)
  have hgi' : Integrable fR μ := hgi.sub (integrable_const _)
  have hfg : Integrable (fun x ↦ |f x| * |fR x|) μ := by
    have hi : Integrable (fun x ↦ f x*fR x) μ := by
      apply (((hcross.sub (hfi.const_mul M)).sub (hgi.const_mul M)).add (integrable_const (M*M))).congr
      exact ae_of_all _ fun x ↦ by dsimp [f,fR]; ring
    simpa only [abs_mul] using hi.abs
  have hrate : Tendsto (fun n : ℕ ↦ (n:ℝ)*(|u n| * |u n|)) atTop (𝓝 0) := by
    have hh := (tendsto_log_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop
    apply (show Tendsto (fun n : ℕ ↦ (log n)⁻¹) atTop (𝓝 0) from hh).congr'
    filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
    have hn' : (1:ℝ)<n := by exact_mod_cast hn
    have hln := log_pos hn'
    have hn0 : 0<(n:ℝ) := by positivity
    unfold u criticalRate
    rw [abs_of_nonneg (by positivity),←mul_inv,←pow_two,sq_sqrt (mul_nonneg hn0.le hln.le)]
    field_simp [hn0.ne',hln.ne']
  have hrow (s' : IIDSample P μ) n ω :
      Triang.rowSum s' f u n ω=Edge.score μ 2 (criticalRate n) n (fun i ↦ s'.obs i ω) 0 := by
    unfold Triang.rowSum Edge.score f u M
    simp only [show (2:ℝ)-1=1 by norm_num,one_mul,add_zero,mul_inv,Finset.sum_sub_distrib,
      Finset.sum_const,Finset.card_range,nsmul_eq_mul,←Finset.mul_sum]
    ring
  have hF : TendstoInDistribution (Triang.rowSum s f u) atTop id (fun _ ↦ P) (gaussianReal 0 1) := by
    have H := Edge.Gaussian.critical_truth_clt he'.1 he'.2 s
    rw [show (1:ℝ).toNNReal=(1:NNReal) by norm_num] at H
    exact H.congr (fun n ↦ ae_of_all _ fun ω ↦ (hrow s n ω).symm) (ae_of_all _ fun _ ↦ rfl)
  have hG : TendstoInDistribution (Triang.rowSum s fR u) atTop id (fun _ ↦ P) (gaussianReal 0 1) := by
    have H := Edge.Gaussian.critical_truth_clt he'.1 he'.2 R
    rw [show (1:ℝ).toNNReal=(1:NNReal) by norm_num] at H
    exact H.congr (fun n ↦ ae_of_all _ fun ω ↦ (hrow R n ω).symm) (ae_of_all _ fun _ ↦ rfl)

  obtain ⟨hh2,hhmean⟩ := physicalFixedEndpointShapeScore_moments (by norm_num : (0:ℝ)<1/2) (by norm_num)
  have hh := physicalFixedEndpointShapeScore_measurable (by norm_num : (0:ℝ)<1/2)
  have hhi : Integrable h μ := hh2.integrable (by norm_num)
  have hfh : Integrable (fun x ↦ |f x| * |h x|) μ := by
    apply (criticalShape_cross_integrable.add (hhi.abs.const_mul |M|)).mono (by fun_prop)
    filter_upwards [] with x
    rw [Real.norm_of_nonneg (mul_nonneg (abs_nonneg _) (abs_nonneg _))]
    apply (mul_le_mul_of_nonneg_right (abs_sub _ _) (abs_nonneg _)).trans
    change (|x⁻¹|+|M|)*|h x|≤‖|x⁻¹| *|h x|+|M| *|h x|‖
    rw [Real.norm_of_nonneg (add_nonneg (mul_nonneg (abs_nonneg _) (abs_nonneg _)) (mul_nonneg (abs_nonneg _) (abs_nonneg _)))]
    ring_nf
    rfl
  have hgh : Integrable (fun x ↦ |fR x| * |h x|) μ := by
    apply (criticalShape_right_cross_integrable.add (hhi.abs.const_mul |M|)).mono (by fun_prop)
    filter_upwards [] with x
    rw [Real.norm_of_nonneg (mul_nonneg (abs_nonneg _) (abs_nonneg _))]
    apply (mul_le_mul_of_nonneg_right (abs_sub _ _) (abs_nonneg _)).trans
    change (|(2-x)⁻¹|+|M|)*|h x|≤‖|(2-x)⁻¹| *|h x|+|M| *|h x|‖
    rw [Real.norm_of_nonneg (add_nonneg (mul_nonneg (abs_nonneg _) (abs_nonneg _)) (mul_nonneg (abs_nonneg _) (abs_nonneg _)))]
    ring_nf
    rfl
  have hrate2 : Tendsto (fun n : ℕ ↦ (n:ℝ)*(|u n| *|w n|)) atTop (𝓝 0) := by
    have hlog := Real.tendsto_sqrt_atTop.comp (tendsto_log_atTop.comp tendsto_natCast_atTop_atTop)
    have ht := hlog.inv_tendsto_atTop
    apply (show Tendsto (fun n : ℕ ↦ (Real.sqrt (log n))⁻¹) atTop (𝓝 0) from ht).congr'
    filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
    have hn' : (1:ℝ)<n := by exact_mod_cast hn
    have hln := log_pos hn'
    have hn0 : 0<(n:ℝ) := by positivity
    unfold u w criticalRate
    rw [abs_of_nonneg (by positivity),abs_of_nonneg (by positivity),Real.sqrt_mul hn0.le,←mul_inv]
    rw [show Real.sqrt n*Real.sqrt (log n)*Real.sqrt n=(Real.sqrt n)^2*Real.sqrt (log n) by ring,
      sq_sqrt hn0.le,mul_inv,←mul_assoc,mul_inv_cancel₀ hn0.ne',one_mul]
  have hH : TendstoInDistribution (Triang.rowSum s h w) atTop id (fun _ ↦ P)
      (gaussianReal 0 Var[h;μ].toNNReal) := by
    apply (physicalFixedEndpointShapeScore_clt (by norm_num : (0:ℝ)<1/2) (by norm_num) s).congr
      (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
    unfold Triang.rowSum normalizedScore w h
    simp [smul_eq_mul]
  have H := Triang.joint_rowSum_of_cross s hf hg hh hfi' hgi' hhi hfg hfh hgh
    u u w hrate hrate2 hrate2 hF hG hH
  apply H.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  change (Triang.rowSum s f u n ω,Triang.rowSum s fR u n ω,Triang.rowSum s h w n ω)=_
  rw [hrow s n ω,show Triang.rowSum s fR u n ω=Triang.rowSum R f u n ω from rfl,hrow R n ω]
  apply Prod.ext
  · rfl
  · apply Prod.ext
    · rfl
    · unfold Triang.rowSum normalizedScore w h
      simp only [smul_eq_mul]

end Asymptotics.TukeyLambdaRegular
end
