module

public import Asymptotics.Families.TukeyLambdaDifferential
import all UnivariateML.Family.AE10TukeyLambda
import all UnivariateML.Family.AE4TukeyLambda
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic

set_option linter.style.header false

public section

open Real Set Filter Topology MeasureTheory
namespace Asymptotics.TukeyUniformShapeScore

open UnivariateML.AE10TukeyLambda

/-- Shape score with physical endpoints fixed while lambda varies.
At lambda=1 the inverse-quantile derivative drops out of the Jacobian. -/
noncomputable def shapeScore (u : ℝ) : ℝ :=
  -1-(log u+log (1-u))/2

theorem jacobian_score {U : ℝ→ℝ} {d : ℝ} (hU : HasDerivAt U d 1)
    (hu : U 1 ∈ Ioo (0:ℝ) 1) :
    HasDerivAt (fun l : ℝ ↦ -log (l*(U l^(l-1)+(1-U l)^(l-1))))
      (shapeScore (U 1)) 1 := by
  have he : HasDerivAt (fun l : ℝ ↦ l-1) 1 1 := (hasDerivAt_id 1).sub_const 1
  have hA := hU.rpow he hu.1
  have hB := (((hasDerivAt_const (1:ℝ) (1:ℝ)).sub hU).rpow he (sub_pos.mpr hu.2))
  have h := ((hasDerivAt_id (1:ℝ)).mul (hA.add hB))
  have hpos : (1:ℝ)*(U 1^((1:ℝ)-1)+(1-U 1)^((1:ℝ)-1))≠0 := by norm_num
  convert (h.log hpos).neg using 1
  · funext l
    rfl
  · simp [shapeScore]
    ring

theorem inverse_quantile_analytic {u : ℝ} (hu : u∈Ioo (0:ℝ) 1) :
    AnalyticAt ℝ (fun l : ℝ ↦ interiorCDF (l,(2*u-1)/l)) 1 := by
  have h := analytic_CDF (l:=(1:ℝ)) hu
  have he : UnivariateML.AE4TukeyLambda.quantileExtended 1 u=2*u-1 := by
    simp [UnivariateML.AE4TukeyLambda.quantileExtended,
      UnivariateML.LocScaleTukeyLambda.quantile]
    ring
  rw [he] at h
  have hpath : AnalyticAt ℝ (fun l : ℝ ↦ (l,(2*u-1)/l)) 1 := by
    exact analyticAt_id.prod (analyticAt_const.div analyticAt_id (by norm_num))
  have h' : AnalyticAt ℝ interiorCDF (1,(2*u-1)/1) := by simpa using h
  exact h'.comp (f:=fun l : ℝ ↦ (l,(2*u-1)/l)) (x:=(1:ℝ)) hpath

theorem inverse_quantile_value {u : ℝ} (hu : u∈Ioo (0:ℝ) 1) :
    interiorCDF (1,(2*u-1)/1)=u := by
  apply interiorCDF_eq hu
  simp [UnivariateML.AE4TukeyLambda.quantileExtended,UnivariateML.LocScaleTukeyLambda.quantile]
  ring

/-- Fixed-endpoint log density derivative on the uniform interior.
The chart here uses the inverse quantile for a fixed observation,
not a derivative along a moving observation. -/
theorem fixed_endpoint_score {u : ℝ} (hu : u∈Ioo (0:ℝ) 1) :
    HasDerivAt (fun l : ℝ ↦
      -log (l*(interiorCDF (l,(2*u-1)/l)^(l-1)+
        (1-interiorCDF (l,(2*u-1)/l))^(l-1)))) (shapeScore u) 1 := by
  have h := (inverse_quantile_analytic hu).differentiableAt.hasDerivAt
  have hu' : (fun l : ℝ ↦ interiorCDF (l,(2*u-1)/l)) 1∈Ioo (0:ℝ) 1 := by
    change interiorCDF (1,(2*u-1)/1)∈Ioo 0 1
    rw [inverse_quantile_value hu]
    exact hu
  have hh := jacobian_score h hu'
  simpa only [inverse_quantile_value hu] using hh

theorem score_integrable : IntervalIntegrable shapeScore volume 0 1 := by
  unfold shapeScore
  have h1 := intervalIntegral.intervalIntegrable_log' (a:=0) (b:=1)
  have h2 : IntervalIntegrable (fun u : ℝ ↦ log (1-u)) volume 0 1 := by
    simpa using (intervalIntegral.intervalIntegrable_log' (a:=1) (b:=0)).comp_sub_left 1
  exact (intervalIntegrable_const.sub ((h1.add h2).div_const 2))

theorem score_centered : (∫ u in (0:ℝ)..1, shapeScore u)=0 := by
  have h1 := intervalIntegral.intervalIntegrable_log' (a:=0) (b:=1)
  have h2 : IntervalIntegrable (fun u : ℝ ↦ log (1-u)) volume 0 1 := by
    simpa using (intervalIntegral.intervalIntegrable_log' (a:=1) (b:=0)).comp_sub_left 1
  have ha : (∫ u in (0:ℝ)..1, log u) = -1 := by rw [integral_log]; norm_num
  have hb : (∫ u in (0:ℝ)..1,log (1-u)) = -1 := by
    rw [intervalIntegral.integral_comp_sub_left]
    simpa using ha
  unfold shapeScore
  rw [intervalIntegral.integral_sub intervalIntegrable_const ((h1.add h2).div_const 2),
    intervalIntegral.integral_div,intervalIntegral.integral_add h1 h2,ha,hb]
  norm_num

theorem fixed_endpoint_score_nonconstant :
    shapeScore (1/2) ≠ shapeScore (1/4) := by
  unfold shapeScore
  have h1 : log (1/2:ℝ)+log (1-(1/2:ℝ))=log (1/4:ℝ) := by
    rw [← log_mul (by norm_num) (by norm_num)]
    norm_num
  have h2 : log (1/4:ℝ)+log (1-(1/4:ℝ))=log (3/16:ℝ) := by
    rw [← log_mul (by norm_num) (by norm_num)]
    norm_num
  rw [h1,h2]
  have h := log_lt_log (by norm_num : (0:ℝ)<3/16) (by norm_num : (3/16:ℝ)<1/4)
  linarith

theorem log_square_bound {x : ℝ} (hx : 0<x) (hx1 : x≤1) :
    (log x)^2≤16*x^(-(1/2:ℝ)) := by
  have h := log_le_sub_one_of_pos (rpow_pos_of_pos hx (-(1/4:ℝ)))
  rw [log_rpow hx] at h
  have hl : 0≤ -log x := neg_nonneg.mpr (log_nonpos hx.le hx1)
  have h' : -log x≤4*x^(-(1/4:ℝ)) := by linarith
  have h2 := pow_le_pow_left₀ hl h' 2
  rw [neg_sq,mul_pow,← rpow_mul_natCast hx.le] at h2
  norm_num at h2 ⊢
  exact h2

theorem log_square_integrable : IntervalIntegrable (fun x : ℝ ↦ (log x)^2) volume 0 1 := by
  have h := intervalIntegral.intervalIntegrable_rpow' (a:=0) (b:=1) (r:= -(1/2:ℝ)) (by norm_num)
  rw [intervalIntegrable_iff_integrableOn_Ioc_of_le (by norm_num : (0:ℝ)≤1)] at h ⊢
  apply (h.const_mul 16).mono'
  · exact (measurable_log.pow_const _).aestronglyMeasurable
  · filter_upwards [ae_restrict_mem measurableSet_Ioc] with x hx
    rw [Real.norm_of_nonneg (sq_nonneg _)]
    exact log_square_bound hx.1 hx.2

theorem score_square_integrable : IntervalIntegrable (fun u ↦ (shapeScore u)^2) volume 0 1 := by
  have h := log_square_integrable
  have h' : IntervalIntegrable (fun u : ℝ ↦ (log (1-u))^2) volume 0 1 := by
    simpa using h.symm.comp_sub_left 1
  have hb := (((intervalIntegrable_const : IntervalIntegrable (fun _ : ℝ ↦ (1:ℝ)) volume 0 1).add h).add h').const_mul 3
  rw [intervalIntegrable_iff_integrableOn_Ioc_of_le (by norm_num : (0:ℝ)≤1)] at hb ⊢
  apply hb.mono'
  · unfold shapeScore
    exact (show Measurable (fun u : ℝ ↦ (-1-(log u+log (1-u))/2)^2) by fun_prop).aestronglyMeasurable
  · filter_upwards [] with x
    rw [Real.norm_of_nonneg (sq_nonneg _)]
    unfold shapeScore
    change (-1-(log x+log (1-x))/2)^2≤3*(1+(log x)^2+(log (1-x))^2)
    nlinarith [sq_nonneg (log x-log (1-x)),sq_nonneg (log x-1),sq_nonneg (log (1-x)-1)]

theorem score_information_pos : 0<(∫ u in (0:ℝ)..1,(shapeScore u)^2) := by
  rw [intervalIntegral.integral_of_le (by norm_num : (0:ℝ)≤1)]
  apply (integral_pos_iff_support_of_nonneg (fun u ↦ sq_nonneg (shapeScore u))
    score_square_integrable.1).mpr
  have hx : ∃ x∈Ioo (0:ℝ) 1, shapeScore x≠0 := by
    by_cases h : shapeScore (1/2)=0
    · refine ⟨1/4,by constructor <;> norm_num,?_⟩
      intro he
      exact fixed_endpoint_score_nonconstant (h.trans he.symm)
    · exact ⟨1/2,by constructor <;> norm_num,h⟩
  obtain ⟨x,hx,hscore⟩ := hx
  have hc : ContinuousAt shapeScore x := by
    unfold shapeScore
    fun_prop (disch := first | exact hx.1.ne' | exact (sub_pos.mpr hx.2).ne')
  have H := hc.eventually_ne hscore
  have H' := (Ioo_mem_nhds hx.1 hx.2 : Ioo (0:ℝ) 1∈𝓝 x)
  obtain ⟨δ,hδ,hsub⟩ := Metric.mem_nhds_iff.mp (inter_mem H H')
  have hB : Metric.ball x δ⊆Function.support (fun u ↦ (shapeScore u)^2) := by
    intro y hy
    exact pow_ne_zero _ ((hsub hy).1)
  have hI : Metric.ball x δ⊆Ioc (0:ℝ) 1 := fun y hy ↦ ⟨(hsub hy).2.1,(hsub hy).2.2.le⟩
  have hm : 0<volume.restrict (Ioc (0:ℝ) 1) (Metric.ball x δ) := by
    rw [Measure.restrict_apply measurableSet_ball,Set.inter_eq_left.mpr hI]
    exact Metric.measure_ball_pos volume x hδ
  exact hm.trans_le (measure_mono hB)

theorem reported_fixed_endpoint_score {u h m : ℝ} (hu : u∈Ioo (0:ℝ) 1) (hh : 0<h) :
    HasDerivAt (fun l : ℝ ↦ interiorLogDensity l m (h*l) (m+h*(2*u-1)))
      (shapeScore u) 1 := by
  -- The added constant is -log(h), and the derivative of the first
  -- term itself is unchanged.
  have hD := (fixed_endpoint_score hu).const_add (-log h)
  apply hD.congr_of_eventuallyEq
  have hU : ContinuousAt (fun l : ℝ ↦ interiorCDF (l,(2*u-1)/l)) 1 :=
    (inverse_quantile_analytic hu).continuousAt
  have hnear : ∀ᶠ l : ℝ in 𝓝 1, interiorCDF (l,(2*u-1)/l)∈Ioo (0:ℝ) 1 := by
    apply hU (Ioo_mem_nhds ?_ ?_)
    · change 0 < interiorCDF (1,(2*u-1)/1)
      rw [inverse_quantile_value hu]; exact hu.1
    · change interiorCDF (1,(2*u-1)/1)<1
      rw [inverse_quantile_value hu]; exact hu.2
  filter_upwards [hnear,Ioi_mem_nhds (show (0:ℝ)<1 by norm_num)] with l hU hl
  have hl' : 0<l := hl
  have hA : 0 < interiorCDF (l,(2*u-1)/l)^(l-1)+
        (1-interiorCDF (l,(2*u-1)/l))^(l-1) :=
    add_pos (rpow_pos_of_pos hU.1 _) (rpow_pos_of_pos (sub_pos.mpr hU.2) _)
  unfold interiorLogDensity
  rw [show (m+h*(2*u-1)-m)/(h*l)=(2*u-1)/l by field_simp [hh.ne',hl'.ne']; ring]
  rw [log_mul hh.ne' hl'.ne',log_mul hl'.ne' hA.ne']
  ring

end Asymptotics.TukeyUniformShapeScore
end
