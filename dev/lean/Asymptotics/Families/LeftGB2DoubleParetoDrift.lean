module
public import Asymptotics.Families.LeftGB2DoubleParetoMoment
public import Asymptotics.Families.LeftSmallBumpDrift
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftGB2DoubleParetoDrift
open GB2DoubleParetoEnvelope GB2DoubleParetoLayerDegenerate LeftGB2DoubleParetoMoment

noncomputable def law (A B : ℝ) : Measure ℝ :=
  volume.withDensity (fun y ↦ ENNReal.ofReal (exp (limitLog A B 0 y)))

theorem probability {A B : ℝ} (hA : 0<A) (hB : 0<B) : IsProbabilityMeasure (law A B) := by
  constructor
  rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,limit_normalized hA hB]

theorem law_integral (A B : ℝ) (f : ℝ→ℝ) :
    (∫ y,f y ∂law A B)=∫ y,exp (limitLog A B 0 y)*f y := by
  have hm : Measurable (fun y ↦ exp (limitLog A B 0 y)) := (continuous_exp.comp (continuous_limit A B 0)).measurable
  rw [law,integral_withDensity_eq_integral_toReal_smul
    hm.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (exp_pos _).le,smul_eq_mul]

noncomputable def bump (A B w y : ℝ) := (A+B)*(w*residual 0 w y)

theorem drift {A B : ℝ} (hA : 0<A) (hB : 0<B) :
    Tendsto (fun w : ℝ ↦ (-log (∫ y,exp (-bump A B w y) ∂law A B)-
      (∫ y,bump A B w y ∂law A B))/w^3) (𝓝[>] 0)
      (𝓝 (-( (A+B)^2*(A*B/(A+B))*(∫ t,kernel t^2))/2)) := by
  letI := probability hA hB
  apply LeftSmallBumpDrift.cubic_drift (bump A B) (ν:=law A B) (C:=A+B) (m:=(A+B)*(A*B/(A+B))*(∫ t,kernel t)) (k:=(A+B)^2*(A*B/(A+B))*(∫ t,kernel t^2)) (add_pos hA hB)
  · intro w _
    exact ((residual_measurable 0 w).const_mul w).const_mul _
  · intro w hw y
    have h := residual_range 0 w y
    unfold bump
    exact ⟨by positivity [h.1],mul_le_mul_of_nonneg_left (by nlinarith only [mul_le_mul_of_nonneg_left h.2 hw.le]) (add_pos hA hB).le⟩
  · have H := (scaled_mean hA hB).const_mul (A+B)
    rw [← mul_assoc] at H
    apply H.congr
    intro w
    rw [law_integral,← mul_div_assoc]
    unfold bump
    congr 1
    rw [← integral_const_mul]
    apply integral_congr_ae
    exact ae_of_all _ fun _ ↦ by ring
  · have H := (scaled_cubic_moment hA hB).const_mul ((A+B)^2)
    rw [← mul_assoc] at H
    apply H.congr
    intro w
    rw [law_integral,← mul_div_assoc]
    unfold bump
    congr 1
    rw [← integral_const_mul]
    apply integral_congr_ae
    exact ae_of_all _ fun _ ↦ by ring

theorem actual_correction {A B w : ℝ} (hA : 0<A) (hB : 0<B) (hw : 0<w) :
    correction (A*w) (B*w) = -log (∫ y,exp (-bump A B w y) ∂law A B) := by
  let c := correction (A*w) (B*w)
  have he (y : ℝ) : GB2LogLaw.logDensity 0 w⁻¹ (A*w) (B*w) y =
      limitLog A B 0 y+c-bump A B w y := by
    rw [GB2LayerCommon.doublePareto_split (inv_pos.mpr hw) (mul_pos hA hw) (mul_pos hB hw),
      show w⁻¹*(A*w)=A by field_simp [hw.ne'],
      show w⁻¹*(B*w)=B by field_simp [hw.ne'],
      show w⁻¹*(y-0)=(y-0)/w by ring]
    unfold c bump GB2DoubleParetoLayerDegenerate.residual
    ring
  have hI := GB2LogLaw.integrable_exp_logDensity 0 (inv_pos.mpr hw) (mul_pos hA hw) (mul_pos hB hw)
  have hN := GB2LogLaw.density_normalized 0 (inv_pos.mpr hw) (mul_pos hA hw) (mul_pos hB hw)
  have hN' : (∫ y,exp (GB2LogLaw.logDensity 0 w⁻¹ (A*w) (B*w) y))=1 := by
    rw [integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun _ ↦ (exp_pos _).le) hI.aestronglyMeasurable, hN]
    simp
  simp_rw [he,exp_sub,exp_add] at hN'
  have he' (y : ℝ) : exp (limitLog A B 0 y)*exp c/exp (bump A B w y) =
      exp c*(exp (limitLog A B 0 y)*exp (-bump A B w y)) := by rw [exp_neg]; ring
  simp_rw [he',integral_const_mul,← law_integral] at hN'
  have hZ : (∫ y,exp (-bump A B w y) ∂law A B)=(exp c)⁻¹ := by
    rw [← one_div]
    apply (eq_div_iff (exp_pos c).ne').mpr
    rw [mul_comm]
    exact hN'
  rw [hZ,log_inv,log_exp,neg_neg]

theorem actual_drift {A B : ℝ} (hA : 0<A) (hB : 0<B) :
    Tendsto (fun w : ℝ ↦ (correction (A*w) (B*w)-
      (∫ y,bump A B w y ∂law A B))/w^3) (𝓝[>] 0)
      (𝓝 (-((A+B)^2*(A*B/(A+B))*(∫ t,kernel t^2))/2)) := by
  apply (drift hA hB).congr'
  filter_upwards [self_mem_nhdsWithin] with w hw
  rw [actual_correction hA hB (show 0<w from hw)]

#print axioms actual_drift
#print axioms drift
end Asymptotics.LeftGB2DoubleParetoDrift
