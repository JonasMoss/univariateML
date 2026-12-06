module
public import Asymptotics.Families.LeftPGWThresholdSeparation
public import Asymptotics.ExpFamily.DataTransform
public import TauCeti.Probability.Distributions.Exponential.Basic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftPGWThresholdHazard
open LeftPGWThresholdTruth PowerLayerExperiment LeftPGWThresholdSeparation
variable {a : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def hazard (a d : ℝ) := (exp (a*d)-1)/a

theorem hazard_cont (a : ℝ) : Continuous (hazard a) := by unfold hazard; fun_prop
theorem hazard_mono (ha : 0<a) : StrictMono (hazard a) := by
  intro x y h
  unfold hazard
  exact (div_lt_div_iff_of_pos_right ha).mpr (sub_lt_sub_right (exp_lt_exp.mpr (mul_lt_mul_of_pos_left h ha)) _)

theorem hazard_ge_dist (ha : 0<a) {x y : ℝ} (hx : 0≤x) (hxy : x≤y) :
    y-x≤hazard a y-hazard a x := by
  have H := mul_le_mul_of_nonneg_left (add_one_le_exp (a*(y-x))) (exp_pos (a*x)).le
  rw [mul_comm (exp (a*x)) (exp (a*(y-x))),← exp_add,show a*(y-x)+a*x=a*y by ring] at H
  have hE := mul_le_mul_of_nonneg_right (one_le_exp_iff.mpr (mul_nonneg ha.le hx)) (mul_nonneg ha.le (sub_nonneg.mpr hxy))
  unfold hazard
  rw [← sub_div]
  apply (le_div_iff₀ ha).mpr
  nlinarith only [H,hE]

theorem density_tail_at (ha : 0<a) (t : ℝ) :
    (∫ d in Ioi t,conditionalDensity a d)=exp (1-exp (a*t)) := by
  let F (d : ℝ) := 1-exp (1-exp (a*d))
  have hd (d : ℝ) : HasDerivAt F (conditionalDensity a d) d := by
    unfold F conditionalDensity
    have h := ((((hasDerivAt_id d).const_mul a).exp.const_sub 1).exp.const_sub 1)
    convert h using 1
    · rfl
    · simp only [id_eq]
      rw [show a*d+1-exp (a*d)=a*d+(1-exp (a*d)) by ring,exp_add]
      ring
  have ht : Tendsto F atTop (𝓝 1) := by
    have he := tendsto_exp_atTop.comp (tendsto_id.const_mul_atTop ha)
    have hh : Tendsto (fun d : ℝ ↦ 1-exp (a*d)) atTop atBot :=
      tendsto_atBot_add_const_left atTop 1 (tendsto_neg_atTop_atBot.comp he)
    simpa [F,Function.comp_def] using (tendsto_exp_atBot.comp hh).const_sub 1
  have H := integral_Ioi_of_hasDerivAt_of_nonneg (a:=t) (hd t).continuousAt.continuousWithinAt
    (fun x _ ↦ hd x) (fun x _ ↦ (conditionalDensity_bound ha _).1.le) ht
  simpa [F] using H

theorem tail_real (ha : 0<a) {t : ℝ} (ht : 0≤t) :
    (conditionalLaw a).real (Ioi t)=exp (1-exp (a*t)) := by
  rw [← integral_indicator_one measurableSet_Ioi,integral_density ha]
  rw [show (fun d ↦ exp (truthLog a d)*(Ioi t).indicator (1:ℝ→ℝ) d)=
    (Ioi t).indicator (conditionalDensity a) by
    funext d
    by_cases hd : d∈Ioi t <;> simp [indicator_of_mem,indicator_of_notMem,hd,exp_truthLog ha]]
  rw [integral_indicator measurableSet_Ioi,Measure.restrict_restrict measurableSet_Ioi,
    inter_eq_left.mpr (show Ioi t⊆Ici (0:ℝ) from fun d hd ↦ ht.trans hd.le),density_tail_at ha]

theorem hazard_law (ha : 0<a) : (conditionalLaw a).map (hazard a)=expMeasure a := by
  let _ := conditionalLaw_probability ha
  let _ := isProbabilityMeasure_expMeasure ha
  have hm := (hazard_cont a).measurable
  let _ := (Measure.isProbabilityMeasure_map_iff (μ:=conditionalLaw a) hm.aemeasurable).2 inferInstance
  apply Measure.eq_of_cdf
  ext x
  rw [cdf_eq_real,map_measureReal_apply hm measurableSet_Iic,cdf_expMeasure_eq ha]
  by_cases hx : 0≤x
  · let t := log (1+a*x)/a
    have ht : 0≤t := div_nonneg (log_nonneg (by linarith [mul_nonneg ha.le hx])) ha.le
    have hT : hazard a t=x := by
      unfold hazard t
      rw [show a*(log (1+a*x)/a)=log (1+a*x) by field_simp [ha.ne'],exp_log (by positivity)]
      field_simp [ha.ne']
      ring
    have hpre : hazard a ⁻¹' Iic x=Iic t := by
      ext y
      rw [← hT]
      exact (hazard_mono ha).le_iff_le
    rw [hpre,← compl_Ioi,measureReal_compl measurableSet_Ioi,probReal_univ,tail_real ha ht,ite_eq_left hx]
    unfold t
    rw [show a*(log (1+a*x)/a)=log (1+a*x) by field_simp [ha.ne'],exp_log (by positivity)]
    congr 2
    ring
  · rw [ite_eq_right hx]
    have hpre : hazard a ⁻¹' Iic x⊆{d | ¬0≤d} := by
      intro d hd h
      have H := (hazard_mono ha).monotone h
      have h0 : hazard a 0=0 := by simp [hazard]
      rw [h0] at H
      change hazard a d≤x at hd
      linarith
    rw [measureReal_def]
    have hnull := ae_iff.mp (support_ae a)
    have H := le_antisymm ((measure_mono hpre).trans hnull.le) bot_le
    rw [H,ENNReal.toReal_zero]

noncomputable def hazardSample (ha : 0<a) (s : IIDSample P (conditionalLaw a)) :
    IIDSample P (expMeasure a) where
  obs i := hazard a ∘ s.obs i
  independent := s.independent.comp (fun _ ↦ hazard a) (fun _ ↦ (hazard_cont a).measurable)
  law i := (show HasLaw (hazard a) (expMeasure a) (conditionalLaw a) from ⟨(hazard_cont a).measurable.aemeasurable,hazard_law ha⟩).comp (s.law i)

theorem hazardSample_obs (ha : 0<a) (s : IIDSample P (conditionalLaw a)) (i : ℕ) (w : Ω) :
    (hazardSample ha s).obs i w=hazard a (s.obs i w) := rfl

#print axioms hazard_law
end Asymptotics.LeftPGWThresholdHazard
