module
public import Asymptotics.Families.HalfTNormalInformation
import all Asymptotics.Families.HalfTNormalInformation
import all Asymptotics.Threshold.JumpReduction

set_option linter.style.header false
public section
open Real MeasureTheory ProbabilityTheory Filter Topology
open scoped ENNReal NNReal
namespace Asymptotics.Supp3HalfTEfficient
open Asymptotics.Threshold HalfTNormalInformation

noncomputable def efficientScore (x : ℝ) := shapeScore x-scaleScore x

theorem efficient_moments [IsProbabilityMeasure Q] :
    (∫ x, efficientScore x ∂Q)=0 ∧
    (∫ x, scaleScore x*efficientScore x ∂Q)=0 ∧
    (∫ x, (efficientScore x)^2 ∂Q)=3/2 := by
  obtain ⟨ms,mt,ss,st,tt⟩ := score_products
  have hs : MemLp scaleScore 2 Q := (memLp_two_iff_integrable_sq
    (show Measurable scaleScore by unfold scaleScore; fun_prop).aestronglyMeasurable).2
    (Integrable.of_integral_ne_zero (by rw [ss]; norm_num))
  have ht : MemLp shapeScore 2 Q := (memLp_two_iff_integrable_sq
    (show Measurable shapeScore by unfold shapeScore; fun_prop).aestronglyMeasurable).2
    (Integrable.of_integral_ne_zero (by rw [tt]; norm_num))
  have hss : Integrable (fun x ↦ (scaleScore x)^2) Q :=
    Integrable.of_integral_ne_zero (by rw [ss]; norm_num)
  have hst : Integrable (fun x ↦ scaleScore x*shapeScore x) Q :=
    Integrable.of_integral_ne_zero (by rw [st]; norm_num)
  have htt : Integrable (fun x ↦ (shapeScore x)^2) Q :=
    Integrable.of_integral_ne_zero (by rw [tt]; norm_num)
  refine ⟨?_,?_,?_⟩
  · unfold efficientScore
    rw [integral_sub (ht.integrable (by norm_num)) (hs.integrable (by norm_num)),mt,ms,sub_zero]
  · rw [show (fun x ↦ scaleScore x*efficientScore x)=
        fun x ↦ scaleScore x*shapeScore x-(scaleScore x)^2 by funext x; unfold efficientScore; ring,
      integral_sub hst hss,st,ss,sub_self]
  · rw [show (fun x ↦ (efficientScore x)^2)=
        fun x ↦ (shapeScore x)^2-2*(scaleScore x*shapeScore x)+(scaleScore x)^2 by
          funext x; unfold efficientScore; ring]
    have hI := integral_add (htt.sub (hst.const_mul 2)) hss
    simp only [Pi.sub_apply] at hI
    rw [hI,integral_sub htt (hst.const_mul 2),integral_const_mul,tt,st,ss]
    norm_num

theorem normal_efficient_score_joint {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] (s : IIDSample P Q) :
    let := isProbabilityMeasure_expMeasure (show 0<sqrt (2/Real.pi) by positivity)
    TendstoInDistribution (fun (n:ℕ) ω ↦ ((n:ℝ)*sampleMin s n ω,
      normalizedScore s efficientScore n ω)) atTop id (fun _ ↦ P)
      ((expMeasure (sqrt (2/Real.pi))).prod (gaussianReal 0 ((3/2:ℝ).toNNReal))) := by
  let : IsProbabilityMeasure Q := (s.law 0).isProbabilityMeasure_iff.mp inferInstance
  let : IsProbabilityMeasure (jumpLaw 0 (hnormDensity 0 1)) := inferInstanceAs (IsProbabilityMeasure Q)
  obtain ⟨hm,_,hprod⟩ := efficient_moments
  have hmeas : Measurable efficientScore := by unfold efficientScore shapeScore scaleScore; fun_prop
  have h2 : MemLp efficientScore 2 Q := (memLp_two_iff_integrable_sq hmeas.aestronglyMeasurable).2
    (Integrable.of_integral_ne_zero (by rw [hprod]; norm_num))
  have hv : Var[efficientScore;Q]=3/2 := by
    rw [variance_eq_sub h2,hm]
    simp only [Pi.pow_apply,zero_pow (by decide : (2:ℕ)≠0),sub_zero]
    exact hprod
  let X : ℕ→Ω→ℝ := fun i ω ↦ efficientScore (s.obs i ω)
  have hmean : (∫ ω,X 0 ω ∂P)=0 := ((s.law 0).integral_comp h2.aestronglyMeasurable).trans hm
  have hvar : Var[X 0;P]=3/2 := by
    change Var[efficientScore ∘ s.obs 0;P]=_
    rw [←variance_map hmeas.aemeasurable (s.law 0).aemeasurable,(s.law 0).map_eq,hv]
  have hG : HasLaw (id : ℝ→ℝ) (gaussianReal 0 Var[X 0;P].toNNReal)
      (gaussianReal 0 ((3/2:ℝ).toNNReal)) := ⟨measurable_id.aemeasurable,by simp [hvar]⟩
  have hc := tendstoInDistribution_inv_sqrt_mul_sum_sub hG ((s.law 0).memLp_comp h2)
    (s.independent.comp (fun _ ↦ efficientScore) (fun _ ↦ hmeas))
    (fun i ↦ (s.identDistrib i 0).comp hmeas)
  change TendstoInDistribution (fun (n : ℕ) ω ↦ (sqrt n)⁻¹*(∑ i∈Finset.range n,X i ω-
    (n:ℝ)*(∫ ω,X 0 ω ∂P))) atTop id (fun _ ↦ P) _ at hc
  rw [hmean] at hc
  have hCLT : TendstoInDistribution (normalizedScore s efficientScore) atTop id (fun _ ↦ P)
      (gaussianReal 0 ((3/2:ℝ).toNNReal)) := by
    refine hc.congr (fun n ↦ ae_of_all P fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
    simp [normalizedScore,X,smul_eq_mul]
  have hsl : Tendsto (fun t : ℝ ↦ cdf Q (0+t)/t) (𝓝[>] 0) (𝓝 (sqrt (2/Real.pi))) := by
    have h := jump_density_slope (θ:=0) (d:=hnormDensity 0 1)
      (by unfold hnormDensity; fun_prop) (by intro x; unfold hnormDensity; positivity)
    simpa [Q,hnormDensity] using h
  simpa only [sub_zero] using jump_score_joint s (show 0<sqrt (2/Real.pi) by positivity)
    hsl efficientScore hmeas h2 hm hCLT

#print axioms efficient_moments
#print axioms normal_efficient_score_joint
end Asymptotics.Supp3HalfTEfficient
