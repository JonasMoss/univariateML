module
public import Asymptotics.Threshold.Uniform

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.Rate2UniformHard
open Threshold

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The exact hard competitor in reported mean and SD coordinates.
This is a candidate law, not the law conditional on model selection. -/
theorem hard_candidate_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (uniformLaw a b)) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (sub_pos.mpr hab))
    TendstoInDistribution (fun (n : ℕ) ω ↦
      ((n:ℝ)*((sampleMin s n ω+sampleMax s n ω)/2-(a+b)/2),
       (n:ℝ)*((sampleMax s n ω-sampleMin s n ω)/sqrt 12-(b-a)/sqrt 12)))
      atTop (fun z : ℝ×ℝ ↦ ((z.1-z.2)/2,-(z.1+z.2)/sqrt 12)) (fun _ ↦ P)
      ((expMeasure (1/(b-a))).prod (expMeasure (1/(b-a)))) := by
  let _ := isProbabilityMeasure_expMeasure (one_div_pos.mpr (sub_pos.mpr hab))
  let f : ℝ×ℝ→ℝ×ℝ := fun z ↦ ((z.1-z.2)/2,-(z.1+z.2)/sqrt 12)
  have hf : Continuous f := by unfold f; fun_prop
  have h := (uniform_joint_limit hab s).continuous_comp hf
  refine h.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  dsimp [f]
  apply Prod.ext
  · ring
  · ring

#print axioms hard_candidate_limit
end Asymptotics.Rate2UniformHard
