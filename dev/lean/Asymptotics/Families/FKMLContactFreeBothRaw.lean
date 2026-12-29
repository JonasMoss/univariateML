module

public import Asymptotics.Families.FKMLContactFreeBothJoint
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint free contact limits in raw score coordinates, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Endpoint Asymptotics.Edge
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw) {t : ℝ}

theorem both_raw_eq (t : ℝ) (n : ℕ) (w : Ω) :
    normalizedScore s (score 1 t) n w = (normalizedScore s (central 1 t) n w 0,
      normalizedScore s (central 1 t) n w 1) := by
  ext <;> simp [normalizedScore,central,vec,Prod.fst_sum,Prod.snd_sum]

private theorem raw_cont : Continuous (fun z : ℝ × ℝ × V ↦ (z.1,z.2.1,z.2.2 0,z.2.2 1)) := by
  fun_prop

variable [IsProbabilityMeasure P]
local notation "c" => (1/2:ℝ)

theorem critical_both_raw :
    TendstoInDistribution (fun n w ↦ (spacing s c n w,
      reference (rightGaps s 1 c) n w,normalizedScore s (score 1 c) n w)) atTop
      (fun z : ℝ × ℝ × V ↦ (z.1,z.2.1,z.2.2 0,z.2.2 1)) (fun _ ↦ P)
      (contactLaw.prod ((gaussianReal 0 1).prod (multivariateGaussian 0 (info 1 c)))) := by
  simp_rw [both_raw_eq]
  exact (critical_both_joint s).continuous_comp raw_cont

attribute [local instance] poissonLaw_probability

theorem fractional_both_raw (ht : t ∈ Ioo (1/2:ℝ) 1) :
    TendstoInDistribution (fun n w ↦ (spacing s t n w,empiricalRoot s t n w,
      normalizedScore s (score 1 t) n w)) atTop
      (fun z : PoissonSpace × ℝ × V ↦ (z.2.1,poissonRoot (1/t) z.1,z.2.2 0,z.2.2 1))
      (fun _ ↦ P) ((poissonLaw (1/t)).prod
        (contactLaw.prod (multivariateGaussian 0 (info 1 t)))) := by
  simp_rw [both_raw_eq]
  exact (fractional_both_joint s ht).continuous_comp raw_cont

end Asymptotics.FKMLContact
