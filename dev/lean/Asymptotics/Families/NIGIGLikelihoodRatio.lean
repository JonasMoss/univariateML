module

public import Asymptotics.Families.NIGIGRule
public import Asymptotics.Families.NIGIGRestrictedGain
public import Asymptotics.Families.NIGIGRestrictedLaw
import Mathlib.Tactic

set_option linter.style.header false

/-! # Testing the positive-rate inverse Gaussian face of NIG

Both optimizations use raw observations. The null compares both
orientations and all thresholds, shapes and strictly positive rates.
The alternative uses all four ordinary NIG coefficients. We report
the ratio jointly with the exact finite decision and fitted chart.

## Deviations

The truth lies on the positive-rate IG face. This is a pointwise law.
The likelihoods use suprema and need no finite attainment assumption.
The raw suprema are totalized on unbounded samples.
-/

@[expose] public section
open Filter Topology Real MeasureTheory ProbabilityTheory
namespace Asymptotics.NIGIGSelect
open NIGContinuationIGLaw NIGContinuationIGScoreMoments NIGIGExpansion
open NIGIGOrientation (sample)

noncomputable def statistic {n : ℕ} (y : Fin n → ℝ) : ℝ :=
  2 * (NIGIGApprox.supLog y - NIGIGRestricted.supLog y)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} {h t ε μ : ℝ}
  (he : ε = 1 ∨ ε = -1) (hh : 0 < h) (ht : 0 < t)
  (hl : HasLaw (fun x : ℝ ↦ ε * (x - μ)) (law h t) ν) (s : IIDSample P ν)

noncomputable def nullGain (x : IIDSample P (law h t)) (n : ℕ) (ω : Ω) :=
  NIGIGRestricted.supLog (data x n ω) - base x n ω

include he hh ht hl

theorem Rule.joint_lr (m : Rule) :
    NIGIGRestricted.Limit (sample hl s) (fun n ω ↦ Finite (data s n ω))
      (fun n ω ↦ m.error ε μ h t n (data s n ω)) (nullGain (sample hl s)) := by
  refine NIGIGRestricted.joint hh ht (Rule.global he hh ht hl s m) _
    ?_ (NIGIGRestricted.small hh ht (sample hl s))
  intro n
  refine ((NIGIGRestricted.measurable_supLog n).comp_aemeasurable
    (data_measurable (sample hl s) n)).sub ?_
  exact Finset.aemeasurable_fun_sum _ fun i _ ↦
    ((NIGDistinctEscape.igDensity_continuous hh ht.le).measurable.log.comp_aemeasurable
      ((sample hl s).law i).aemeasurable)

theorem lr_limit :
    TendstoInDistribution (fun n ω ↦ statistic (data s n ω)) atTop id
      (fun _ ↦ P) FaceHessianCommon.chiBarLaw := by
  obtain ⟨m⟩ := exists_rule
  have hu := NIGIGRestricted.gain_limit hh ht (Rule.joint_lr he hh ht hl s m)
  apply hu.congr _ (ae_of_all _ fun _ ↦ rfl)
  intro n
  apply ae_of_all
  intro ω
  have h1 := NIGIGOrientation.sup_eq he μ (data s n ω)
  have h2 := NIGIGRestricted.sup_eq he μ (data s n ω)
  change NIGIGApprox.supLog (data (sample hl s) n ω) = _ at h1
  change NIGIGRestricted.supLog (data (sample hl s) n ω) = _ at h2
  simp only [statistic,NIGIGApprox.gain,nullGain,h2,sub_sub_sub_cancel_right]
  exact congrArg (fun r ↦ 2 * (r - NIGIGRestricted.supLog (data s n ω))) h1

theorem Rule.physical_limit (m : Rule) :
    PhysicalLimit (sample hl s) (fun n ω ↦ Finite (data s n ω))
      (fun n ω ↦ m.error ε μ h t n (data s n ω)) ε :=
  (Rule.global he hh ht hl s m).coefficients hh ht ε

end Asymptotics.NIGIGSelect
