module

public import Asymptotics.Families.GB2CubicHalfLine

set_option linter.style.header false

/-! # Joint convergence on the coupled GB2 windows

The marginal law of each restriction is determined by the limit
of the actual likelihoods. This identifies the first factor of the
product with the Gaussian score. The same coupling therefore works
for every compact profiled search satisfying the local radius bound.

## Deviations

The mark is the normalized score at truth. Profile gains are relative
to the best sharp fit over the same nuisance search.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift SgedSubunit
noncomputable section

def normal (A B : ℝ) : Measure Triple :=
  multivariateGaussian 0 (fixedInformation (sharpModel A B))

instance (A B : ℝ) : IsProbabilityMeasure (normal A B) := by unfold normal; infer_instance

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {A B : ℝ} {H : Measure Field} [IsProbabilityMeasure H]

theorem section_joint {hA : 0 < A} {hB : 0 < B} {s : IIDSample P (law A B)}
    (hw : Windows hA hB s H) (j : ℕ) {K : ℕ → Search} (hK : LocalSearch K A B (cap j)) :
    TendstoInDistribution
      (fun n ω ↦ (refit s (cap_pos j) K n ω, normalizedScore s (score A B) n ω))
      atTop (Prod.map (sectionPath j) id) (fun _ ↦ P) (H.prod (normal A B)) := by
  obtain ⟨Q,_,h⟩ := joint_limit hA hB (cap_pos j) s
  have hF : Measurable (fun g : Paths ↦ g + driftPath A B (cap j)) :=
    measurable_id.add measurable_const
  have hl := HuberHalfLine.section_joint j (hw j) (Q := Q) (N := normal A B)
    ⟨h.forall_aemeasurable,(hF.prodMap measurable_id).aemeasurable,by
      convert h.tendsto using 2
      apply congrArg nhds
      apply Subtype.ext
      simp only [← Measure.map_prod_map _ _ hF measurable_id,Measure.map_id]
      rfl⟩
  refine limit_of_sub_tendstoInMeasure hl (fun n ↦
    (profiled_meas s (cap_pos j) (K n) n).prodMk
      (measurable_snd.comp_aemeasurable (h.forall_aemeasurable n))) ?_
  apply tendstoInMeasure_iff_dist.mpr
  intro ε hε
  simpa only [dist_zero_right, Prod.norm_def, Prod.fst_sub, Prod.snd_sub,
    sub_self, norm_zero, max_eq_left (norm_nonneg _)] using
    tendstoInMeasure_iff_dist.mp (refit_error hA hB (cap_pos j) s hK) ε hε

end
end Asymptotics.GB2Cubic
end
