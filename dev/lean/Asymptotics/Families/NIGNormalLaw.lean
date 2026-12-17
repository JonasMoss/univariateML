module

public import Asymptotics.Families.NIGNormalGlobal
public import Asymptotics.Families.NIGNormalFaceLaw
public import Asymptotics.Families.NIGNormalTriangle
public import Asymptotics.Families.NIGNormalMixture
import Mathlib.Tactic

set_option linter.style.header false

/-! # NIG at a Gaussian law

The global fit, likelihood ratios and exact decisions have one joint
limit. The refitted normal statistic has equal weights on one and two
degrees of freedom in the free case and on zero and one in either held
case. The two triangle coordinates require different rates.

## Deviations

The moment errors are reported in standard units. The Gaussian mean
and scale in the standardization specify the fixed truth. A held tilt
and location must be compatible with that truth.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
namespace Asymptotics.NIGNormalFit
open NIGNormalDecision NIGBoundaryNormalInformation

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {m : Mask} (s : IIDSample P (gaussianReal 0 1))

theorem lr_limit (m : Mask) :
    TendstoInDistribution (fun n ω ↦ statistic m (data s n ω)) atTop id
      (fun _ ↦ P) (lrLaw m) := by
  obtain ⟨r⟩ := exists_rule m
  have hj := (r.global s).continuous_comp continuous_snd.fst
  refine ⟨hj.forall_aemeasurable,measurable_id.aemeasurable,?_⟩
  convert hj.tendsto using 1
  simp [(lr_law m).map_eq,Function.comp_def,Rule.report]

theorem Rule.triangle_limit (r : Rule m) :
    TendstoInDistribution (fun n ω ↦ triangle n (r.fit n (data s n ω))) atTop
      (fun z ↦ (NIGNormalDecision.fit m z 2, sqrt (NIGNormalDecision.fit m z 3)))
      (fun _ ↦ P) law := by
  have hj := (r.global s).continuous_comp continuous_fst
  exact NIGNormalFit.triangle_limit m (fun n ω ↦ r.fit n (data s n ω))
    hj
    (fun n ↦ (r.meas n).comp_aemeasurable (measurable_data s n))

theorem Rule.gaussian {M σ : ℝ} (hσ : 0 < σ)
    (x : IIDSample P (gaussianReal M (σ ^ 2).toNNReal)) (r : Rule m) :
    TendstoInDistribution (fun n ω ↦ r.report (fun i : Fin n ↦ (x.obs i ω - M) / σ)) atTop
      (result m) (fun _ ↦ P) law :=
  r.global (sample (gaussian_standardize hσ M) x)

end Asymptotics.NIGNormalFit
