module

public import Asymptotics.Families.FKMLJointTransfer
public import Asymptotics.Families.FKMLJointInformation
public import Asymptotics.Families.FKMLJointStationary
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global fractional FKML endpoints jointly with the efficient shape influence

Both endpoint estimates are obtained by maximizing over all four parameters.
The central sum is formed from the same sample. The joint probability law
is a product, including when the two endpoint exponents are unequal.

## Deviations
The last two coordinates in the unconditional theorem are linearized shape
fluctuations. Replacing them by fitted shapes requires score expansion.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory Filter Topology Asymptotics.Face
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLJoint

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def report (t r : ℝ) (Q : ℕ → Ω → Chart) :=
  scaledReport t r (fun n w ↦ toChart t r (Q n w))

def JointLimit (t r : ℝ) (P : Measure Ω) [IsProbabilityMeasure P]
    (Q : ℕ → Ω → Chart) (Z : ℕ → Ω → V) : Prop :=
  let := poissonLaw_probability (1 / t)
  let := poissonLaw_probability (1 / r)
  let := (Measure.isProbabilityMeasure_map_iff
    (measurable_poissonRoot (1 / t)).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (poissonLaw (1 / t)))
  let := (Measure.isProbabilityMeasure_map_iff
    (measurable_poissonRoot (1 / r)).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (poissonLaw (1 / r)))
  TendstoInDistribution (fun n w ↦ (report t r Q n w,Z n w)) atTop id (fun _ ↦ P)
    ((((poissonLaw (1 / t)).map (poissonRoot (1 / t))).prod
      ((poissonLaw (1 / r)).map (poissonRoot (1 / r)))).prod
        (multivariateGaussian 0 (info t r)⁻¹))

theorem regular_max (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    {Q : ℕ → Ω → Chart} (h : Maximizes (leftGaps s t r) Q) :
    ∃ S, RegularChart t r S ∧ ∀ᶠ i in highProbability P,
      toChart t r (Q i.1 i.2) ∈ S ∧
      IsMaxOn (likelihood s t r i.1 i.2) S (toChart t r (Q i.1 i.2)) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have hc := consistent_of_maximizes ht hr _ h
  have hlim : Tendsto (fun i ↦ toChart t r (Q i.1 i.2)) (highProbability P)
      (𝓝 (truth t r)) := by
    rw [← toChart_true ht0 hr0]
    exact (continuousAt_toChart ht0 hr0).tendsto.comp (highProbability_tendsto hc)
  obtain ⟨R,hR,hreg⟩ := regular_neighborhood ht hr
  obtain ⟨a,ha,hsub⟩ := Metric.mem_nhds_iff.mp
    (inter_mem (localSet_mem ht hr) (Metric.ball_mem_nhds _ hR))
  refine ⟨_,hreg _ Metric.isOpen_ball (Metric.mem_ball_self ha)
    (hsub.trans inter_subset_right),?_⟩
  filter_upwards [h,hlim.eventually (Metric.ball_mem_nhds _ ha)] with i hi hq
  exact ⟨hq,(isMaxOn_toChart s ht0 hr0 (hsub hq).1 hi.2).of_subset
    (hsub.trans inter_subset_left)⟩

theorem global_influence (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    {Q : ℕ → Ω → Chart} (hm : ∀ n, AEMeasurable (Q n) P)
    (h : Maximizes (leftGaps s t r) Q) :
    JointLimit t r P Q (normalizedScore s (influence t r)) := by
  obtain ⟨S,hS,hmax⟩ := regular_max s ht hr h
  obtain ⟨hl,hu⟩ := mle_localFits s ht hr hS (fun n w ↦ toChart t r (Q n w)) hmax
  have hy (n : ℕ) : AEMeasurable (report t r Q n) P := by
    have hq := (measurable_toChart t r).comp_aemeasurable (hm n)
    exact (aemeasurable_const.mul hq.fst.fst).prodMk (aemeasurable_const.mul hq.fst.snd)
  have hg : Measurable (influence t r) :=
    (Matrix.toEuclideanCLM (𝕜 := ℝ) (info t r)⁻¹).continuous.measurable.comp
      (measurable_central t r)
  exact fitted_joint s ht hr _ hy hl hu hg (influence_memLp ht hr) (influence_clt s ht hr)

end Asymptotics.FKMLJoint
