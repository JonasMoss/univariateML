module

public import Asymptotics.Families.FKMLCriticalMulti
import Asymptotics.Families.FKMLMultiPath
import Asymptotics.Families.FKMLMultiSum
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global FKML limits with one critical endpoint and free location

## Deviations
Issue #142. Both orientations and all eight choices of the remaining
coordinates are included. Holds are at truth and the opposite shape
can be minus one. No preliminary rates or likelihood bounds are assumed.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLMixed
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLCritical

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {q : Chart} {Q : ℕ → Ω → Chart}

/-- Outward endpoint error at the critical rate, jointly with the root-n
log scale, critical shape and opposite shape errors, in that order. -/
theorem global_limit (s : IIDSample P unitLaw) (d : Bool) (f : Free) (hq : q ∈ domain)
    (ht : (orient d q).2.1 = 1/2)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1/2))
    (hl : f.loc = true) (hm : ∀ n, AEMeasurable (Q n) P)
    (hfit : MultiFit s hq d f Q) :
    TendstoInDistribution (fun n w ↦ (displacement d q Q n w, multiError d (!f.loc) q Q n w))
      atTop (fun z : ℝ × V ↦ (z.1, project hr f z.2)) (fun _ ↦ P)
      ((gaussianReal 0 1).prod (multivariateGaussian 0 (info (1/2) (orient d q).2.2))) := by
  have ht' : (orient d q).2.1 ∈ Ico (1/2:ℝ) 1 := by rw [ht]; constructor <;> norm_num
  apply joint_of_bound s d f hq ht hr hl hm hfit
  apply multi_bound_closed false _ (orient_domain d hq) ht' hr (.inl rfl)
  intro c hc
  exact multi_left false (orient_domain d hq) ht' hr c hc
    (multi_path false (orient_domain d hq) ht' hr c hc)

/-- A measurable strongly consistent global selection for each free subset. -/
theorem exists_global_limit (s : IIDSample P unitLaw) (d : Bool) (f : Free) (hq : q ∈ domain)
    (ht : (orient d q).2.1 = 1/2)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1/2)) (hl : f.loc = true) :
    ∃ M : EstimatorSequence Ω Chart, (∀ᵐ w ∂P,
      (∀ n ≥ 3, M.estimate n w ∈ domain ∩ multiRegion d f q ∧
        IsMaxOn (extendedTotal (FKMLRegular.observed s hq) logE n w)
          (domain ∩ multiRegion d f q) (M.estimate n w)) ∧
      Tendsto (fun n ↦ M.estimate n w) atTop (𝓝 q)) ∧
    TendstoInDistribution (fun n w ↦
        (displacement d q M.estimate n w, multiError d (!f.loc) q M.estimate n w)) atTop
      (fun z : ℝ × V ↦ (z.1, project hr f z.2)) (fun _ ↦ P)
      ((gaussianReal 0 1).prod (multivariateGaussian 0 (info (1/2) (orient d q).2.2))) := by
  obtain ⟨M,hM⟩ := Strong.selection hq (FKMLRegular.observed s hq)
    (multiRegion_closed d f q) (multiRegion_self d f q)
  refine ⟨M, hM, global_limit s d f hq ht hr hl
    (fun n ↦ (M.measurable_estimate n).aemeasurable) ?_⟩
  filter_upwards [hM] with w hw
  filter_upwards [eventually_ge_atTop 3] with n hn using hw.1 n hn

end Asymptotics.FKMLCritical
