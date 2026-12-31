module

public import Asymptotics.Families.FKMLMultiPhysical
import Asymptotics.Families.FKMLMultiSum
import Asymptotics.Families.FKMLMultiPath
import Asymptotics.Families.FKMLMultiLeft
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Mixed FKML global MLE laws for four triples and the full fit

## Deviations
Issue #114. Holds are fixed at truth. The fast shape is strictly between
one half and one. The slow shape may equal minus one, in which case the
Gaussian optimizer respects its one-sided constraint. The endpoint is
reported in outward units of the true scale divided by the fast shape.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Endpoint
namespace Asymptotics.FKMLMixed

attribute [local instance] poissonLaw_probability

/-- The four single-coordinate holds and the model without holds.
Shape names are relative to the fractional endpoint. -/
inductive MultiMask where
  | holdLocation
  | holdScale
  | holdFast
  | holdSlow
  | allFree

def MultiMask.free : MultiMask → Free
  | .holdLocation => ⟨false, true, true, true⟩
  | .holdScale => ⟨true, false, true, true⟩
  | .holdFast => ⟨true, true, false, true⟩
  | .holdSlow => ⟨true, true, true, false⟩
  | .allFree => ⟨true, true, true, true⟩

theorem MultiMask.valid (m : MultiMask) :
    m.free.loc = false → m.free.scale = true ∧ m.free.fast = true := by
  cases m <;> simp [MultiMask.free]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {q : Chart} {Q : ℕ → Ω → Chart}

omit [IsProbabilityMeasure P] in
private theorem multi_control (s : IIDSample P unitLaw) (k : Bool) (hq : q ∈ domain)
    (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    MultiBound k s q := by
  apply multi_bound k s hq ht hr
  intro c hc
  have ht' := show q.2.1 ∈ Ico (1/2:ℝ) 1 from ⟨ht.1.le, ht.2⟩
  exact multi_left k hq ht' hr c hc (multi_path k hq ht' hr c hc)

/-- For any measurable sequence of eventual global maximizers, the
fractional endpoint converges at rate n^t independently of the projected
Gaussian block. The central entries are log scale, fast shape and slow
shape at rate √n. With location held, the log scale tangent is the fast
shape error divided by t. The physical errors, including the actual
scale error with location held, are recovered in `mixed_physical_limit`. -/
theorem mixed_global_limit (s : IIDSample P unitLaw) (d : Bool) (m : MultiMask)
    (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P) (hfit : MultiFit s hq d m.free Q) :
    TendstoInDistribution (fun n w ↦
      (scaledShift d q Q n w, multiError d (!m.free.loc) q Q n w)) atTop
      (fun z : PoissonSpace × V ↦ (poissonRoot (1 / (orient d q).2.1) z.1,
        optimizer ht hr m.free z.2)) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (multivariateGaussian 0 (info (orient d q).2.1 (orient d q).2.2))) :=
  multi_limit s d m.free hq ht hr m.valid hm hfit
    (multi_control (fromSide s d) _ (orient_domain d hq) ht hr)

/-- A measurable fit attaining the global maximum almost surely at every
size from three onward, with strong consistency and the joint limit. -/
theorem exists_mixed_global_limit (s : IIDSample P unitLaw) (d : Bool) (m : MultiMask)
    (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ M : EstimatorSequence Ω Chart, (∀ᵐ w ∂P,
      (∀ n ≥ 3, M.estimate n w ∈ domain ∩ multiRegion d m.free q ∧
        IsMaxOn (extendedTotal (observed s hq) logE n w)
          (domain ∩ multiRegion d m.free q) (M.estimate n w)) ∧
      Tendsto (fun n ↦ M.estimate n w) atTop (𝓝 q)) ∧
    TendstoInDistribution (fun n w ↦
      (scaledShift d q M.estimate n w, multiError d (!m.free.loc) q M.estimate n w)) atTop
      (fun z : PoissonSpace × V ↦ (poissonRoot (1 / (orient d q).2.1) z.1,
        optimizer ht hr m.free z.2)) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (multivariateGaussian 0 (info (orient d q).2.1 (orient d q).2.2))) :=
  exists_multi_limit s d m.free hq ht hr m.valid
    (multi_control (fromSide s d) _ (orient_domain d hq) ht hr)

/-- Joint endpoint and physical coefficient laws. Both location and scale
errors are in units of true scale. The location coordinate is reflected
when the right end is fractional. -/
theorem mixed_physical_limit (s : IIDSample P unitLaw) (d : Bool) (m : MultiMask)
    (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P) (hfit : MultiFit s hq d m.free Q) :
    TendstoInDistribution (physicalErrors d q Q) atTop
      (fun z : PoissonSpace × V ↦ physicalTangent (orient d q).2.1
        (poissonRoot (1 / (orient d q).2.1) z.1) (optimizer ht hr m.free z.2)) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (multivariateGaussian 0 (info (orient d q).2.1 (orient d q).2.2))) :=
  multi_physical_of_limit s d m.free hq ht hr hm hfit
    (mixed_global_limit s d m hq ht hr hm hfit)

end Asymptotics.FKMLMixed
