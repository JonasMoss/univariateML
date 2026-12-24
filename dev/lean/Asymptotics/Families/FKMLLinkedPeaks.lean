module

public import Asymptotics.Families.FKMLLinkedTriple
public import Asymptotics.Families.FKMLLinkedResidual
public import Asymptotics.Families.FKMLLinkedFinite
import all Asymptotics.Families.FKMLLinkedLimit
import all Asymptotics.Edge.Poisson
public import Asymptotics.Families.FKMLLinkedLimit
public import Asymptotics.Families.FKMLJointLR
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint maxima for the two separate and the linked FKML objectives

Reuse the same observations on all three domains. The exponential of
the tilted criterion factors, even when one ratio vanishes off support.

## Deviations
The tilt must converge to zero in probability.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Edge
open Asymptotics.Endpoint
namespace Asymptotics.FKMLLinked

variable {t c : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {Q : ℕ → Ω → Chart}

attribute [local instance] poissonLaw_probability

theorem peaks (s : IIDSample P unitLaw) (ht : t ∈ Frac)
    (hm : ∀ n, AEMeasurable (Q n) P) (hc : c ≠ 0) (h : condition s t c Q)
    (hd : TendstoInMeasure P (tilt s t c Q) atTop (fun _ ↦ 0)) :
    TendstoInDistribution
      (fun n w ↦ (((roots s ht ht n w).1,
          objective t t (leftGaps s t t) n w (roots s ht ht n w).1),
        ((roots s ht ht n w).2, objective t t (rightGaps s t t) n w (roots s ht ht n w).2),
        ((report t t Q n w).2, tilted (objective t t (leftGaps s t t) n w)
          (objective t t (rightGaps s t t) n w) c (tilt s t c Q n w) (report t t Q n w).2),
        normalizedScore s (influence t t) n w))
      atTop (fun z : Experiment ↦ (peak (1 / t) z.1,peak (1 / t) z.2.1,
        (PoissonPair.root (1/t) (1/t) c (z.1,z.2.1),gain (1/t) c (z.1,z.2.1)),z.2.2))
      (fun _ ↦ P) (experimentLaw t t) := by
  have h₁ : QuasiMeasurePreserving (fun z : Experiment ↦ z.1) (experimentLaw t t)
      (poissonLaw (1 / t)) := Measure.quasiMeasurePreserving_fst
  have h₂ : QuasiMeasurePreserving (fun z : Experiment ↦ z.2.1) (experimentLaw t t)
      (poissonLaw (1 / t)) :=
    Measure.quasiMeasurePreserving_fst.comp Measure.quasiMeasurePreserving_snd
  have h₃ : QuasiMeasurePreserving (fun z : Experiment ↦ (z.1,z.2.1))
      (experimentLaw t t) (law (1/t)) :=
    (measurePreserving_fst.comp (measurePreserving_prodAssoc (poissonLaw (1/t))
      (poissonLaw (1/t)) (multivariateGaussian 0 (info t t)⁻¹)).symm).quasiMeasurePreserving
  refine RandomDomain.triple_law
    (b'' := fun z : Experiment ↦ PoissonPair.root (1/t) (1/t) c (z.1,z.2.1))
    (S'' := fun z : Experiment ↦ PoissonPair.domain (1/t) (1/t) c z.1 z.2.1)
    (F'' := fun z : Experiment ↦ PoissonPair.logLik (1/t) (1/t) c z.1 z.2.1)
    (b := fun z : Experiment ↦ poissonRoot (1 / t) z.1)
    (b' := fun z : Experiment ↦ poissonRoot (1 / t) z.2.1)
    (S := fun z : Experiment ↦ limitRegion t z.1)
    (S' := fun z : Experiment ↦ limitRegion t z.2.1)
    (F := fun z : Experiment ↦ poissonLogLimit (1 / t) z.1)
    (F' := fun z : Experiment ↦ poissonLogLimit (1 / t) z.2.1)
    (finite s ht hm hd) (root_measurable ht ht _) ?_ (root_success ht ht _)
      ?_ (root_measurable ht ht _) ?_ (root_success ht ht _) ?_
      (tilt_peak_measurable s t c hm) ?_ (tilt_success s ht h) ?_
  · exact (FKMLFractional.peak_measurable (exponent ht).1 (exponent ht).2)
      |>.comp_quasiMeasurePreserving h₁
  · filter_upwards [h₁.ae (TwoEndpoint.fractional (exponent ht).1 (exponent ht).2)] with z hz
    exact ⟨hz.isOpen,hz.cont,hz.mem,hz.strict⟩
  · exact (FKMLFractional.peak_measurable (exponent ht).1 (exponent ht).2)
      |>.comp_quasiMeasurePreserving h₂
  · filter_upwards [h₂.ae (TwoEndpoint.fractional (exponent ht).1 (exponent ht).2)] with z hz
    exact ⟨hz.isOpen,hz.cont,hz.mem,hz.strict⟩
  · exact (peak_measurable (exponent ht).1 (exponent ht).2 hc).comp_quasiMeasurePreserving h₃
  · filter_upwards [h₃.ae (paths_ae (exponent ht).1 (exponent ht).2)] with z hz
    exact ⟨PoissonPair.isOpen hz.1 hz.2 c, PoissonPair.continuousOn hz.1 hz.2 c,
      PoissonPair.root_mem hz.1 hz.2 hc, fun _ hh hn ↦ PoissonPair.strict_max hz.1 hz.2 hc hh hn⟩

end Asymptotics.FKMLLinked
