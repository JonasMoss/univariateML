module

public import Asymptotics.Families.FKMLJointInformation
public import Asymptotics.Families.FKMLFractionalPair
public import Asymptotics.Edge.FractionalLikelihood
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Removing truncation from joint fractional FKML records

Each endpoint has its own exponent and window approximation. The central
shape fluctuation is unchanged as the two windows expand.

## Deviations
The joint convergence for fixed windows is a hypothesis.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.Endpoint Asymptotics.Edge.Window
namespace Asymptotics.FKMLJoint

attribute [local instance] poissonLaw_probability

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem record_joint (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) {m : ℕ} (v u : Fin m → ℝ)
    (hc : ∀ k : ℕ, TendstoInDistribution
      (fun n w ↦ (cutRecord 1 (1/t) (leftGaps s t r) v k n w,
        cutRecord 1 (1/r) (rightGaps s t r) u k n w, normalizedScore s (influence t r) n w))
      atTop (fun z : PoissonSpace × PoissonSpace × V ↦
        (cutLimit (1/t) v k z.1, cutLimit (1/r) u k z.2.1, z.2.2))
      (fun _ ↦ P) ((poissonLaw (1/t)).prod ((poissonLaw (1/r)).prod
        (multivariateGaussian 0 (info t r)⁻¹)))) :
    TendstoInDistribution
      (fun n w ↦ (sampleRecord 1 (1/t) (leftGaps s t r) v n w,
        sampleRecord 1 (1/r) (rightGaps s t r) u n w, normalizedScore s (influence t r) n w))
      atTop (fun z : PoissonSpace × PoissonSpace × V ↦
        (limitRecord (1/t) v z.1, limitRecord (1/r) u z.2.1, z.2.2))
      (fun _ ↦ P) ((poissonLaw (1/t)).prod ((poissonLaw (1/r)).prod
        (multivariateGaussian 0 (info t r)⁻¹))) := by
  have ht' : t ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  have hr' : r ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [hr.1],hr.2⟩
  have ht'' : t ∈ Icc (-1 : ℝ) 1 := ⟨by linarith [ht.1],ht.2.le⟩
  have hr'' : r ∈ Icc (-1 : ℝ) 1 := ⟨by linarith [hr.1],hr.2.le⟩
  have a := exponent ht
  have b := exponent hr
  have h₁ := approx_record (gap_edge ht' hr'') (gap_density ht' hr'') a.1 a.2
    (leftGaps s t r) v
  have h₂ := approx_record (gap_edge hr' ht'') (gap_density hr' ht'') b.1 b.2
    (rightGaps s t r) u
  have hm n := (sample_measurable 1 (1/t) (leftGaps s t r) v n).prodMk
    ((sample_measurable 1 (1/r) (rightGaps s t r) u n).prodMk
      ((influence_clt s ht hr).forall_aemeasurable n))
  have hx := h₁.pair (h₂.pair (Edge.WindowApprox.same P (normalizedScore s (influence t r))))
  apply hx.transfer hm hc
  apply TendstoInMeasure.tendstoInDistribution _ (fun k ↦ (hc k).aemeasurable_limit)
  apply tendstoInMeasure_of_tendsto_ae
    (fun k ↦ (hc k).aemeasurable_limit.aestronglyMeasurable)
  filter_upwards [Measure.quasiMeasurePreserving_fst.ae (cut_tendsto a.1 a.2 v),
    Measure.quasiMeasurePreserving_snd.ae
      (Measure.quasiMeasurePreserving_fst.ae (cut_tendsto b.1 b.2 u))] with w hw1 hw2
  exact hw1.prodMk_nhds (hw2.prodMk_nhds (tendsto_const_nhds (x := w.2.2)))

theorem ratio_joint (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) {m : ℕ} (v u : Fin m → ℝ)
    (hc : ∀ k : ℕ, TendstoInDistribution
      (fun n w ↦ (cutRecord 1 (1/t) (leftGaps s t r) v k n w,
        cutRecord 1 (1/r) (rightGaps s t r) u k n w, normalizedScore s (influence t r) n w))
      atTop (fun z : PoissonSpace × PoissonSpace × V ↦
        (cutLimit (1/t) v k z.1, cutLimit (1/r) u k z.2.1, z.2.2))
      (fun _ ↦ P) ((poissonLaw (1/t)).prod ((poissonLaw (1/r)).prod
        (multivariateGaussian 0 (info t r)⁻¹)))) :
    TendstoInDistribution
      (fun n w ↦ ((fun i ↦ Edge.Window.ratio (sampleRecord 1 (1/t) (leftGaps s t r) v n w i)),
        (fun i ↦ Edge.Window.ratio (sampleRecord 1 (1/r) (rightGaps s t r) u n w i)),
        normalizedScore s (influence t r) n w))
      atTop (fun z : PoissonSpace × PoissonSpace × V ↦
        ((fun i ↦ Edge.Window.ratio (limitRecord (1/t) v z.1 i)),
          (fun i ↦ Edge.Window.ratio (limitRecord (1/r) u z.2.1 i)), z.2.2))
      (fun _ ↦ P) ((poissonLaw (1/t)).prod ((poissonLaw (1/r)).prod
        (multivariateGaussian 0 (info t r)⁻¹))) := by
  have h : Continuous (fun x : Fin m → ℝ × ℝ ↦ fun i ↦ Edge.Window.ratio (x i)) := by
    unfold Edge.Window.ratio
    fun_prop
  exact (record_joint s ht hr v u hc).continuous_comp
    (h.prodMap (h.prodMap (continuous_id (X := V))))

end Asymptotics.FKMLJoint
