module

public import Asymptotics.Confine.Pullback
public import Asymptotics.Families.LomaxRegular
public import Asymptotics.ExpFamily.DataTransform
public import UnivariateML.Family.Transfers
import Mathlib.MeasureTheory.Group.MeasurableEquiv

set_option linter.style.header false

public section

open Set Real MeasureTheory ProbabilityTheory Filter Topology
open scoped ENNReal

namespace Asymptotics.InvPareto

abbrev Parameter := Lomax.Parameter
abbrev domain := Lomax.reportedDomain
noncomputable abbrev information := Lomax.information

/-- Reciprocation is a measurable involution, with the value at zero
irrelevant under either positive-support law. -/
noncomputable def reciprocal : ℝ ≃ᵐ ℝ := MeasurableEquiv.inv ℝ

@[expose] noncomputable def law (p : Parameter) : Measure ℝ :=
  (Lomax.reportedLaw p).map reciprocal

theorem law_map_reciprocal (p : Parameter) : (law p).map reciprocal = Lomax.reportedLaw p := by
  unfold law
  rw [Measure.map_map reciprocal.measurable reciprocal.measurable]
  have he : (reciprocal : ℝ → ℝ) ∘ reciprocal = id := by
    funext x
    change (x⁻¹)⁻¹ = x
    simp
  rw [he,Measure.map_id]

theorem law_isProbabilityMeasure {p : Parameter} (hp : p ∈ domain) :
    IsProbabilityMeasure (law p) := by
  let : IsProbabilityMeasure (Lomax.reportedLaw p) := Lomax.law_isProbabilityMeasure
    (p := Lomax.toPair p) hp
  unfold law
  exact (Measure.isProbabilityMeasure_map_iff reciprocal.measurable.aemeasurable).mpr inferInstance

/-- This criterion agrees with the existing inverse Pareto log density on
its support. The Jacobian does not depend on the coefficients. -/
@[expose] noncomputable def pairLogDensity (x : ℝ) (q : ℝ × ℝ) : ℝ :=
  Lomax.safeLogDensity x⁻¹ q - 2*log x

@[expose] noncomputable def logDensity (x : ℝ) (p : Parameter) : ℝ :=
  pairLogDensity x (Lomax.toPair p)

theorem logDensity_eq_at_positive (p : Parameter) {x : ℝ} (hx : 0 < x) :
    logDensity x p = UnivariateML.Transfer.InvPareto.logDensity (p 0) (p 1) x := by
  unfold logDensity pairLogDensity Lomax.safeLogDensity Lomax.positiveObs
  rw [ite_eq_left (inv_pos.mpr hx)]
  unfold Lomax.logDensity Lomax.toPair UnivariateML.Lomax.logDensity
    UnivariateML.Transfer.InvPareto.logDensity
  simp only [div_eq_mul_inv]
  ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- A sample from the inverse model, reciprocated back to Lomax. -/
@[expose] noncomputable def sourceSample {p : Parameter} (s : IIDSample P (law p)) :
    IIDSample P (Lomax.reportedLaw p) where
  obs i := reciprocal ∘ s.obs i
  independent := (s.mapObservations reciprocal.measurable).independent
  law i := by
    have h := (s.mapObservations reciprocal.measurable).law i
    change HasLaw (reciprocal ∘ s.obs i) ((law p).map reciprocal) P at h
    rwa [law_map_reciprocal] at h

omit [IsProbabilityMeasure P] in
theorem maximizes_transfer {p : Parameter} (s : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter) :
    MaximizesInProbability s logDensity domain m ↔
      MaximizesInProbability (sourceSample s) Lomax.reportedLogDensity domain m := by
  symm
  refine IIDSample.maximizes_shift_iff (c := fun i w ↦ 2*log (s.obs i w)) ?_ m
  intro i w z _
  exact (sub_add_cancel _ _).symm

/-- Confinement transfers with the likelihood gaps, before restricting to
any particular held slice. -/
theorem confines {p : Parameter} (hp : p ∈ domain) (s : IIDSample P (law p)) :
    ∃ K : Set (ℝ × ℝ), IsCompact K ∧ K ⊆ Lomax.domain ∧
      ∃ δ > 0, Excludes P (meanGap s pairLogDensity (Lomax.toPair p))
        (Lomax.domain \ K) δ := by
  obtain ⟨K,hK,hKd,δ,hδ,hE⟩ := Lomax.confines (p := Lomax.toPair p) hp (sourceSample s)
  have hsafe := (Lomax.excludes_safe_iff (sourceSample s)).mpr hE
  refine ⟨K,hK,hKd,δ,hδ,hsafe.pullback id (fun _ h ↦ h) ?_⟩
  intro n ω q _
  unfold meanGap empiricalMean pairLogDensity
  simp only [sourceSample,Function.comp_apply,Finset.sum_sub_distrib,smul_eq_mul,id_eq]
  exact le_of_eq (by ring_nf; rfl)

/-- Same information in shape and scale as Lomax has in shape and rate:
the reciprocal data map leaves the coefficient coordinates unchanged. -/
theorem mle_limit {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) :=
  Lomax.mle_limit hp (sourceSample sample) m ((maximizes_transfer sample m).mp hmax)

end Asymptotics.InvPareto

end
