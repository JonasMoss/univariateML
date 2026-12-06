module

public import Asymptotics.ExpFamily.DataTransform
public import Asymptotics.Local.Gaussian
public import Asymptotics.Confine.Basic
public import Asymptotics.LogLocScale.Model

set_option linter.style.header false

public section

open Set MeasureTheory ProbabilityTheory

namespace Asymptotics.ThresholdHeld

variable {Ω X Y : Type*} [MeasurableSpace Ω] [MeasurableSpace X] [MeasurableSpace Y]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} {d : ℕ}

local notation "V" => EuclideanSpace ℝ (Fin d)

/-- A fixed observation bijection and a parameter-independent Jacobian preserve
the full maximization event and therefore both parts of a regular limit. -/
theorem transfer (e : X ≃ᵐ Y) {L : X → V → ℝ} {D : Set V}
    {p : V} {J : Matrix (Fin d) (Fin d) ℝ} (c : Y → ℝ)
    (source : ∀ (s : IIDSample P ν) (m : EstimatorSequence Ω V),
      MaximizesInProbability s L D m → Consistent P m.estimate p ∧ Efficient P m.estimate p J)
    (s : IIDSample P (ν.map e)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s (fun x q ↦ L (e.symm x) q + c x) D m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p J := by
  have hmax := (s.maximizesInProbability_mapObservations_iff e.symm
    (K := L) (c := fun x ↦ -c (e x)) (by
      intro x q _
      rw [MeasurableEquiv.apply_symm_apply]
      simp) m).mpr hm
  have hν : (ν.map e).map e.symm = ν := by
    rw [Measure.map_map e.symm.measurable e.measurable]
    simp
  have aux {ν' : Measure X} (h : ν' = ν) (s' : IIDSample P ν')
      (hm' : MaximizesInProbability s' L D m) :
      Consistent P m.estimate p ∧ Efficient P m.estimate p J := by
    subst ν'
    exact source s' m hm'
  exact aux hν _ hmax

/-- Transform the sample to the source law, retaining the same sample space. -/
@[expose] noncomputable def pullbackSample (e : X ≃ᵐ Y) (s : IIDSample P (ν.map e)) :
    IIDSample P ν where
  obs i := e.symm ∘ s.obs i
  independent := (s.mapObservations e.symm.measurable).independent
  law i := by
    have h := (s.mapObservations e.symm.measurable).law i
    have he : (ν.map e).map e.symm = ν := by
      rw [Measure.map_map e.symm.measurable e.measurable]
      simp
    change HasLaw (e.symm ∘ s.obs i) ((ν.map e).map e.symm) P at h
    rwa [he] at h

/-- The uniform exclusion events themselves transport, not merely the
asymptotic distribution of a maximizer. -/
theorem excludes_pullback {Θ : Type*} (e : X ≃ᵐ Y)
    (s : IIDSample P (ν.map e)) {L : X → Θ → ℝ} {p : Θ} {S : Set Θ} {δ : ℝ}
    (h : Excludes P (meanGap (pullbackSample e s) L p) S δ) :
    Excludes P (meanGap s (fun x q ↦ L (e.symm x) q) p) S δ := by
  obtain ⟨G,hG,hb⟩ := h
  exact ⟨G,hG,fun n w hw q hq ↦ hb n w hw q hq⟩

/-- Translation on the open support, without assigning values to a null
endpoint. -/
@[expose] noncomputable def shift (a : ℝ) : LogLocScale.Positive ≃ᵐ Ioi a where
  toFun x := ⟨a + x, by exact lt_add_of_pos_right a x.property⟩
  invFun x := ⟨x - a, sub_pos.mpr x.property⟩
  left_inv x := Subtype.ext (by simp)
  right_inv x := Subtype.ext (by simp)
  measurable_toFun := (measurable_const.add measurable_subtype_coe).subtype_mk
  measurable_invFun := (measurable_subtype_coe.sub_const _).subtype_mk

/-- Translation on the ambient real line for laws defined there. -/
@[expose] noncomputable def realShift (a : ℝ) : ℝ ≃ᵐ ℝ where
  toFun x := a + x
  invFun x := x - a
  left_inv x := by simp
  right_inv x := by simp
  measurable_toFun := measurable_const.add measurable_id
  measurable_invFun := measurable_id.sub_const _

end Asymptotics.ThresholdHeld

end
