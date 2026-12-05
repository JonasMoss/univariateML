module

public import Asymptotics.Families.LocalRootCommon
public import Asymptotics.Inference.Observed
public import Asymptotics.Inference.Variance

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal Matrix.Norms.Elementwise

namespace Asymptotics.LocalRoot

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}
  {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin d)

/-- The usual smooth local assumptions imply the relative-score
envelope route, with measurable gradients in the local ball. -/
theorem relativeData_of_local {p : InteriorPoint V} {L : X → V → ℝ}
    {g : X → V → V} {H : X → V → V →L[ℝ] V}
    (h : LocalLikelihood (ν := ν) p L g H)
    (hm : ∀ q∈Metric.closedBall p.truth h.radius, Measurable (fun x ↦ g x q)) :
    Nonempty (RelativeScoreLLN.LocalData ν p L g (fun x ↦ H x p.truth)) := by
  have ht := Metric.mem_closedBall_self h.radius_pos.le (x:=p.truth)
  have hi : Integrable (fun x ↦ H x p.truth) ν :=
    h.integrable_envelope.mono' (h.measurable_hessian _ ht).aestronglyMeasurable
      (ae_of_all _ fun x ↦ h.bound x _ ht)
  refine ⟨⟨h.radius,h.radius_pos,h.ball_subset,h.deriv_log,
    fun x q hq ↦ (h.deriv_gradient x q hq).continuousAt.continuousWithinAt,
    hm,h.measurable_hessian _ ht,hi,ae_of_all _ fun x ↦ h.deriv_gradient x _ ht,
    h.envelope,h.integrable_envelope,?_⟩⟩
  exact ae_of_all _ fun x q hq ↦
    Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le
    (fun z hz ↦ (h.deriv_gradient x z hz).hasFDerivWithinAt)
    (fun z hz ↦ h.bound x z hz) (convex_closedBall _ _) ht hq

/-- The observed Hessian at a consistent pilot has a consistent inverse.
The total inverse convention for singular matrices is immaterial. -/
theorem observed_inverse_consistent {p : InteriorPoint V} {L : X → V → ℝ}
    {g : X → V → V} {H : X → V → V →L[ℝ] V}
    (h : LocalLikelihood (ν := ν) p L g H) (s : IIDSample P ν)
    (m : EstimatorSequence Ω V) (hc : Consistent P m.estimate p.truth)
    {J : Matrix (Fin d) (Fin d) ℝ} (hJ : J.PosDef)
    (hmean : (∫ x,H x p.truth ∂ν) = -op J) :
    TendstoInMeasure P
      (fun n w ↦ op (((op).symm (observedInformation s H m.estimate n w))⁻¹))
      atTop (fun _ ↦ op J⁻¹) := by
  have ho := h.observed_information_consistent s m hc (op J) hmean
  have hcont : Continuous (op : Matrix (Fin d) (Fin d) ℝ → V →L[ℝ] V) :=
    (op).toAlgEquiv.toLinearEquiv.toLinearMap.continuous_of_finiteDimensional
  have hcont' : Continuous ((op).symm : (V →L[ℝ] V) → Matrix (Fin d) (Fin d) ℝ) :=
    (op).symm.toAlgEquiv.toLinearEquiv.toLinearMap.continuous_of_finiteDimensional
  have hm := consistent_map (f := (op).symm) ho hcont'.continuousAt
  rw [show (op).symm (op J)=J from (op).symm_apply_apply J] at hm
  have hinv := consistent_map (f := fun M : Matrix (Fin d) (Fin d) ℝ ↦ M⁻¹)
    hm (inverse_information_continuousAt continuous_id.continuousAt hJ)
  exact consistent_map (f := op) hinv hcont.continuousAt

/-- Feasible one-step estimator using the empirical observed information
at a root-n tight pilot, with the usual smooth local Hessian hypotheses.
Both auxiliary and actual sequences are measurable. -/
theorem observed_one_step_limit [IsProbabilityMeasure ν]
    (s : IIDSample P ν) {p : InteriorPoint V} {L : X → V → ℝ}
    {g : X → V → V} {H : X → V → V →L[ℝ] V}
    (h : LocalLikelihood (ν := ν) p L g H)
    (hm : ∀ q∈Metric.closedBall p.truth h.radius, Measurable (fun x ↦ g x q))
    {J : Matrix (Fin d) (Fin d) ℝ}
    (mom : ScoreMoments ν (fun x ↦ g x p.truth) J)
    (hmean : (∫ x,H x p.truth ∂ν) = -op J)
    (pilot oracle step : EstimatorSequence Ω V)
    (hp : BoundedInProbability P (rootNError pilot.estimate p.truth))
    (horacle : ∀ n w, oracle.estimate n w = pilot.estimate n w +
      op J⁻¹ (empiricalMean s (fun x ↦ g x (pilot.estimate n w)) n w))
    (hstep : ∀ n w, step.estimate n w = pilot.estimate n w +
      op (((op).symm (observedInformation s H pilot.estimate n w))⁻¹)
        (empiricalMean s (fun x ↦ g x (pilot.estimate n w)) n w)) :
    Efficient P step.estimate p.truth J := by
  have hunit := (Matrix.isUnit_iff_isUnit_det J).mp mom.posDef.isUnit
  have hmid (x : V) : op J (op J⁻¹ x) = x := by
    rw [← mul_apply_eq_comp, ← map_mul, Matrix.mul_nonsing_inv J hunit, map_one]
    rfl
  have hleft (x : V) : op J⁻¹ (op J x) = x := by
    rw [← mul_apply_eq_comp, ← map_mul, Matrix.nonsing_inv_mul J hunit, map_one]
    rfl
  let T : V ≃L[ℝ] V := ContinuousLinearEquiv.equivOfInverse (op J) (op J⁻¹) hleft hmid
  have hT : (T : V →L[ℝ] V)=op J := by
    simp [T,ContinuousLinearEquiv.toContinuousLinearMap_equivOfInverse]
  have hTi : (T.symm : V →L[ℝ] V)=op J⁻¹ := by
    simp [T,ContinuousLinearEquiv.symm_equivOfInverse,ContinuousLinearEquiv.toContinuousLinearMap_equivOfInverse]
  let A (n : ℕ) (w : Ω) := op (((op).symm (observedInformation s H pilot.estimate n w))⁻¹)
  have hc := consistent_of_tight_pilot hp
  have hi := observed_inverse_consistent h s pilot hc mom.posDef hmean
  have hA : TendstoInMeasure P (fun n w ↦ A n w-(T.symm : V →L[ℝ] V))
      atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm] at hi ⊢
    intro ε hε
    simpa only [sub_zero,hTi,A] using hi ε hε
  obtain ⟨hrel⟩ := relativeData_of_local h hm
  have ho : ∀ n w, oracle.estimate n w = pilot.estimate n w +
      T.symm (empiricalMean s (fun x ↦ g x (pilot.estimate n w)) n w) := by
    intro n w
    change _ = _+(T.symm : V →L[ℝ] V) _
    rw [hTi]
    exact horacle n w
  have hCLT : TendstoInDistribution
      (fun n w ↦ T.symm (normalizedScore s (fun x ↦ g x p.truth) n w))
      atTop id (fun _ ↦ P) (multivariateGaussian 0 J⁻¹) := by
    change TendstoInDistribution (fun n w ↦ (T.symm : V →L[ℝ] V)
      (normalizedScore s (fun x ↦ g x p.truth) n w)) _ _ _ _
    rw [hTi]
    exact mom.inverse_information_clt s
  exact ⟨mom.posDef,one_step_limit s hrel T (by rwa [hT]) A pilot oracle step hp ho hstep hA hCLT⟩

end Asymptotics.LocalRoot
end
