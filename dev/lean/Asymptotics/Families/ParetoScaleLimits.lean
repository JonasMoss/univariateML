module

public import Asymptotics.Families.ParetoScaleGlobal
public import Asymptotics.Families.ParetoScaleCurvature
public import Asymptotics.Families.ParetoScaleTransfer
public import Asymptotics.Families.ParetoScaleLocal
public import Asymptotics.Families.ParetoScaleInformation

set_option linter.style.header false

/-!
# Independent endpoint and scale limits for global Pareto fits

The outward local optimizer and any physical global optimizer agree
after reflection, on events of probability tending to one. The scale
error keeps its root-n normalization in both nonregular regimes.

## Deviations

Only the threshold and scale are free. The lower exponent lies in
(1, 2]. The rule may fail to maximize on exceptional samples whose
probability tends to zero. The regular regime is in ParetoScaleGlobal.
-/

public section

open Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.ParetoScaleGlobal

open ParetoClanMoving ParetoClanMixed ParetoClanCriticalJoint ParetoClanFractionalScore
open ParetoThresholdGlobal (excesses)

local notation "F" => EuclideanSpace ℝ (Fin 1)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : GB2.Parameter}

/-- The projection onto the sole free nuisance coordinate converts the
one-dimensional matrix covariance into a real variance. -/
private theorem project_product {X : ℕ → Ω → ℝ × ℝ} {L : Measure ℝ}
    [IsProbabilityMeasure L] {I : Matrix (Fin 1) (Fin 1) ℝ} (hI : I.PosDef)
    (h : TendstoInDistribution X atTop (fun z : ℝ × F ↦ (-z.1, z.2 0))
      (fun _ ↦ P) (L.prod (multivariateGaussian 0 I⁻¹))) :
    TendstoInDistribution X atTop id (fun _ ↦ P)
      ((L.map (fun x ↦ -x)).prod (gaussianReal 0 (I⁻¹ 0 0).toNNReal)) := by
  have hv := measurePreserving_eval_multivariateGaussian (μ := (0 : F))
    (Matrix.posDef_inv_iff.mpr hI).posSemidef (i := (0 : Fin 1))
  have he : (L.prod (multivariateGaussian 0 I⁻¹)).map (fun z : ℝ × F ↦ (-z.1, z.2 0)) =
      (L.map (fun x ↦ -x)).prod (gaussianReal 0 (I⁻¹ 0 0).toNNReal) := by
    change (L.prod (multivariateGaussian 0 I⁻¹)).map
      (Prod.map (fun a : ℝ ↦ -a) (fun z : F ↦ z 0)) = _
    rw [← Measure.map_prod_map L _ continuous_neg.measurable
      (PiLp.continuous_apply 2 (fun _ : Fin 1 ↦ ℝ) 0).measurable, hv.map_eq, PiLp.zero_apply]
  refine ⟨h.forall_aemeasurable, aemeasurable_id, ?_⟩
  have ht := h.tendsto
  rw! [he] at ht
  rw! [Measure.map_id]
  exact ht

/-- The variance for physical scale in either mixed-rate experiment. -/
@[expose] noncomputable def scaleVariance (p : GB2.Parameter) :=
  (p 1 + p 2 + 1) * p 3 ^ 2 / (p 0 ^ 2 * p 1 * p 2)

theorem scale_variance (hp : p ∈ GB2.domain) :
    (freeInformation p scaleIndex)⁻¹ 0 0 = scaleVariance p := by
  let I := freeInformation p scaleIndex
  have hI : I.PosDef := (freeMoments hp scaleIndex).posDef
  have h := congrArg (fun A : Matrix (Fin 1) (Fin 1) ℝ ↦ A 0 0)
    (Matrix.mul_nonsing_inv I ((Matrix.isUnit_iff_isUnit_det _).mp hI.isUnit))
  simp only [Matrix.mul_apply, Fin.sum_univ_one, Matrix.one_apply_eq] at h
  change GB2.information p 3 3 * I⁻¹ 0 0 = 1 at h
  rw [← inv_eq_of_mul_eq_one_right h, GB2.scale_information hp, inv_div]
  rfl

/-- At exponent two the endpoint and scale have independent Gaussian
limits with different normalizations. -/
theorem critical_limit (hp : p ∈ GB2.domain) (ha : p 0 * p 1 = 2)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ExactMaximum P (extendedTotal s (criterion p)) region m) :
    TendstoInDistribution (fun n ω ↦
      (Endpoint.criticalRate n * ((m.estimate n ω).1 - t),
        sqrt (n : ℝ) * ((m.estimate n ω).2 - p 3))) atTop id (fun _ ↦ P)
      ((gaussianReal 0 (critCoefficient p)⁻¹.toNNReal).prod
        (gaussianReal 0 (scaleVariance p).toNNReal)) := by
  have ha1 : 1 < p 0 * p 1 := by linarith
  obtain ⟨x, hl, hx⟩ := critical_local hp ha (excesses t p s)
  have h := reflected_limit p t s m hm (global_consistent hp ha1 t s m hm)
    (fun {_ _} ↦ outward_agreement hp ha1 ha.le (excesses t p s))
    Endpoint.criticalRate_atTop hl hx
  simpa only [gaussianReal_map_neg, neg_zero, scale_variance hp] using
    project_product (freeMoments hp scaleIndex).posDef h

/-- The Poisson root changes sign for the lower endpoint. The scale
uses the information for a fixed endpoint and is independent of the root. -/
theorem fractional_limit (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1) (ha2 : p 0 * p 1 < 2)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ExactMaximum P (extendedTotal s (criterion p)) region m) :
    let := Endpoint.poissonLaw_probability (exponent p)
    TendstoInDistribution (fun n ω ↦
      (rate p n * ((m.estimate n ω).1 - t), sqrt (n : ℝ) * ((m.estimate n ω).2 - p 3)))
      atTop id (fun _ ↦ P)
      (((Endpoint.poissonLaw (exponent p)).map (fun z ↦ -Endpoint.poissonRoot (exponent p) z)).prod
        (gaussianReal 0 (scaleVariance p).toNNReal)) := by
  let := Endpoint.poissonLaw_probability (exponent p)
  let := (Measure.isProbabilityMeasure_map_iff
    (Endpoint.measurable_poissonRoot (exponent p)).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (Endpoint.poissonLaw (exponent p)))
  obtain ⟨x, hl, hx⟩ := fractional_local hp ha ha2 (excesses t p s)
  have h := reflected_limit p t s m hm (global_consistent hp ha t s m hm)
    (fun {_ _} ↦ outward_agreement hp ha ha2.le (excesses t p s))
    (Edge.scale_tendsto (edge_law hp)) hl hx
  have h' := project_product (freeMoments hp scaleIndex).posDef h
  rw! [Measure.map_map continuous_neg.measurable
    (Endpoint.measurable_poissonRoot (exponent p))] at h'
  rw! [scale_variance hp] at h'
  exact h'

end Asymptotics.ParetoScaleGlobal
end
