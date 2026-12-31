module

public import Asymptotics.Families.PIGRegular
public import UnivariateML.Family.Sichel
import all Asymptotics.Families.InvGauss
import Asymptotics.Reparam.Delta

set_option linter.style.header false

/-! # Sichel likelihood and limits on the inverse Gaussian slice

Use the inverse Gaussian mean and shape as a chart for Sichel at
λ = -1/2. Then χ is the shape and ψ is the shape divided by the
squared mean. The second limit is expressed in the existing GIG
natural coordinate order (ψ, χ).

## Deviations

Coordinate holds in the mean-shape chart include held χ but not
held ψ, which would give a curved subfamily of PIG. The efficiency
transfer requires maximization with probability tending to one.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory UnivariateML.Sichel
open scoped ENNReal

namespace Asymptotics.Sichel

local notation "V" => EuclideanSpace ℝ (Fin 2)

noncomputable def slice (p : V) : Parameter := ⟨-1/2, p 1, p 1/(p 0)^2⟩

theorem slice_mem {p : V} (hp : p ∈ PIGRegular.domain) : slice p ∈ domain :=
  ⟨hp.2,div_pos hp.2 (pow_pos hp.1 _)⟩

/-- The inverse chart maps χ and ψ to mean √(χ/ψ) and shape χ. -/
theorem slice_inverse {c d : ℝ} (hc : 0 < c) (hd : 0 < d) :
    slice (InvGauss.toMeanShape !₂[d,c]) = ⟨-1/2, c, d⟩ := by
  change (⟨-1/2,c,c / (Real.sqrt (c/d))^2⟩ : Parameter) = _
  rw [Real.sq_sqrt (div_pos hc hd).le, show c / (c / d) = d by field_simp]

private theorem normalized_weight (p : V) (w : ℝ) :
    weight (slice p) w =
      Real.exp (InvGauss.logPartition (InvGauss.toNatural p)) *
      Real.exp (InvGauss.naturalLogDensity w (InvGauss.toNatural p)) := by
  rw [← Real.exp_add,weight,InvGauss.naturalLogDensity]
  congr 1
  change (-1/2-1)*Real.log w - p 1/(p 0)^2*w/2 - p 1*w⁻¹/2 =
    _ + (-(3/2)*Real.log w - p 1/(p 0)^2*w/2 - p 1*w⁻¹/2 - _)
  ring

theorem mixing_eq {p : V} (hp : p ∈ PIGRegular.domain) :
    mix (slice p) = PIGRegular.mixLaw p := by
  have hZ : Z (slice p) = Real.exp (InvGauss.logPartition (InvGauss.toNatural p)) := by
    unfold Z base
    simp_rw [normalized_weight]
    rw [integral_const_mul,
      (InvGauss.integrable_normalized (InvGauss.toNatural_mapsTo hp)).2, mul_one]
  change _ = InvGauss.naturalMeasure (InvGauss.toNatural p)
  unfold mix base InvGauss.naturalMeasure
  apply withDensity_congr_ae
  apply ae_of_all
  intro w
  dsimp only
  rw [hZ, normalized_weight, mul_div_cancel_left₀ _ (Real.exp_pos _).ne']

theorem mass_eq_pig {p : V} (hp : p ∈ PIGRegular.domain) (k : ℕ) :
    mass (slice p) k = PIGRegular.mass p k := by
  rw [mass, UnivariateML.MixedPoisson.mass, mixing_eq hp, PIGRegular.mass_eq_mixture hp]
  rfl

theorem law_eq_pig {p : V} (hp : p ∈ PIGRegular.domain) :
    law (slice p) = PIGRegular.law p := by
  rw [PIGRegular.law_eq hp, ← funext (mass_eq_pig hp)]
  rfl

noncomputable def pigLog (k : ℕ) (p : V) := Real.log (mass (slice p) k)

theorem log_eq_pig {p : V} (hp : p ∈ PIGRegular.domain) (k : ℕ) :
    pigLog k p = PIGRegular.logDensity k p :=
  congrArg Real.log (mass_eq_pig hp k)

private theorem criterion {Ω T : Type*} [MeasurableSpace Ω] [MeasurableSpace T]
    {P : Measure Ω} {ν : Measure ℕ} (sample : IIDSample P ν)
    (f : T → V) (m : EstimatorSequence Ω T) :
    MaximizesInProbability sample (fun k z ↦ pigLog k (f z)) (f ⁻¹' PIGRegular.domain) m ↔
    MaximizesInProbability sample (fun k z ↦ PIGRegular.logDensity k (f z))
      (f ⁻¹' PIGRegular.domain) m := by
  let D := f ⁻¹' PIGRegular.domain
  have he (n : ℕ) (ω : Ω) (z : T) (hz : z ∈ D) :
      sampleLogLikelihood sample (fun k z ↦ pigLog k (f z)) n ω z =
      sampleLogLikelihood sample (fun k z ↦ PIGRegular.logDensity k (f z)) n ω z :=
    Finset.sum_congr rfl fun _ _ ↦ log_eq_pig hz _
  have hi (n : ℕ) (ω : Ω) (z : T) : (z ∈ D ∧
      IsMaxOn (sampleLogLikelihood sample (fun k z ↦ pigLog k (f z)) n ω) D z) ↔
      (z ∈ D ∧ IsMaxOn (sampleLogLikelihood sample
        (fun k z ↦ PIGRegular.logDensity k (f z)) n ω) D z) := by
    refine and_congr_right fun hz ↦ ?_
    exact Reparam.isMaxOn_iff_of_eqOn (φ := id) (mapsTo_id D) (fun u hu ↦ ⟨u,hu,rfl⟩)
      (fun _ hw ↦ he n ω _ hw) hz
  unfold MaximizesInProbability
  unfold D at hi
  simp_rw [hi]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V}

theorem pig_limit (hp : p ∈ PIGRegular.domain) (sample : IIDSample P (law (slice p)))
    (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample pigLog PIGRegular.domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (PIGRegular.information p) := by
  revert hm sample
  rw [law_eq_pig hp]
  intro sample hm
  exact PIGRegular.mle_limit hp sample m ((criterion sample id m).mp hm)

theorem natural_limit (hp : p ∈ PIGRegular.domain) (sample : IIDSample P (law (slice p)))
    (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample pigLog PIGRegular.domain m) :
    Efficient P (fun n ↦ InvGauss.toNatural ∘ m.estimate n) (InvGauss.toNatural p)
      (Reparam.targetInformation (InvGauss.naturalJacobian p) (PIGRegular.information p)) := by
  have hu : IsUnit (InvGauss.naturalJacobian p) := by
    rw [← InvGauss.meanShapeJacobian_inv hp]
    exact Matrix.isUnit_nonsing_inv_iff.mpr (InvGauss.meanShapeJacobian_isUnit hp)
  exact Reparam.efficient_map (m := m) (InvGauss.hasFDerivAt_toNatural hp)
    InvGauss.measurable_toNatural hu (pig_limit hp sample m hm).2

theorem pig_held_limit {k : ℕ} (hp : p ∈ PIGRegular.domain)
    (sample : IIDSample P (law (slice p))) (e : Fin k ↪ Fin 2)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ pigLog x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' PIGRegular.domain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((PIGRegular.information p).submatrix e e) := by
  revert hm sample
  rw [law_eq_pig hp]
  intro sample hm
  exact PIGRegular.held_mle_limit hp sample e m ((criterion sample _ m).mp hm)

end Asymptotics.Sichel
end
