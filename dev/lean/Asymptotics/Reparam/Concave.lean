module

public import Asymptotics.Reparam.Delta
public import Asymptotics.Convex.Gaussian

set_option linter.style.header false

/-! # The concave likelihood route through a change of coordinates -/

public section

open Set Filter Topology MeasureTheory

namespace Asymptotics.Reparam

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} {d : ℕ}

local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

/-- A regular source likelihood and its change of coordinates. The
Jacobian is that of the map from the source to the target coordinates. -/
structure ReparametrizedLikelihood (sample : IIDSample P ν) (parameter : InteriorPoint V)
    (logDensity : X → V → ℝ) (score : X → V) (information : Matrix (Fin d) (Fin d) ℝ)
    (targetLogDensity : X → V → ℝ) (targetDomain : Set V) (map : V → V)
    (jacobian : Matrix (Fin d) (Fin d) ℝ) : Prop where
  regular : RegularConcaveLikelihood sample parameter logDensity score information
  mapsTo : MapsTo map parameter.domain targetDomain
  surjOn : SurjOn map parameter.domain targetDomain
  differentiable : HasFDerivAt map (op jacobian) parameter.truth
  measurable : Measurable map
  jacobian_isUnit : IsUnit jacobian
  likelihood_eq : ∀ n, ∀ᵐ ω ∂P, EqOn (sampleLogLikelihood sample logDensity n ω)
    (sampleLogLikelihood sample targetLogDensity n ω ∘ map) parameter.domain

/-- Apply the regular concave limit in the source coordinates and transfer
attainment, consistency, and efficiency to the target coordinates. -/
theorem concave_mle_map {sample : IIDSample P ν} {parameter : InteriorPoint V}
    {L K : X → V → ℝ} {score : X → V} {A I : Matrix (Fin d) (Fin d) ℝ}
    (H : RegularConcaveLikelihood sample parameter L score I)
    (m : EstimatorSequence Ω V) {φ : V → V} {s : Set V}
    (hmap : MapsTo φ parameter.domain s) (hsurj : SurjOn φ parameter.domain s)
    (hφ : HasFDerivAt φ (op A) parameter.truth) (hm : Measurable φ) (hA : IsUnit A)
    (hK : ∀ n, ∀ᵐ ω ∂P, EqOn (sampleLogLikelihood sample L n ω)
      (sampleLogLikelihood sample K n ω ∘ φ) parameter.domain)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ parameter.domain ∧
      IsMaxOn (sampleLogLikelihood sample L n ω) parameter.domain (m.estimate n ω))})
      atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | ¬ (φ (m.estimate n ω) ∈ s ∧
      IsMaxOn (sampleLogLikelihood sample K n ω) s (φ (m.estimate n ω)))}) atTop (𝓝 0) ∧
    Consistent P (fun n ↦ φ ∘ m.estimate n) (φ parameter.truth) ∧
      Efficient P (fun n ↦ φ ∘ m.estimate n) (φ parameter.truth) (targetInformation A I) := by
  have he := efficient_map hφ hm hA (H.mle_limit m hmax).2.2
  refine ⟨?_, consistent_of_rootN_limit (m := ⟨_, fun n ↦ hm.comp (m.measurable_estimate n)⟩)
    he.2, he⟩
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ ?_)
  apply measure_mono_ae
  filter_upwards [hK n] with ω hω
  exact fun hf hg ↦ hf ⟨hmap hg.1, (isMaxOn_iff_of_eqOn hmap hsurj hω hg.1).mp hg.2⟩

/-- Transfer consistency and efficiency through the same map as maximization. -/
theorem ReparametrizedLikelihood.mle_limit {sample : IIDSample P ν}
    {parameter : InteriorPoint V} {logDensity targetLogDensity : X → V → ℝ} {score : X → V}
    {information jacobian : Matrix (Fin d) (Fin d) ℝ} {targetDomain : Set V} {map : V → V}
    (H : ReparametrizedLikelihood sample parameter logDensity score information
      targetLogDensity targetDomain map jacobian)
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity parameter.domain m) :
    MaximizesInProbability sample targetLogDensity targetDomain
      ⟨fun n ↦ map ∘ m.estimate n, fun n ↦ H.measurable.comp (m.measurable_estimate n)⟩ ∧
    Consistent P (fun n ↦ map ∘ m.estimate n) (map parameter.truth) ∧
    Efficient P (fun n ↦ map ∘ m.estimate n) (map parameter.truth)
      (targetInformation jacobian information) :=
  concave_mle_map H.regular m H.mapsTo H.surjOn H.differentiable H.measurable
    H.jacobian_isUnit H.likelihood_eq hmax

end Asymptotics.Reparam

end
