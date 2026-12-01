module

public import Asymptotics.ExpFamily.Basic
public import Asymptotics.Reparam.Concave

set_option linter.style.header false

/-! # Regular exponential families in reported coordinates -/

public section

open Set Filter Topology MeasureTheory

namespace Asymptotics.ExpFamily.Model

variable {X Ω : Type*} [MeasurableSpace X] [MeasurableSpace Ω] {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

/-- Pull an arbitrary maximizing sequence back to natural coordinates, then
apply the delta method to the map into reported coordinates. The likelihood
comparison permits a data-dependent additive term that is constant in the
parameter. -/
theorem mle_limit_reparam (F : Model X d) {p : V} (hp : p ∈ F.domain)
    (hmin : F.MinimalAt p) {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P (F.law p)) {D : Set V} {φ ψ : V → V}
    (hφ : MapsTo φ F.domain D) (hψ : MapsTo ψ D F.domain)
    (hinv : ∀ y ∈ D, φ (ψ y) = y) (hmφ : Measurable φ) (hmψ : Measurable ψ)
    {A : Matrix (Fin d) (Fin d) ℝ} (hA : IsUnit A)
    (hd : HasFDerivAt φ (op A) p) {L : X → V → ℝ}
    (hL : ∀ n, ∀ᵐ ω ∂P, ∃ c : ℝ, EqOn
      (sampleLogLikelihood sample L n ω ∘ φ)
      (fun q ↦ sampleLogLikelihood sample F.logDensity n ω q + c) F.domain)
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample L D m) :
    Consistent P m.estimate (φ p) ∧
      Efficient P m.estimate (φ p) (Reparam.targetInformation A (F.information p)) := by
  let mN : EstimatorSequence Ω V :=
    ⟨fun n ↦ ψ ∘ m.estimate n, fun n ↦ hmψ.comp (m.measurable_estimate n)⟩
  have hN : MaximizesInProbability sample F.logDensity F.domain mN := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ ?_)
    apply measure_mono_ae
    filter_upwards [hL n] with ω hω
    rintro hbad hg
    obtain ⟨c, hc⟩ := hω
    have hn := hψ hg.1
    apply hbad
    refine ⟨hn, fun q hq ↦ ?_⟩
    have ha := hg.2 (hφ hq)
    change sampleLogLikelihood sample L n ω (φ q) ≤
      sampleLogLikelihood sample L n ω (m.estimate n ω) at ha
    rw [← hinv _ hg.1] at ha
    have hq' := hc hq
    have hn' := hc hn
    change sampleLogLikelihood sample L n ω (φ q) = _ at hq'
    change sampleLogLikelihood sample L n ω (φ (ψ (m.estimate n ω))) = _ at hn'
    rw [hq', hn'] at ha
    exact (add_le_add_iff_right c).mp ha
  have he := Reparam.efficient_map hd hmφ hA (F.mle_limit hp hmin sample mN hN).2
  have hdiff : TendstoInMeasure P
      (fun n ω ↦ rootNError m.estimate (φ p) n ω -
        rootNError (fun k ↦ φ ∘ mN.estimate k) (φ p) n ω) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro ω hb hg
    have hh := hinv _ hg.1
    change ε ≤ ‖rootNError m.estimate (φ p) n ω -
      rootNError (fun k ↦ φ ∘ mN.estimate k) (φ p) n ω - 0‖ at hb
    simp [rootNError, mN, hh, hε.not_ge] at hb
  have hn : AsymptoticallyNormal P m.estimate (φ p)
      (Reparam.targetInformation A (F.information p))⁻¹ := by
    apply tendstoInDistribution_of_tendstoInMeasure_sub _ _ he.2 hdiff
    intro n
    exact ((measurable_const (a := Real.sqrt (n : ℝ))).smul
      ((m.measurable_estimate n).sub_const (φ p))).aemeasurable
  exact ⟨consistent_of_rootN_limit (m := m) hn, he.1, hn⟩

end Asymptotics.ExpFamily.Model

end
