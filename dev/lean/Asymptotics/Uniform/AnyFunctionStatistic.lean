module

public import Asymptotics.Uniform.AnyFunctionCutoff
import PaperLib.Probability.FunctionalLimit.SkorokhodRepresentation
import Mathlib.Tactic

set_option linter.style.header false

/-! # Theorem 27 for likelihoods of finitely many statistics

If the log likelihood ratio is a function `L k z θ` of a statistic `z` in a Polish space, for
example in `ℝᵈ`, whose laws converge weakly, then the coupling in (H1) exists by Skorokhod's
theorem. It is enough that the functions hypo-converge, and converge at fixed points, along
every sequence of values `z k → z`, for almost every limit value `z`.

* `FamilyLimit.of_tendsto_law`: the conditions (H1) to (H3) for the laws of the statistic.
* `tendstoInDistribution_fiber_of_statistic`: Theorem 27 for such a model, with a hypothesis about
  convergence in law and no coupling.
* `cStar_eq_of_map_eq`: the uniform cutoff depends only on the laws of the statistic, so that
  `cStar_fiberStat_eq` may be applied to the laws of `z`.

## Deviations

This is a special case of the written theorem. (H3) is a hypothesis about the laws of `z`.
-/

public section

open Filter Set Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics.Uniform

/-- Visibility depends on the limit experiment up to measure preserving maps only. -/
theorem Visible.comp_measurePreserving {Ω E H : Type*} [MeasurableSpace Ω] [MeasurableSpace E]
    {μ : Measure Ω} {Q : Measure E} {ℓ : E → H → EReal} {F : Set H} (h : Visible Q ℓ F) {Y : Ω → E}
    (hY : MeasurePreserving Y μ Q) : Visible μ (fun ω ↦ ℓ (Y ω)) F := by
  obtain ⟨F', hsub, hcount, hae⟩ := h
  exact ⟨F', hsub, hcount, hY.quasiMeasurePreserving.ae hae⟩

variable {H : Type*} [TopologicalSpace H] {M : ℕ → Type*} {θ₀ : ∀ k, M k} {T : ℕ → Set H}
  {p : ∀ k, H → M k} {o : ℕ → H} {o' : H} {E : Type*} [TopologicalSpace E] [PolishSpace E]
  [MeasurableSpace E] [BorelSpace E] {L : ∀ k, E → M k → EReal} {ℓ : E → H → EReal}

/-- **The coupling from Skorokhod's theorem.** -/
theorem FamilyLimit.of_tendsto_law {Q : ℕ → ProbabilityMeasure E} {Q' : ProbabilityMeasure E}
    (hQ : Tendsto Q atTop (𝓝 Q'))
    (truth_mem : ∀ k, o k ∈ T k) (chart_truth : ∀ k, p k (o k) = θ₀ k)
    (truth_tendsto : Tendsto o atTop (𝓝 o'))
    (self : ∀ k, ∀ᵐ z ∂(Q k : Measure E), L k z (θ₀ k) = 0)
    (measurable : ∀ k, ∀ t ∈ T k, AEMeasurable (fun z ↦ L k z (p k t)) (Q k : Measure E))
    (lt_top : ∀ᵐ z ∂(Q' : Measure E), ∀ t, ℓ z t < ⊤)
    (hypo : ∀ᵐ z ∂(Q' : Measure E), ∀ z' : ℕ → E, Tendsto z' atTop (𝓝 z) →
      HypoTendsto (fun k ↦ chartFn (L k (z' k)) (p k) (T k)) (ℓ z) atTop)
    (points : ∀ (t : ℕ → H) (s : H), (∀ k, t k ∈ T k) → Tendsto t atTop (𝓝 s) →
      ∀ᵐ z ∂(Q' : Measure E), ∀ z' : ℕ → E, Tendsto z' atTop (𝓝 z) →
        Tendsto (fun k ↦ L k (z' k) (p k (t k))) atTop (𝓝 (ℓ z s)))
    (tight : ∀ δ : ℝ≥0∞, 0 < δ → ∃ K, IsCompact K ∧
      limsup (fun k ↦ (Q k : Measure E) {z | ∃ θ ∉ p k '' (T k ∩ K), 0 ≤ L k z θ}) atTop ≤ δ) :
    ∃ (Ω' : Type) (_ : MeasurableSpace Ω') (μ : Measure Ω') (_ : IsProbabilityMeasure μ)
      (Y : Ω' → E), MeasurePreserving Y μ (Q' : Measure E) ∧
      FamilyLimit (fun k ↦ (Q k : Measure E)) L θ₀ T p o o' μ fun ω ↦ ℓ (Y ω) := by
  obtain ⟨Ω', _, μ, hμ, X, Y, hX, hY, hXm, hYm, hconv⟩ :=
    MeasureTheory.ProbabilityMeasure.exists_skorokhod_representation hQ
  have hX' k : MeasurePreserving (X k) μ (Q k : Measure E) := ⟨hX k, hXm k⟩
  have hY' : MeasurePreserving Y μ (Q' : Measure E) := ⟨hY, hYm⟩
  refine ⟨Ω', _, μ, hμ, Y, hY', truth_mem, chart_truth, truth_tendsto, self, measurable,
    hY'.quasiMeasurePreserving.ae lt_top, ⟨X, hX', ?_⟩, fun t s ht hs ↦ ?_, tight⟩
  · filter_upwards [hconv, hY'.quasiMeasurePreserving.ae hypo] with ω h1 h2 using h2 _ h1
  · have hm k := measurable k (t k) (ht k)
    have hmX k := (hm k).comp_quasiMeasurePreserving (hX' k).quasiMeasurePreserving
    have hae : ∀ᵐ ω ∂μ, Tendsto (fun k ↦ L k (X k ω) (p k (t k))) atTop (𝓝 (ℓ (Y ω) s)) := by
      filter_upwards [hconv, hY'.quasiMeasurePreserving.ae (points t s ht hs)] with ω h1 h2
      exact h2 _ h1
    refine tendstoInDistribution_of_map_eq (tendstoInDistribution_of_ae_tendsto hmX
      (aemeasurable_of_tendsto_metrizable_ae atTop hmX hae) hae) hm fun k ↦ ?_
    rw [← (hX' k).map_eq]
    exact AEMeasurable.map_map_of_aemeasurable ((hX' k).map_eq ▸ hm k) (hX' k).aemeasurable

/-- **Theorem 27 for a likelihood that depends on a statistic `Z k`** with values in a Polish space
that converges in law to `Z'`. No coupling is assumed. -/
theorem tendstoInDistribution_fiber_of_statistic [FirstCountableTopology H] {Ω : ℕ → Type*}
    [∀ k, MeasurableSpace (Ω k)] {P : ∀ k, Measure (Ω k)} [∀ k, IsProbabilityMeasure (P k)]
    {Ω₁ : Type*} [MeasurableSpace Ω₁] {ν : Measure Ω₁} [IsProbabilityMeasure ν]
    {Z : ∀ k, Ω k → E} {Z' : Ω₁ → E} (hZ : TendstoInDistribution Z atTop Z' P ν)
    (truth_mem : ∀ k, o k ∈ T k) (chart_truth : ∀ k, p k (o k) = θ₀ k)
    (truth_tendsto : Tendsto o atTop (𝓝 o'))
    (self : ∀ k, ∀ᵐ z ∂(P k).map (Z k), L k z (θ₀ k) = 0)
    (measurable : ∀ k, ∀ t ∈ T k, AEMeasurable (fun z ↦ L k z (p k t)) ((P k).map (Z k)))
    (lt_top : ∀ᵐ z ∂ν.map Z', ∀ t, ℓ z t < ⊤)
    (hypo : ∀ᵐ z ∂ν.map Z', ∀ z' : ℕ → E, Tendsto z' atTop (𝓝 z) →
      HypoTendsto (fun k ↦ chartFn (L k (z' k)) (p k) (T k)) (ℓ z) atTop)
    (points : ∀ (t : ℕ → H) (s : H), (∀ k, t k ∈ T k) → Tendsto t atTop (𝓝 s) →
      ∀ᵐ z ∂ν.map Z', ∀ z' : ℕ → E, Tendsto z' atTop (𝓝 z) →
        Tendsto (fun k ↦ L k (z' k) (p k (t k))) atTop (𝓝 (ℓ z s)))
    (tight : ∀ δ : ℝ≥0∞, 0 < δ → ∃ K, IsCompact K ∧
      limsup (fun k ↦ (P k).map (Z k) {z | ∃ θ ∉ p k '' (T k ∩ K), 0 ≤ L k z θ}) atTop ≤ δ)
    {Φ : ℕ → Type*} (φ : ∀ k, M k → Φ k) {χ : ℕ → ℕ} (hχ : StrictMono χ) {F : Set H}
    (hF : SetTendsto (fun k ↦ {t ∈ T (χ k) | φ (χ k) (p (χ k) t) = φ (χ k) (θ₀ (χ k))}) F atTop)
    (hvis : Visible (ν.map Z') ℓ F)
    (hD : ∀ k, AEMeasurable (fun z ↦ lrStat (L k z) univ {θ | φ k θ = φ k (θ₀ k)})
      ((P k).map (Z k)))
    (hD' : AEMeasurable (fun z ↦ lrStat (ℓ z) univ F) (ν.map Z')) :
    o' ∈ F ∧ TendstoInDistribution
      (fun k ω ↦ lrStat (L (χ k) (Z (χ k) ω)) univ {θ | φ (χ k) θ = φ (χ k) (θ₀ (χ k))}) atTop
      (fun ω ↦ lrStat (ℓ (Z' ω)) univ F) (fun k ↦ P (χ k)) ν := by
  have hZm := hZ.forall_aemeasurable
  have hZm' := hZ.aemeasurable_limit
  let Q (k : ℕ) : ProbabilityMeasure E := ⟨(P k).map (Z k), inferInstance⟩
  obtain ⟨Ω', _, μ, _, Y, hY, h⟩ := FamilyLimit.of_tendsto_law (Q := Q)
    (Q' := ⟨ν.map Z', inferInstance⟩) hZ.tendsto truth_mem chart_truth
    truth_tendsto self measurable lt_top hypo points tight
  obtain ⟨h1, h2, -⟩ := h.tendstoInDistribution_fiber φ hχ hF (hvis.comp_measurePreserving hY) hD
  refine ⟨h1, ?_⟩
  have h3 := tendstoInDistribution_of_map_eq (P₂ := fun k ↦ P (χ k))
    (Y₂ := fun k ω ↦ lrStat (L (χ k) (Z (χ k) ω)) univ {θ | φ (χ k) θ = φ (χ k) (θ₀ (χ k))}) h2
    (fun k ↦ (hD (χ k)).comp_aemeasurable (hZm (χ k)))
    fun k ↦ (AEMeasurable.map_map_of_aemeasurable (hD (χ k)) (hZm (χ k))).symm
  have hmap : μ.map (fun ω ↦ lrStat (ℓ (Y ω)) univ F) =
      ν.map fun ω ↦ lrStat (ℓ (Z' ω)) univ F := by
    have hYm : μ.map Y = ν.map Z' := hY.map_eq
    have e1 := AEMeasurable.map_map_of_aemeasurable (hYm.symm ▸ hD') hY.aemeasurable
    have e2 := AEMeasurable.map_map_of_aemeasurable hD' hZm'
    rw [hYm] at e1
    exact e1.symm.trans e2
  refine ⟨h3.forall_aemeasurable, hD'.comp_aemeasurable hZm', ?_⟩
  have he : (⟨μ.map (fun ω ↦ lrStat (ℓ (Y ω)) univ F), inferInstance⟩ : ProbabilityMeasure ℝ≥0∞) =
      ⟨ν.map (fun ω ↦ lrStat (ℓ (Z' ω)) univ F), inferInstance⟩ := Subtype.ext hmap
  have h4 := h3.tendsto
  rw [he] at h4
  exact h4

section Transfer

variable {Θ : ℕ → Type*} {Ω Ω₂ : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
  [∀ n, MeasurableSpace (Ω₂ n)] {P : ∀ n, Θ n → Measure (Ω n)}
  [∀ n θ, IsProbabilityMeasure (P n θ)] {P₂ : ∀ n, Θ n → Measure (Ω₂ n)}
  [∀ n θ, IsProbabilityMeasure (P₂ n θ)] {D : ∀ n, Θ n → Ω n → ℝ≥0∞}
  {D₂ : ∀ n, Θ n → Ω₂ n → ℝ≥0∞}

/-- The limit laws depend on the laws of the statistic only. -/
theorem limitLaws_eq_of_map_eq (hD : ∀ n θ, AEMeasurable (D n θ) (P n θ))
    (hD₂ : ∀ n θ, AEMeasurable (D₂ n θ) (P₂ n θ))
    (h : ∀ n θ, (P n θ).map (D n θ) = (P₂ n θ).map (D₂ n θ)) :
    limitLaws P D = limitLaws P₂ D₂ := by
  ext Q
  exact exists_congr fun ψ ↦ exists_congr fun θ ↦ and_congr_right fun _ ↦
    ⟨fun hQ ↦ tendstoInDistribution_of_map_eq hQ (fun _ ↦ hD₂ _ _) fun _ ↦ (h _ _).symm,
      fun hQ ↦ tendstoInDistribution_of_map_eq hQ (fun _ ↦ hD _ _) fun _ ↦ h _ _⟩

/-- The uniform cutoff depends on the laws of the statistic only. -/
theorem cStar_eq_of_map_eq {α : ℝ≥0∞} (hD : ∀ n θ, AEMeasurable (D n θ) (P n θ))
    (hD₂ : ∀ n θ, AEMeasurable (D₂ n θ) (P₂ n θ))
    (h : ∀ n θ, (P n θ).map (D n θ) = (P₂ n θ).map (D₂ n θ)) :
    cStar P D α = cStar P₂ D₂ α := by
  simp only [cStar, limitLaws_eq_of_map_eq hD hD₂ h]

end Transfer

end Asymptotics.Uniform

end
