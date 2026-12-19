module

public import Asymptotics.Confine.Basic
public import Asymptotics.Wald.Blocks
public import Asymptotics.Local.Gaussian

set_option linter.style.header false
set_option linter.unusedSectionVars false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.Held

variable {Ω X E F : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  [NormedAddCommGroup E] [NormedSpace ℝ E] [MeasurableSpace E] [BorelSpace E]
  [NormedAddCommGroup F] [NormedSpace ℝ F] [MeasurableSpace F] [BorelSpace F]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}

/-- Pull back a uniform exclusion event along any parametrization. -/
theorem excludes_preimage {C : ℕ → Ω → E → ℝ} {A : Set E} {δ : ℝ}
    (h : Excludes P C A δ) (f : F → E) :
    Excludes P (fun n ω t ↦ C n ω (f t)) (f ⁻¹' A) δ := by
  obtain ⟨G,hG,h⟩ := h
  exact ⟨G,hG,fun n ω hw t ht ↦ h n ω hw (f t) ht⟩

/-- Competitive slice parameters are competitive against the all-free truth.
An isometric chart preserves the separation radii exactly. -/
theorem consistent_of_excludes (sample : IIDSample P ν)
    {L : X → E → ℝ} {domain K : Set E} {truth : F} {f : F → E}
    (hf : Isometry f) (ht : f truth ∈ domain)
    (hconf : ∃ δ > 0, Excludes P (meanGap sample L (f truth)) (domain \ K) δ)
    (hsep : ∀ ε > (0 : ℝ), ∃ δ > 0, Excludes P (meanGap sample L (f truth))
      (K ∩ {θ | ε ≤ dist θ (f truth)}) δ)
    (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability sample (fun x t ↦ L x (f t)) (f ⁻¹' domain) m) :
    Consistent P m.estimate truth := by
  apply consistent_of_positive_excludes m (K := f ⁻¹' K)
    (C := meanGap sample (fun x t ↦ L x (f t)) truth) (domain := f ⁻¹' domain)
    (slack := fun _ _ ↦ 0)
  · obtain ⟨δ,hδ,h⟩ := hconf
    exact ⟨δ,hδ,excludes_preimage h f⟩
  · intro ε hε
    obtain ⟨δ,hδ,h⟩ := hsep ε hε
    refine ⟨δ,hδ,(excludes_preimage h f).mono ?_ le_rfl⟩
    intro t ht
    refine ⟨ht.1, ?_⟩
    change ε ≤ dist (f t) (f truth)
    rw [hf.dist_eq]
    exact ht.2
  · exact tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦ tendsto_const_nhds)
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro ω hw hmax
    apply hw
    refine ⟨hmax.1, ?_⟩
    apply sub_nonpos.mpr
    exact mul_le_mul_of_nonneg_left (hmax.2 ht) (by positivity)

/-- A fit over `D` containing the truth is consistent when, for each `ε`, the
mean gap excludes the part of `D` at distance at least `ε`. -/
theorem consistent_of_separated (sample : IIDSample P ν) {L : X → F → ℝ} {D : Set F}
    {truth : F} (ht : truth ∈ D)
    (hsep : ∀ ε > (0 : ℝ), ∃ δ > 0, Excludes P (meanGap sample L truth)
      (D ∩ {θ | ε ≤ dist θ truth}) δ)
    (m : EstimatorSequence Ω F) (hm : MaximizesInProbability sample L D m) :
    Consistent P m.estimate truth := by
  apply consistent_of_positive_excludes m (K := D) (domain := D)
    (C := meanGap sample L truth) (slack := fun _ _ ↦ 0)
    ⟨1, one_pos, fun _ ↦ univ, by simp, fun _ _ _ t ht ↦ (ht.2 ht.1).elim⟩ hsep
    (tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦ tendsto_const_nhds))
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
  intro ω hw hmax
  exact hw ⟨hmax.1, sub_nonpos.mpr (mul_le_mul_of_nonneg_left (hmax.2 ht) (by positivity))⟩

/-- A fit over any chart set mapped isometrically into a domain is consistent
when the mean gap excludes the domain outside every ball around the truth. -/
theorem chart_consistent_of_ball_excludes (sample : IIDSample P ν)
    {L : X → E → ℝ} {domain : Set E} {D : Set F} {truth : F} {f : F → E}
    (hf : Isometry f) (hD : ∀ t ∈ D, f t ∈ domain) (ht : truth ∈ D)
    (hsep : ∀ ε > (0 : ℝ), ∃ δ > 0, Excludes P (meanGap sample L (f truth))
      (domain \ Metric.ball (f truth) ε) δ)
    (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability sample (fun x t ↦ L x (f t)) D m) :
    Consistent P m.estimate truth := by
  refine consistent_of_separated sample ht (fun ε hε ↦ ?_) m hm
  obtain ⟨δ,hδ,h⟩ := hsep ε hε
  refine ⟨δ,hδ,(excludes_preimage h f).mono (fun t ht' ↦ ⟨hD t ht'.1, fun hb ↦ ?_⟩) le_rfl⟩
  have hb' : dist (f t) (f truth) < ε := hb
  rw [hf.dist_eq] at hb'
  exact (not_lt_of_ge ht'.2) hb'

/-- Wald envelopes restrict along a chart without any new envelope. -/
theorem wald_restrict {K : Type*} [TopologicalSpace K]
    {embed : E → K} {truth : F} {L : X → E → ℝ}
    (f : F → E) (h : WaldCondition ν embed (f truth) L) :
    WaldCondition ν (embed ∘ f) truth (fun x t ↦ L x (f t)) := by
  refine ⟨h.measurable_truth,h.integrable_truth,?_⟩
  intro z hz
  obtain ⟨U,g,ho,hz,hm,hi,hb,hgap⟩ := h.separates z hz
  exact ⟨U,g,ho,hz,hm,hi,fun t ht x ↦ hb (f t) ht x,hgap⟩

/-- Block Wald envelopes also restrict, including the almost-everywhere
uniform bound on each finite-data block. -/
theorem blockWald_restrict {K : Type*} [TopologicalSpace K] {k : ℕ}
    {embed : E → K} {domain : Set E} {truth : F} {L : X → E → ℝ}
    (f : F → E) (h : BlockWaldCondition ν k embed domain (f truth) L) :
    BlockWaldCondition ν k (embed ∘ f) (f ⁻¹' domain) truth (fun x t ↦ L x (f t)) := by
  refine ⟨fun t ht ↦ h.measurable (f t) ht,h.integrable_truth,?_⟩
  intro z hz
  obtain ⟨U,g,ho,hz,hm,hi,hb,hgap⟩ := h.separates z hz
  refine ⟨U,g,ho,hz,hm,hi,?_,hgap⟩
  filter_upwards [hb] with x hx t ht
  exact hx (f t) ⟨ht.1,ht.2⟩

end Asymptotics.Held

end
