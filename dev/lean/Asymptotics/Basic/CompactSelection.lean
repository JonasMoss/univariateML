module

public import Asymptotics.Basic.Empirical

set_option linter.style.header false

/-! # Transfer compact-window selection to convergence in probability

The selected trials need only stay in a window indexed by a compact set
with high probability. Conditional on this and successful optimization,
the report approaches its target pathwise. No measurable correspondence
for the set of maximizing trials is needed.

## Deviations

The two reports are measurable. The localization and optimization
conditions use outer probabilities and may fail on nonmeasurable sets.
The window map may for instance add an isolated hard candidate to a
compact set of smooth candidates.
-/

public section
open Set Filter Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics.CompactSelection

theorem in_measure {Ω X E : Type*} [MeasurableSpace Ω] [TopologicalSpace X]
    [MetricSpace E] [MeasurableSpace E] [BorelSpace E] [SecondCountableTopology E]
    {P : Measure Ω} [IsFiniteMeasure P] {Y : ℕ → Ω → E} {Z : Ω → E}
    {z : ℕ → Ω → X} {window : Set X → Set X} {D : ℕ → Ω → Prop} {S : Set X}
    (hY : ∀ n, Measurable (Y n)) (hZ : Measurable Z)
    (ht : ∀ η : ℝ≥0∞, 0 < η → ∃ K : Set X, IsCompact K ∧ K ⊆ S ∧
      ∀ᶠ n in atTop, P {ω | ¬ (z n ω ∈ window K ∧ D n ω)} < η)
    (hp : ∀ᵐ ω ∂P, ∀ K : Set X, IsCompact K → K ⊆ S →
      ∀ U ∈ 𝓝 (Z ω), ∀ᶠ n in atTop, z n ω ∈ window K → D n ω → Y n ω ∈ U) :
    TendstoInMeasure P Y atTop Z := by
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  refine tendsto_order.mpr ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le bot_le, ?_⟩
  intro η hη
  obtain ⟨δ,hδ,hlt⟩ := exists_between hη
  obtain ⟨K,hk,hsub,hk'⟩ := ht δ hδ
  let bad (n : ℕ) := {ω | ¬ (z n ω ∈ window K ∧ D n ω)}
  let G (n : ℕ) := toMeasurable P (bad n) ∪ {ω | dist (Y n ω) (Z ω) < ε}
  have hm (n : ℕ) : MeasurableSet (G n) :=
    (measurableSet_toMeasurable _ _).union (measurableSet_lt ((hY n).dist hZ) measurable_const)
  have he : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
    filter_upwards [hp] with ω hω
    filter_upwards [hω K hk hsub _ (Metric.ball_mem_nhds _ hε)] with n hn
    by_cases h : z n ω ∈ window K ∧ D n ω
    · exact Or.inr (hn h.1 h.2)
    · exact Or.inl (subset_toMeasurable P (bad n) h)
  have hlim := (tendsto_measure_compl_of_ae_eventually hm he).add_const δ
  rw [zero_add] at hlim
  filter_upwards [hlim.eventually (gt_mem_nhds hlt), hk'] with n hn hn'
  have hbound := measure_union_le (μ := P) (G n)ᶜ (toMeasurable P (bad n))
  rw [measure_toMeasurable] at hbound
  refine lt_of_le_of_lt (le_trans (measure_mono ?_) hbound)
    ((add_le_add le_rfl hn'.le).trans_lt hn)
  intro ω hω
  by_cases hb : ω ∈ toMeasurable P (bad n)
  · exact Or.inr hb
  · change ε ≤ dist (Y n ω) (Z ω) at hω
    exact Or.inl fun h ↦ not_lt_of_ge hω (h.resolve_left hb)

end Asymptotics.CompactSelection
