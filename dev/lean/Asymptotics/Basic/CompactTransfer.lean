module

public import Asymptotics.Face.BoundProbability
import Mathlib.MeasureTheory.Measure.Regular

set_option linter.style.header false

/-!
# Localizing high probability by a weakly convergent input

On a compact subset of the open limit domain, test an event along
ultrafilters that refine the high-probability filter and on which the
input converges. Inner regularity and Portmanteau make the cost of
restricting to that compact subset arbitrarily small.

## Deviations

The input space is proper. The event may depend on the whole sample,
and failure probabilities are outer measures.
-/

public section
open Filter Topology MeasureTheory Set
open scoped ENNReal

namespace Asymptotics.Face

theorem exists_limit_of_bounded {ι E : Type*} [NormedAddCommGroup E] [ProperSpace E]
    (F : Ultrafilter ι) {u : ι → E} {M : ℝ} (h : ∀ᶠ i in (F : Filter ι), ‖u i‖ ≤ M) :
    ∃ x, Tendsto u (F : Filter ι) (𝓝 x) := by
  have hm : Metric.closedBall (0 : E) M ∈ F.map u := by
    change ∀ᶠ i in (F : Filter ι), u i ∈ Metric.closedBall (0 : E) M
    simpa using h
  obtain ⟨x, -, hx⟩ := (isCompact_closedBall _ _).ultrafilter_le_nhds' _ hm
  exact ⟨x, hx⟩

/-- An event holds with high probability if it holds along every refining
ultrafilter on which the input has a limit in the open domain. -/
theorem highProbability_of_compact
    {Ω Ξ E : Type*} [MeasurableSpace Ω] [MeasurableSpace Ξ]
    {P : Measure Ω} {Q : Measure Ξ} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
    [MetricSpace E] [ProperSpace E] [MeasurableSpace E] [BorelSpace E]
    {X : ℕ → Ω → E} {Y : Ξ → E}
    (ht : TendstoInDistribution X atTop Y (fun _ ↦ P) Q) {D : Set E}
    (ho : IsOpen D) (hy : ∀ᵐ z ∂Q, Y z ∈ D) {A : ℕ × Ω → Prop}
    (h : ∀ F : Ultrafilter (ℕ × Ω), (F : Filter (ℕ × Ω)) ≤ highProbability P →
      ∀ x ∈ D, Tendsto (fun i : ℕ × Ω ↦ X i.1 i.2) (F : Filter (ℕ × Ω)) (𝓝 x) →
      ∀ᶠ i in (F : Filter (ℕ × Ω)), A i) :
    ∀ᶠ i in highProbability P, A i := by
  rw [highProbability_iff]
  refine tendsto_order.2 ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le, ?_⟩
  intro ε hε
  have he : 0 < ε / 2 := ENNReal.div_pos_iff.mpr ⟨hε.ne', by simp⟩
  obtain ⟨K, hKD, hK, hs⟩ := ho.measurableSet.exists_isCompact_sdiff_lt
    (measure_ne_top (Q.map Y) D) he.ne'
  obtain ⟨L, hL, -, hKL, hLD⟩ := exists_compact_closed_between hK ho hKD
  have hevent : ∀ᶠ i in highProbability P, X i.1 i.2 ∈ L → A i := by
    apply mem_iff_ultrafilter.mpr
    intro F hF
    change ∀ᶠ i in (F : Filter (ℕ × Ω)), X i.1 i.2 ∈ L → A i
    rcases F.em (fun i ↦ X i.1 i.2 ∈ L) with hmem|hnot
    · obtain ⟨x, hx, hx'⟩ := hL.ultrafilter_le_nhds' (F.map (fun i : ℕ × Ω ↦ X i.1 i.2)) hmem
      exact (h F hF x (hLD hx) hx').mono fun _ hi _ ↦ hi
    · exact hnot.mono fun _ hi hm ↦ (hi hm).elim
  let C := (interior L)ᶜ
  have hc : IsClosed C := isOpen_interior.isClosed_compl
  have hy' : ∀ᵐ x ∂Q.map Y, x ∈ D :=
    (ae_map_iff ht.aemeasurable_limit ho.measurableSet).mpr hy
  have hsmall : (Q.map Y) C < ε / 2 := by
    refine lt_of_le_of_lt (measure_mono_ae ?_) hs
    filter_upwards [hy'] with x hx hxc
    exact ⟨hx, fun hxk ↦ hxc (hKL hxk)⟩
  have hlim := ProbabilityMeasure.limsup_measure_closed_le_of_tendsto ht.tendsto hc
  have hb := eventually_lt_of_limsup_lt (hlim.trans_lt hsmall)
    (show atTop.IsBoundedUnder (· ≤ ·) (fun n ↦ (P.map (X n)) C) from
      ⟨⊤, Eventually.of_forall fun _ ↦ le_top⟩)
  filter_upwards [hb, (highProbability_iff.mp hevent).eventually (Iio_mem_nhds he)]
    with n hn hn'
  change (P.map (X n)) C < ε / 2 at hn
  rw [Measure.map_apply_of_aemeasurable (ht.forall_aemeasurable n) hc.measurableSet] at hn
  refine lt_of_le_of_lt (le_trans (measure_mono ?_) (measure_union_le _ _))
    ((ENNReal.add_lt_add hn hn').trans_le (ENNReal.add_halves ε).le)
  intro ω hω
  by_cases hw : X n ω ∈ interior L
  · exact Or.inr fun hgood ↦ hω (hgood (interior_subset hw))
  · exact Or.inl hw

end Asymptotics.Face
end
