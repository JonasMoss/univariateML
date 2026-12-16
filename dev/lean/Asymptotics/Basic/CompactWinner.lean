module

public import Asymptotics.Basic.Limit
public import Mathlib.MeasureTheory.Constructions.BorelSpace.ContinuousMap
public import Mathlib.Topology.ContinuousMap.Compact
public import Mathlib.Topology.ContinuousMap.SecondCountableSpace
import Mathlib.Topology.Maps.Proper.Basic

set_option linter.style.header false

/-! # Convergence of reports from compact maximization

A field and side data converge jointly. To bound the probability of a
closed set of reported values, project the closed set of triples for which
some maximizing index produces such a value. Compactness of the index
space makes this projection closed. In the limit all maximizers need
agree only on their reports.

## Deviations

The report must be continuous in the side data and the index. The
finite sample report must come from an exact maximizer outside an event
of vanishing probability. No choice of a measurable index is needed.
-/

public section

open Set MeasureTheory Filter Topology

namespace Asymptotics

variable {T E V : Type*} [MetricSpace T] [CompactSpace T] [MetricSpace E] [MetricSpace V]

theorem isClosed_winner_report {R : E × T → V} (hR : Continuous R)
    {F : Set V} (hF : IsClosed F) :
    IsClosed {z : E × C(T, ℝ) | ∃ t : T, IsMaxOn z.2 univ t ∧ R (z.1, t) ∈ F} := by
  let B : Set ((E × C(T, ℝ)) × T) := {z | IsMaxOn z.1.2 univ z.2 ∧ R (z.1.1, z.2) ∈ F}
  have hB : IsClosed B := by
    have he : B = (⋂ t : T, {z : (E × C(T, ℝ)) × T | z.1.2 t ≤ z.1.2 z.2}) ∩
        (fun z : (E × C(T, ℝ)) × T ↦ R (z.1.1, z.2)) ⁻¹' F := by
      ext z
      simp [B, isMaxOn_iff]
    rw [he]
    refine (isClosed_iInter fun t ↦ isClosed_le
      ((continuous_eval_const t).comp continuous_fst.snd)
      (continuous_eval.comp (continuous_fst.snd.prodMk continuous_snd))).inter ?_
    exact hF.preimage (hR.comp (continuous_fst.fst.prodMk continuous_snd))
  have he : {z : E × C(T, ℝ) | ∃ t : T, IsMaxOn z.2 univ t ∧ R (z.1, t) ∈ F} =
      Prod.fst '' B := by
    ext z
    constructor
    · rintro ⟨t, ht⟩
      exact ⟨(z, t), ht, rfl⟩
    · rintro ⟨⟨z, t⟩, ht, rfl⟩
      exact ⟨t, ht⟩
  rw [he]
  exact isClosedMap_fst_of_compactSpace B hB

variable [MeasurableSpace E] [BorelSpace E] [MeasurableSpace V] [BorelSpace V]
    {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
    {X : ℕ → Ω → E × C(T, ℝ)} {Z : Ω' → E × C(T, ℝ)}

theorem compact_winner_report {a : ℕ → Ω → V} {b : Ω' → V} {R : E × T → V}
    (hR : Continuous R) (hX : TendstoInDistribution X atTop Z (fun _ ↦ P) Q)
    (ha : ∀ n, AEMeasurable (a n) P) (hb : AEMeasurable b Q)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ ∃ t : T, IsMaxOn (X n ω).2 univ t ∧
      R ((X n ω).1, t) = a n ω}) atTop (𝓝 0))
    (hu : ∀ᵐ ω ∂Q, ∀ t : T, IsMaxOn (Z ω).2 univ t → R ((Z ω).1, t) = b ω) :
    TendstoInDistribution a atTop b (fun _ ↦ P) Q := by
  refine ⟨ha, hb, ?_⟩
  apply tendsto_of_forall_isClosed_limsup_le'
  intro F hF
  let A : Set (E × C(T, ℝ)) := {z | ∃ t : T, IsMaxOn z.2 univ t ∧ R (z.1, t) ∈ F}
  let bad (n : ℕ) := {ω | ¬ ∃ t : T, IsMaxOn (X n ω).2 univ t ∧ R ((X n ω).1, t) = a n ω}
  have hA : IsClosed A := isClosed_winner_report hR hF
  have hlim : (Q.map Z) A ≤ (Q.map b) F := by
    rw [Measure.map_apply_of_aemeasurable hX.aemeasurable_limit hA.measurableSet,
      Measure.map_apply_of_aemeasurable hb hF.measurableSet]
    apply measure_mono_ae
    filter_upwards [hu] with ω hω
    rintro ⟨t, ht, hmem⟩
    change b ω ∈ F
    rwa [← hω t ht]
  have hineq (n : ℕ) : (P.map (a n)) F ≤ (P.map (X n)) A + P (bad n) := by
    rw [Measure.map_apply_of_aemeasurable (ha n) hF.measurableSet,
      Measure.map_apply_of_aemeasurable (hX.forall_aemeasurable n) hA.measurableSet]
    refine (measure_mono (t := X n ⁻¹' A ∪ bad n) ?_).trans (measure_union_le _ _)
    intro ω hω
    by_cases h : ∃ t : T, IsMaxOn (X n ω).2 univ t ∧ R ((X n ω).1, t) = a n ω
    · obtain ⟨t, ht, he⟩ := h
      exact Or.inl ⟨t, ht, he.symm ▸ (show a n ω ∈ F from hω)⟩
    · exact Or.inr h
  have H := limsup_le_limsup (f := atTop) (Eventually.of_forall hineq)
  change _ ≤ limsup ((fun n ↦ (P.map (X n)) A) + (fun n ↦ P (bad n))) atTop at H
  rw [ENNReal.limsup_add_of_right_tendsto_zero hmax] at H
  exact H.trans ((ProbabilityMeasure.limsup_measure_closed_le_of_tendsto hX.tendsto hA).trans hlim)

variable [MeasurableSpace T] [BorelSpace T]

theorem compact_winner {a : ℕ → Ω → T} {b : Ω' → T}
    (hX : TendstoInDistribution X atTop Z (fun _ ↦ P) Q)
    (ha : ∀ n, AEMeasurable (a n) P) (hb : AEMeasurable b Q)
    (hmax : ∀ n, ∀ᵐ ω ∂P, IsMaxOn (X n ω).2 univ (a n ω))
    (hu : ∀ᵐ ω ∂Q, ∀ t : T, IsMaxOn (Z ω).2 univ t → t = b ω) :
    TendstoInDistribution (fun n ω ↦ ((X n ω).1, a n ω)) atTop
      (fun ω ↦ ((Z ω).1, b ω)) (fun _ ↦ P) Q := by
  apply compact_winner_report (R := id) continuous_id hX
    (fun n ↦ (measurable_fst.comp_aemeasurable (hX.forall_aemeasurable n)).prodMk (ha n))
    ((measurable_fst.comp_aemeasurable hX.aemeasurable_limit).prodMk hb)
  · refine tendsto_const_nhds.congr' (Eventually.of_forall fun n ↦ ?_)
    apply Eq.symm
    apply ae_iff.mp
    filter_upwards [hmax n] with ω hω
    exact ⟨a n ω, hω, rfl⟩
  · filter_upwards [hu] with ω hω t ht
    rw [hω t ht]
    rfl

end Asymptotics

end
