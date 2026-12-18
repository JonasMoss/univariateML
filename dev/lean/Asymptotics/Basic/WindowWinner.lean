module

public import Asymptotics.Basic.Limit
public import Mathlib.MeasureTheory.Constructions.BorelSpace.ContinuousMap
public import Mathlib.Topology.ContinuousMap.Compact
public import Mathlib.Topology.ContinuousMap.SecondCountableSpace
import Mathlib.Topology.Maps.Proper.Basic
import Mathlib.Topology.Algebra.Order.LiminfLimsup

set_option linter.style.header false

/-! # Convergence of reports from compact maximization

A field and side data converge jointly. To bound the probability of a
closed set of reported values, project the closed set of triples for which
some maximizing index produces such a value. Compactness of the index
space makes this projection closed. In the limit all maximizers need
agree only on their reports.

The bound incurs two errors. In the sample, a report may fail to occur
among the winners on the compact window. In the limit, some window
winners may report a different value from the global one. When both
errors vanish, `compact_winner_report` is the argmax continuous mapping
theorem; when they are only small, `winner_of_windows` passes from
compact windows to global reports.

## Deviations

The report must be continuous in the side data and the index. No choice
of a measurable index is needed, and there is no requirement of almost
sure uniqueness on each window. The window, criterion space and coupling
of the limiting field with the global report can all be chosen afresh for
each error tolerance.
-/

public section

open Set MeasureTheory ProbabilityTheory Filter Topology
open scoped ENNReal

namespace Asymptotics

variable {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
    {V : Type*} [MetricSpace V] {a : ℕ → Ω → V} {b : Ω' → V}

section Window

variable {T E : Type*} [MetricSpace T] [CompactSpace T] [MetricSpace E]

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

variable [MeasurableSpace E] [BorelSpace E] {R : E × T → V}
    {X : ℕ → Ω → E × C(T, ℝ)} {Z : Ω' → E × C(T, ℝ)} {ε : ℝ≥0∞}

theorem compact_winner_bound (hR : Continuous R)
    (hX : TendstoInDistribution X atTop Z (fun _ ↦ P) Q)
    (hmax : ∀ᶠ n in atTop, P {ω | ¬ ∃ t : T, IsMaxOn (X n ω).2 univ t ∧
      R ((X n ω).1, t) = a n ω} ≤ ε)
    (hu : Q {ω | ¬ ∀ t : T, IsMaxOn (Z ω).2 univ t → R ((Z ω).1, t) = b ω} ≤ ε)
    (F : Set V) (hF : IsClosed F) :
    limsup (fun n ↦ P {ω | a n ω ∈ F}) atTop ≤ Q {ω | b ω ∈ F} + ε + ε := by
  let A : Set (E × C(T, ℝ)) := {z | ∃ t : T, IsMaxOn z.2 univ t ∧ R (z.1, t) ∈ F}
  have hA : IsClosed A := isClosed_winner_report hR hF
  have hlim : (Q.map Z) A ≤ Q {ω | b ω ∈ F} + ε := by
    rw [Measure.map_apply_of_aemeasurable hX.aemeasurable_limit hA.measurableSet]
    refine le_trans ?_ (add_le_add le_rfl hu)
    refine (measure_mono ?_).trans (measure_union_le _ _)
    rintro ω ⟨t, ht, htF⟩
    refine or_iff_not_imp_left.mpr fun hno hall ↦ hno ?_
    change b ω ∈ F
    rwa [← hall t ht]
  have hs : ∀ᶠ n in atTop, P {ω | a n ω ∈ F} ≤ (P.map (X n)) A + ε := by
    filter_upwards [hmax] with n hn
    rw [Measure.map_apply_of_aemeasurable (hX.forall_aemeasurable n) hA.measurableSet]
    refine le_trans ?_ (add_le_add le_rfl hn)
    refine (measure_mono ?_).trans (measure_union_le _ _)
    intro ω hω
    apply or_iff_not_imp_left.mpr
    rintro hno ⟨t, ht, he⟩
    exact hno ⟨t, ht, he.symm ▸ (show a n ω ∈ F from hω)⟩
  have h := limsup_le_limsup hs
  rw [limsup_add_const _ _ _ (by isBoundedDefault) (by isBoundedDefault)] at h
  have hp := ProbabilityMeasure.limsup_measure_closed_le_of_tendsto hX.tendsto hA
  exact h.trans (add_le_add (hp.trans hlim) le_rfl)

end Window

theorem winner_of_windows [MeasurableSpace V] [BorelSpace V]
    (ha : ∀ n, AEMeasurable (a n) P) (hb : AEMeasurable b Q)
    (happrox : ∀ ε : ℝ≥0∞, 0 < ε → ∀ F : Set V, IsClosed F →
      limsup (fun n ↦ P {ω | a n ω ∈ F}) atTop ≤ Q {ω | b ω ∈ F} + ε + ε) :
    TendstoInDistribution a atTop b (fun _ ↦ P) Q := by
  refine ⟨ha, hb, ?_⟩
  apply tendsto_of_forall_isClosed_limsup_le'
  intro F hF
  change limsup (fun n ↦ (P.map (a n)) F) atTop ≤ (Q.map b) F
  simp_rw [Measure.map_apply_of_aemeasurable hb hF.measurableSet,
    fun n ↦ Measure.map_apply_of_aemeasurable (ha n) hF.measurableSet]
  apply ENNReal.le_of_forall_pos_le_add
  intro η hη _
  have he : 0 < (η : ℝ≥0∞) / 2 := ENNReal.div_pos (by exact_mod_cast hη.ne') (by norm_num)
  have h := happrox _ he F hF
  rw [add_assoc, ENNReal.add_halves] at h
  exact h

/-- **Argmax continuous mapping with reports.** The finite sample
report must come from an exact maximizer outside an event of vanishing
probability; in the limit all maximizers must agree on their report. -/
theorem compact_winner_report [MeasurableSpace V] [BorelSpace V] {T E : Type*} [MetricSpace T]
    [CompactSpace T] [MetricSpace E] [MeasurableSpace E] [BorelSpace E] {R : E × T → V}
    {X : ℕ → Ω → E × C(T, ℝ)} {Z : Ω' → E × C(T, ℝ)}
    (hR : Continuous R) (hX : TendstoInDistribution X atTop Z (fun _ ↦ P) Q)
    (ha : ∀ n, AEMeasurable (a n) P) (hb : AEMeasurable b Q)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ ∃ t : T, IsMaxOn (X n ω).2 univ t ∧
      R ((X n ω).1, t) = a n ω}) atTop (𝓝 0))
    (hu : ∀ᵐ ω ∂Q, ∀ t : T, IsMaxOn (Z ω).2 univ t → R ((Z ω).1, t) = b ω) :
    TendstoInDistribution a atTop b (fun _ ↦ P) Q :=
  winner_of_windows ha hb fun ε hε F hF ↦ compact_winner_bound hR hX
    (ENNReal.tendsto_nhds_zero.mp hmax ε hε) ((ae_iff.mp hu).trans_le zero_le) F hF

end Asymptotics

end
