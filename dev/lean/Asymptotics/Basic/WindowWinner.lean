module

public import Asymptotics.Basic.CompactWinner
import Mathlib.Topology.Algebra.Order.LiminfLimsup

set_option linter.style.header false

/-! # Passing from compact windows to global reports

The closed projection bound incurs two errors. In the sample, a global
report may fail to occur among the winners on the window. In the limit,
some window winners may report a different value from the global one.
The two events need only have small probability at the chosen window.

## Deviations

There is no requirement of almost sure uniqueness on each window. The
window, criterion space and coupling of the limiting field with the global
report can all be chosen afresh for each error tolerance.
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
    [MeasurableSpace E] [BorelSpace E] {R : E × T → V}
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

/-- The window can carry any copy of the global limit report with the correct law. -/
theorem compact_winner_bound_of_law [MeasurableSpace V] [BorelSpace V]
    {Ω₀ : Type*} [MeasurableSpace Ω₀] {Q₀ : Measure Ω₀} {b₀ : Ω₀ → V}
    (hR : Continuous R) (hX : TendstoInDistribution X atTop Z (fun _ ↦ P) Q)
    (hb : HasLaw b (Q₀.map b₀) Q) (hb₀ : AEMeasurable b₀ Q₀)
    (hmax : ∀ᶠ n in atTop, P {ω | ¬ ∃ t : T, IsMaxOn (X n ω).2 univ t ∧
      R ((X n ω).1, t) = a n ω} ≤ ε)
    (hu : Q {ω | ¬ ∀ t : T, IsMaxOn (Z ω).2 univ t → R ((Z ω).1, t) = b ω} ≤ ε)
    (F : Set V) (hF : IsClosed F) :
    limsup (fun n ↦ P {ω | a n ω ∈ F}) atTop ≤ Q₀ {ω | b₀ ω ∈ F} + ε + ε := by
  have he : Q {ω | b ω ∈ F} = Q₀ {ω | b₀ ω ∈ F} :=
    (hb.measure_eq (p := fun x ↦ x ∈ F) hF.measurableSet).trans
      (Measure.map_apply_of_aemeasurable hb₀ hF.measurableSet)
  rw [← he]
  exact compact_winner_bound hR hX hmax hu F hF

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

end Asymptotics

end
