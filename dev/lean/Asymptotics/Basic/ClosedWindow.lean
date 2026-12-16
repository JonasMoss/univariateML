module

public import Asymptotics.Basic.WindowWinner
import Mathlib.Topology.Maps.Proper.Basic
import Mathlib.Topology.Algebra.Order.LiminfLimsup

set_option linter.style.header false

/-! # Compact trial windows with closed selection conditions

A closed condition on the observation and the index can encode
maximization together with additional restrictions on the selected
branch. Projecting its intersection with a closed reporting event
gives a closed event in the observation alone.

## Deviations

The two error probabilities are outer probabilities. A compact
window can miss a sample report or include extraneous limiting reports.
The bound charges each error separately.
-/

public section

open Set MeasureTheory ProbabilityTheory Filter Topology
open scoped ENNReal

namespace Asymptotics

variable {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
    {V : Type*} [MetricSpace V] {a : ℕ → Ω → V} {b : Ω' → V}
    {T E : Type*} [MetricSpace T] [CompactSpace T] [MetricSpace E]
    [MeasurableSpace E] [BorelSpace E] {R : E × T → V}
    {X : ℕ → Ω → E} {Z : Ω' → E} {ε : ℝ≥0∞}

theorem closed_window_bound {G : Set (E × T)} (hG : IsClosed G) (hR : Continuous R)
    (hX : TendstoInDistribution X atTop Z (fun _ ↦ P) Q)
    (hmax : ∀ᶠ n in atTop, P {ω | ¬ ∃ t : T, (X n ω, t) ∈ G ∧
      R (X n ω, t) = a n ω} ≤ ε)
    (hu : Q {ω | ¬ ∀ t : T, (Z ω, t) ∈ G → R (Z ω, t) = b ω} ≤ ε)
    (F : Set V) (hF : IsClosed F) :
    limsup (fun n ↦ P {ω | a n ω ∈ F}) atTop ≤ Q {ω | b ω ∈ F} + ε + ε := by
  let A := {z : E | ∃ t : T, (z, t) ∈ G ∧ R (z, t) ∈ F}
  have hA : IsClosed A := by
    have he : A = Prod.fst '' (G ∩ R ⁻¹' F) := by
      ext z
      constructor
      · rintro ⟨t, ht⟩
        exact ⟨(z, t), ht, rfl⟩
      · rintro ⟨⟨y, t⟩, ht, rfl⟩
        exact ⟨t, ht⟩
    rw [he]
    exact isClosedMap_fst_of_compactSpace _ (hG.inter (hF.preimage hR))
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

end Asymptotics

end
