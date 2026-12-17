module

public import Asymptotics.Basic.ExtendedArgmax
import Mathlib.Topology.Instances.EReal.Lemmas
import Mathlib.Tactic

set_option linter.style.header false

/-! # Measurable choices on a sigma-compact relation

Optimize the negative distance between the queried datum and the first
coordinate of a pair in the relation. On the projection this optimum is
attained at zero distance. This allows arbitrary ties and data-dependent
domains, including strict support constraints.

## Deviations

Outside the first projection the returned choice is arbitrary. Sigma
compactness applies to the joint graph, not just its individual fibers.
-/

public section
open Set MeasureTheory

namespace Asymptotics.SigmaCompactSelection

variable {X A : Type*} [MetricSpace X] [PolishSpace X] [MeasurableSpace X] [BorelSpace X]
    [TopologicalSpace A] [PolishSpace A] [MeasurableSpace A] [BorelSpace A]

theorem selector [Nonempty A] {S : Set (X × A)} (hs : IsSigmaCompact S) :
    ∃ f : X → A, Measurable f ∧ ∀ x, (∃ a, (x, a) ∈ S) → (x, f x) ∈ S := by
  rcases S.eq_empty_or_nonempty with h | h
  · obtain ⟨a⟩ := ‹Nonempty A›
    exact ⟨fun _ ↦ a, measurable_const, by simp [h]⟩
  let F (x : X) (z : X × A) : EReal := ↑(-dist x z.1)
  have hc : Continuous (Function.uncurry F) :=
    continuous_coe_real_ereal.comp (continuous_fst.dist continuous_snd.fst).neg
  obtain ⟨g, hg, ho⟩ := exists_measurable_argmax_when_attained hs h (F := F)
    (fun _ _ _ _ ↦ hc.continuousOn.upperSemicontinuousOn)
  refine ⟨fun x ↦ (g x).2, hg.snd, ?_⟩
  rintro x ⟨a, ha⟩
  have hm : IsMaxOn (F x) S (x, a) := by
    intro z _
    exact EReal.coe_le_coe_iff.mpr (neg_le_neg (by simp))
  have he := (ho x).2 ⟨_, ha, hm⟩ ha
  change ((-dist x x : ℝ) : EReal) ≤ ↑(-dist x (g x).1) at he
  rw [EReal.coe_le_coe_iff, neg_le_neg_iff, dist_self] at he
  have hx := dist_eq_zero.mp (le_antisymm he dist_nonneg)
  exact (show (x, (g x).2) = g x from Prod.ext hx rfl).symm ▸ (ho x).1

omit [PolishSpace X] [MeasurableSpace A] [BorelSpace A] [PolishSpace A] in
theorem measurable_projection {S : Set (X × A)} (hs : IsSigmaCompact S) :
    MeasurableSet {x | ∃ a, (x, a) ∈ S} := by
  have he : {x | ∃ a, (x, a) ∈ S} = Prod.fst '' S := by
    ext x
    constructor
    · rintro ⟨a, ha⟩
      exact ⟨_, ha, rfl⟩
    · rintro ⟨⟨x, a⟩, ha, rfl⟩
      exact ⟨a, ha⟩
  obtain ⟨K, hK, hU⟩ := hs.image continuous_fst
  rw [he, ← hU]
  exact MeasurableSet.iUnion (fun i ↦ (hK i).isClosed.measurableSet)

/-- A trial in an open domain must dominate every fixed competitor. -/
theorem dominance {Z I : Type*} [TopologicalSpace Z] [LocallyCompactSpace Z]
    [SecondCountableTopology Z] {D : Set Z} (ho : IsOpen D) {F : Z → ℝ}
    (hc : ContinuousOn F D) (G : I → Z → ℝ) (hg : ∀ i, ContinuousOn (G i) D) :
    IsSigmaCompact {z | z ∈ D ∧ ∀ i, G i z ≤ F z} := by
  let _ := ho.isLocallyClosed.locallyCompactSpace
  let S : Set D := {z | ∀ i, G i z.val ≤ F z.val}
  have hs : IsClosed S := by
    unfold S
    rw [ofPred_forall]
    exact isClosed_iInter fun i ↦ isClosed_le (hg i).domRestrict hc.domRestrict
  have hσ := (isSigmaCompact_univ.of_isClosed_subset hs (subset_univ _)).image
    continuous_subtype_val
  have he : Subtype.val '' S = {z | z ∈ D ∧ ∀ i, G i z ≤ F z} := by
    ext z
    constructor
    · rintro ⟨x, hx, rfl⟩
      exact ⟨x.property, hx⟩
    · rintro ⟨hz, he⟩
      exact ⟨⟨z, hz⟩, he, rfl⟩
  rwa [he] at hσ

end Asymptotics.SigmaCompactSelection
