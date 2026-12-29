module

public import UnivariateML.Generic.AEContactBase
public import Mathlib.Topology.LocallyClosed
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Measurability of strict likelihood comparisons at support contacts

Each observation may occupy any of countably many locally closed pieces,
including lower-dimensional endpoint strata. On each joint piece a strict
comparison gives a relatively open set. Its projection is σ-compact and
therefore Borel measurable.
-/

public section
open Set Topology MeasureTheory
namespace UnivariateML.AEContact

private theorem locallyClosed_all {X α : Type} [TopologicalSpace X] [Finite α]
    {F : α → Set X} (h : ∀ i, IsLocallyClosed (F i)) :
    IsLocallyClosed {x | ∀ i, x ∈ F i} := by
  choose O Z hO hZ he using h
  refine ⟨⋂ i, O i, ⋂ i, Z i, isOpen_iInter_of_finite hO, isClosed_iInter hZ, ?_⟩
  ext x
  simp [he, forall_and]

theorem measurable_height {P : Type} [TopologicalSpace P] [LocallyCompactSpace P]
    [SecondCountableTopology P] [T2Space P] {n : ℕ} {ι : Type} [Countable ι]
    {D : Set P} {f : ℝ → P → ℝ} (hD : IsLocallyClosed D)
    (U : ι → Set (P × ℝ)) (hU : ∀ j, IsLocallyClosed (U j))
    (hpos : ∀ p ∈ D, ∀ x, 0 < f x p ↔ ∃ j, (p,x) ∈ U j)
    (hc : ∀ j, ContinuousOn (fun z : P × ℝ ↦ Real.log (f z.2 z.1)) (U j))
    (w : Fin n → ℕ) {g : Sample n → ℝ} (hg : Continuous g) :
    MeasurableSet {x | ∃ p, Valid f D x p ∧ g x < total f w x p} := by
  let E (j : Fin n → ι) : Set (P × Sample n) :=
    {z | z.1 ∈ D ∧ ∀ i, (z.1,z.2 i) ∈ U (j i)}
  let T (j : Fin n → ι) : Set (E j) :=
    {z | g z.val.2 < total f w z.val.2 z.val.1}
  have he : {x | ∃ p, Valid f D x p ∧ g x < total f w x p} =
      ⋃ j, (fun z : E j ↦ z.val.2) '' T j := by
    ext x
    constructor
    · rintro ⟨p,⟨hp,h⟩,ht⟩
      choose j hj using fun i ↦ (hpos p hp (x i)).mp (h i)
      exact mem_iUnion.mpr ⟨j,⟨(p,x),hp,hj⟩,ht,rfl⟩
    · intro hx
      obtain ⟨j,⟨⟨p,y⟩,hp,h⟩,ht,rfl⟩ := mem_iUnion.mp hx
      exact ⟨p,⟨hp,fun i ↦ (hpos p hp (y i)).mpr ⟨j i,h i⟩⟩,ht⟩
  rw [he]
  apply MeasurableSet.iUnion
  intro j
  have hE : IsLocallyClosed (E j) := by
    let F (i : Fin n) := (fun z : P × Sample n ↦ (z.1,z.2 i)) ⁻¹' U (j i)
    have hF := locallyClosed_all (F := F) fun i ↦ (hU (j i)).preimage (by fun_prop)
    exact (hD.preimage (f := fun z : P × Sample n ↦ z.1) continuous_fst).inter hF
  have hT : IsOpen (T j) := by
    apply isOpen_lt (hg.comp (continuous_snd.comp continuous_subtype_val))
    unfold total
    apply continuous_finsetSum
    intro i _
    refine continuous_const.mul ?_
    let A (z : E j) : P × ℝ := (z.val.1,z.val.2 i)
    have hA : Continuous A := by unfold A; fun_prop
    exact (hc (j i)).comp_continuous hA (fun z ↦ z.property.2 i)
  have : LocallyCompactSpace (E j) := hE.locallyCompactSpace
  have : LocallyCompactSpace (T j) := hT.isLocallyClosed.locallyCompactSpace
  have hσ : IsSigmaCompact (T j) := isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  obtain ⟨K,hK,hUnion⟩ := hσ.image (f := fun z : E j ↦ z.val.2) (continuous_snd.comp continuous_subtype_val)
  rw [← hUnion]
  exact MeasurableSet.iUnion fun i ↦ (hK i).measurableSet

end UnivariateML.AEContact
