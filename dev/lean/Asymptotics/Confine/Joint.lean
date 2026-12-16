module

public import Asymptotics.Confine.Basic
public import Asymptotics.Basic.ExtendedArgmax
import Mathlib.Topology.GDelta.MetrizableSpace
import Mathlib.Topology.Instances.EReal.Lemmas

set_option linter.style.header false

/-! # Measurable local suprema for upper semicontinuous densities

Intersecting a compact trial set with an open neighborhood gives
a countable union of compact sets. The supremum over each compact
piece is upper semicontinuous by the half-Berge theorem.

## Deviations

The supremum takes values in the extended reals, including bottom
when the intersection is empty. No maximizer is required there.
-/

public section

open Set MeasureTheory
namespace Asymptotics

variable {X : Type*} [TopologicalSpace X] [MeasurableSpace X] [OpensMeasurableSpace X]

/-- The extended supremum over a relatively open part of a compact
trial set is measurable in the observation. -/
theorem measurable_sup_of_joint_usc {Θ : Type*} [MetricSpace Θ] {A : Set Θ}
    {F : X → Θ → ℝ} (hA : IsCompact A)
    (h : UpperSemicontinuousOn (Function.uncurry F) (univ ×ˢ A))
    (U : Set Θ) (hU : IsOpen U) :
    Measurable (fun x ↦ ⨆ θ : (A ∩ U : Set Θ), (F x θ : EReal)) := by
  obtain ⟨V, ho, hv⟩ := hU.isClosed_compl.isGδ.eq_iInter_nat
  let K (n : ℕ) := A ∩ (V n)ᶜ
  have hk (n) : IsCompact (K n) := hA.inter_right (ho n).isClosed_compl
  have hcover : A ∩ U = ⋃ n, K n := by
    unfold K
    rw [← inter_iUnion, ← compl_iInter, ← hv, compl_compl]
  let G := fun x θ ↦ (F x θ : EReal)
  have hu : UpperSemicontinuousOn (Function.uncurry G) (univ ×ˢ A) :=
    continuous_coe_real_ereal.comp_upperSemicontinuousOn h
      (fun _ _ hle ↦ EReal.coe_le_coe_iff.mpr hle)
  let f (n : ℕ) := erealCorrespondenceSup (fun _ : X ↦ K n) G
  have hm (n) : Measurable (f n) :=
    (upperSemicontinuous_erealCorrespondenceSup_of_upperSemicontinuousOn
      (Γ := fun _ : X ↦ K n) (F := G) (fun _ ↦ hk n) UpperHemicontinuous.const
      (hu.mono fun _ hy ↦ ⟨trivial, hy.1⟩)).measurable
  have heq : (fun x ↦ ⨆ θ : (A ∩ U : Set Θ), (F x θ : EReal)) = fun x ↦ ⨆ n, f n x := by
    funext x
    rw [hcover]
    simp only [f, G, erealCorrespondenceSup, iSup_subtype, iSup_iUnion]
  rw [heq]
  exact Measurable.iSup hm

/-- For joint upper semicontinuity on a compact alternative, all needed
measurability follows automatically. Only the truth section is separate. -/
theorem compact_excludes_of_joint_usc {Θ Ω : Type*} [MetricSpace Θ] [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} (s : IIDSample P ν)
    {F : X → Θ → ℝ} {A : Set Θ} {truth : Θ} {g : X → ℝ}
    (hA : IsCompact A) (hne : truth ∉ A)
    (ht : Measurable (fun x ↦ F x truth)) (hti : Integrable (fun x ↦ F x truth) ν)
    (hu : UpperSemicontinuousOn (Function.uncurry F) (univ ×ˢ A))
    (hi : ∀ z ∈ A, Integrable (fun x ↦ F x z) ν)
    (hg : Integrable g ν) (hb : ∀ᵐ x ∂ν, ∀ z ∈ A, F x z ≤ g x)
    (hgap : ∀ z ∈ A, (∫ x, F x z ∂ν) < ∫ x, F x truth ∂ν) :
    ∃ δ > 0, Excludes P (meanGap s F truth) A δ := by
  refine compact_excludes_of_usc s hA Subset.rfl hne ht hti ?_ hi ?_
    (measurable_sup_of_joint_usc hA hu) ?_ (fun z hz _ ↦ hgap z hz)
  · intro z hz
    exact (upperSemicontinuousOn_univ_iff.mp (hu.comp (g := fun x ↦ (x,z))
      (by fun_prop) (fun _ _ ↦ ⟨mem_univ _, hz⟩))).measurable
  · intro x
    exact hu.comp (g := fun z ↦ (x,z)) (by fun_prop) (fun _ hz ↦ ⟨mem_univ _, hz⟩)
  · intro z _
    refine ⟨univ, g, isOpen_univ, mem_univ _, hg, ?_⟩
    filter_upwards [hb] with x hx y hy
    exact hx y hy.1

end Asymptotics
