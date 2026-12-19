module

public import Mathlib.Analysis.Calculus.ContDiff.Defs
public import Mathlib.MeasureTheory.Measure.Lebesgue.EqHaar
import Mathlib.MeasureTheory.Function.Jacobian

set_option linter.style.header false

/-! # Null projections of local graphs

A subset of a graph over two real coordinates projects to a null set
in three real coordinates when the defining map is locally C¹. A
countable subcover suffices even for a nonmeasurable set of solutions.

## Deviations

The dimensions are fixed at two and three. Only local containment
in the graphs is required.
-/

public section
open Set MeasureTheory Filter Topology
namespace Asymptotics

private theorem graph_image_null (f : ℝ × ℝ → ℝ × ℝ × ℝ) :
    volume (f '' {x | DifferentiableAt ℝ f x}) = 0 := by
  let D := {x | DifferentiableAt ℝ f x}
  let T := ({0} : Set ℝ) ×ˢ D
  have ht : volume T = 0 := by
    rw [Measure.volume_eq_prod, Measure.prod_prod, measure_singleton, zero_mul]
  have hd : DifferentiableOn ℝ (f ∘ Prod.snd) T := by
    intro x hx
    have hf : DifferentiableAt ℝ f x.2 := hx.2
    exact (hf.comp x differentiableAt_snd).differentiableWithinAt
  rw [Measure.volume_eq_prod ℝ (ℝ × ℝ), Measure.volume_eq_prod ℝ ℝ] at ht ⊢
  apply measure_mono_null _
    (addHaar_image_eq_zero_of_differentiableOn_of_addHaar_eq_zero _ hd ht)
  rintro _ ⟨x,hx,rfl⟩
  exact ⟨(0,x),⟨rfl,hx⟩,rfl⟩

/-- Projecting a locally C¹ graph from two to three coordinates gives
a Lebesgue null set. No measurability hypothesis on the graph is needed. -/
theorem local_graph_null {S : Set ((ℝ × ℝ) × (ℝ × ℝ × ℝ))}
    (h : ∀ p ∈ S, ∃ f : ℝ × ℝ → ℝ × ℝ × ℝ, ContDiffAt ℝ 1 f p.1 ∧
      ∀ᶠ q in 𝓝 p, q ∈ S → q.2 = f q.1) :
    volume (Prod.snd '' S) = 0 := by
  choose! f hf hg using h
  let U (p : (ℝ × ℝ) × (ℝ × ℝ × ℝ)) :=
    {q : (ℝ × ℝ) × (ℝ × ℝ × ℝ) | q.2 = f p q.1 ∧ DifferentiableAt ℝ (f p) q.1}
  have hu (p) (hp : p ∈ S) : U p ∈ 𝓝[S] p := by
    have hd := (hf p hp).eventually (by simp)
    have he := (continuous_fst.tendsto p).eventually hd
    filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds (hg p hp),
      mem_nhdsWithin_of_mem_nhds he] with q hq h₁ h₂
    exact ⟨h₁ hq,h₂.differentiableAt_one⟩
  obtain ⟨t,_,hc,ht⟩ := TopologicalSpace.countable_cover_nhdsWithin hu
  let V (p) := f p '' {x | DifferentiableAt ℝ (f p) x}
  have hv : volume (⋃ p ∈ t, V p) = 0 :=
    (measure_biUnion_null_iff hc).mpr fun p _ ↦ graph_image_null (f p)
  apply measure_mono_null _ hv
  rintro _ ⟨q,hq,rfl⟩
  obtain ⟨p,hp,hpq⟩ := mem_iUnion₂.mp (ht hq)
  exact mem_iUnion₂.mpr ⟨p,hp,q.1,hpq.2,hpq.1.symm⟩

end Asymptotics
