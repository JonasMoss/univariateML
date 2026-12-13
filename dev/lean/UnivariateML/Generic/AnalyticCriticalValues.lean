module

public import UnivariateML.Generic.AnalyticJet
public import UnivariateML.Generic.AnalyticZeroChart
public import Mathlib.Analysis.Real.Cardinality
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Countably many critical values of real analytic scalar functions

At a nonflat critical point, the last vanishing derivative cuts out a
regular hypersurface containing the stratum of that order. Restrict the
function to its local charts and induct on dimension. Second countability
makes a countable collection of charts sufficient at each order.
-/

@[expose] public section

namespace UnivariateML.AnalyticCriticalValues

open Set Filter Topology TopologicalSpace

variable {E : Type} [NormedAddCommGroup E] [NormedSpace ℝ E] [FiniteDimensional ℝ E]

private theorem local_countable (f : E → ℝ) (s : Set E)
    (h : ∀ x ∈ s, ∃ V : Set ℝ, V.Countable ∧ ∀ᶠ y in 𝓝 x, y ∈ s → f y ∈ V) :
    (f '' s).Countable := by
  classical
  have hall (x : E) : ∃ V : Set ℝ, V.Countable ∧ (x ∈ s → f ⁻¹' V ∈ 𝓝[s] x) := by
    by_cases hx : x ∈ s
    · obtain ⟨V,hV,hy⟩ := h x hx
      exact ⟨V,hV,fun _ ↦ mem_nhdsWithin_iff_eventually.mpr hy⟩
    · exact ⟨∅,countable_empty,fun hs ↦ (hx hs).elim⟩
  choose V hc hn using hall
  obtain ⟨t,_,ht,hcover⟩ := countable_cover_nhdsWithin (f := fun x ↦ f ⁻¹' V x) hn
  apply (ht.biUnion (fun x _ ↦ hc x)).mono
  rintro _ ⟨y,hy,rfl⟩
  obtain ⟨x,hx,hm⟩ := mem_iUnion₂.mp (hcover hy)
  exact mem_iUnion₂.mpr ⟨x,hx,hm⟩

def critical (f : E → ℝ) : Set E := {x | AnalyticAt ℝ f x ∧ fderiv ℝ f x = 0}

private theorem countable_aux (d : ℕ) :
    ∀ {E : Type} [NormedAddCommGroup E] [NormedSpace ℝ E] [FiniteDimensional ℝ E],
      Module.finrank ℝ E = d → ∀ f : E → ℝ, (f '' critical f).Countable := by
  classical
  induction d using Nat.strong_induction_on with
  | ind d ih =>
    intro E _ _ _ hd f
    let A := {x ∈ critical f | ∀ k : ℕ, 0 < k → iteratedFDeriv ℝ k f x = 0}
    let S := fun k : ℕ ↦ {x ∈ critical f | iteratedFDeriv ℝ k f x = 0 ∧
      iteratedFDeriv ℝ (k+1) f x ≠ 0}
    have hA : (f '' A).Countable := by
      apply local_countable
      intro x hx
      refine ⟨{f x},countable_singleton _,?_⟩
      exact (AnalyticJet.flat hx.1.1 hx.2).mono fun _ hy _ ↦ hy
    have hS (k : ℕ) : (f '' S k).Countable := by
      apply local_countable
      intro x hx
      obtain ⟨U,hU,hu⟩ := hx.1.1.exists_mem_nhds_analyticOnNhd
      have hg := hu.iteratedFDeriv k x (mem_of_mem_nhds hU)
      obtain ⟨T,ht,ψ,hψ⟩ := AnalyticZeroChart.chart hg hx.2.1
        (AnalyticJet.step f x k hx.2.2)
      refine ⟨_,ih _ (ht.trans_eq hd) (E := T) rfl (f ∘ ψ),?_⟩
      filter_upwards [hψ] with y hy hys
      obtain ⟨w,hw,rfl⟩ := hy hys.2.1
      refine ⟨w,⟨hys.1.1.comp hw,?_⟩,rfl⟩
      rw [fderiv_comp w hys.1.1.differentiableAt hw.differentiableAt, hys.1.2]
      simp
    apply (hA.union (countable_iUnion hS)).mono
    rintro _ ⟨x,hx,rfl⟩
    by_cases h : ∀ k : ℕ, 0 < k → iteratedFDeriv ℝ k f x = 0
    · exact Or.inl ⟨x,⟨hx,h⟩,rfl⟩
    push Not at h
    obtain ⟨k,⟨hk,hk'⟩,hmin⟩ := Nat.findX h
    have hk1 : k ≠ 1 := by
      rintro rfl
      apply hk'
      ext v
      simp [hx.2]
    have hz : iteratedFDeriv ℝ (k-1) f x = 0 := by
      by_contra hne
      exact hmin (k-1) (by omega) ⟨by omega,hne⟩
    refine Or.inr (mem_iUnion.mpr ⟨k-1,x,⟨hx,hz,?_⟩,rfl⟩)
    rwa [Nat.sub_add_cancel hk]

/-- Every real analytic scalar function has at most countably many critical
values on its locus of analyticity. -/
theorem countable (f : E → ℝ) : (f '' critical f).Countable :=
  countable_aux _ rfl f

/-- Analyticity near a preconnected set of stationary points forces equal heights. -/
theorem constant {s : Set E} {f : E → ℝ} (hs : IsPreconnected s)
    (hc : s ⊆ critical f) {x y : E} (hx : x ∈ s) (hy : y ∈ s) : f x = f y := by
  have him := hs.image f (fun z hz ↦ (hc hz).1.continuousAt.continuousWithinAt)
  have hcnt := (countable f).mono (image_mono hc)
  have le {u v : E} (hu : u ∈ s) (hv : v ∈ s) : f v ≤ f u :=
    Cardinal.Real.Icc_countable_iff.mp (hcnt.mono (him.Icc_subset
      (mem_image_of_mem _ hu) (mem_image_of_mem _ hv)))
  exact le_antisymm (le hy hx) (le hx hy)

end UnivariateML.AnalyticCriticalValues
