module

public import Mathlib.Analysis.InnerProductSpace.Basic
public import Mathlib.Analysis.Convex.Extrema
import Mathlib.Analysis.InnerProductSpace.LinearMap

set_option linter.style.header false

/-!
# Exact contact of a strictly concave maximum with one bound

Suppose an ambient optimization region is convex and the fitting
restriction agrees with a half-space on that region. An optimizer
strictly inside the half-space is locally optimal on the ambient region.
Concavity along every segment from that point makes it globally optimal.

## Deviations

This deterministic result assumes both maxima are attained. The ambient
region need not be open and either maximizer can lie on its boundary.
-/

public section

open Set Filter Topology RealInnerProductSpace

namespace Asymptotics.Face

variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  {K D : Set E} {t v a b : E} {F : E → ℝ}

/-- Restriction to the feasible half of a convex region preserves strict concavity. -/
theorem strictConcaveOn_bound (hd : ∀ z ∈ K, z ∈ D ↔ 0 ≤ ⟪v, z - t⟫)
    (hf : StrictConcaveOn ℝ K F) : StrictConcaveOn ℝ (K ∩ D) F := by
  apply hf.subset inter_subset_left
  have he : K ∩ D = K ∩ {z | ⟪v, t⟫ ≤ ⟪v, z⟫} := by
    ext z
    simp only [mem_inter_iff, mem_ofPred_eq]
    exact and_congr_right fun hz ↦ by rw [hd z hz, inner_sub_right, sub_nonneg]
  rw [he]
  exact hf.1.inter (convex_halfSpace_ge (innerSL ℝ v).toLinearMap.isLinear _)

/-- Two constrained maximizers in the region must coincide. -/
theorem bound_unique (hd : ∀ z ∈ K, z ∈ D ↔ 0 ≤ ⟪v, z - t⟫)
    (hf : StrictConcaveOn ℝ K F)
    (ha : a ∈ K ∩ D) (hma : IsMaxOn F (K ∩ D) a)
    (hb : b ∈ K ∩ D) (hmb : IsMaxOn F (K ∩ D) b) : a = b :=
  (strictConcaveOn_bound hd hf).eq_of_isMaxOn hma hmb ha hb

/-- The constrained fit lands on the bound exactly when the ambient
maximizer is on or beyond it. This includes a tie at zero depth. -/
theorem bound_contact (hd : ∀ z ∈ K, z ∈ D ↔ 0 ≤ ⟪v, z - t⟫)
    (hf : StrictConcaveOn ℝ K F)
    (ha : a ∈ K ∩ D) (hma : IsMaxOn F (K ∩ D) a)
    (hb : b ∈ K) (hmb : IsMaxOn F K b) :
    ⟪v, a - t⟫ = 0 ↔ ⟪v, b - t⟫ ≤ 0 := by
  constructor
  · intro h
    by_contra! hpos
    have he := bound_unique hd hf ha hma ⟨hb, (hd b hb).mpr hpos.le⟩
      (hmb.of_subset inter_subset_left)
    exact hpos.ne' (he ▸ h)
  · intro h
    refine le_antisymm ?_ ((hd a ha.1).mp ha.2)
    by_contra! hpos
    have hc : Continuous (fun z : E ↦ ⟪v, z - t⟫) :=
      continuous_const.inner (continuous_id.sub continuous_const)
    have hl : IsLocalMaxOn F K a := by
      filter_upwards [self_mem_nhdsWithin,
        mem_nhdsWithin_of_mem_nhds (hc.continuousAt.eventually (lt_mem_nhds hpos))]
        with z hz hz'
      exact hma ⟨hz, (hd z hz).mpr (le_of_lt hz')⟩
    have he := hf.eq_of_isMaxOn
      (IsMaxOn.of_isLocalMaxOn_of_concaveOn ha.1 hl hf.concaveOn) hmb ha.1 hb
    exact hpos.not_ge (he.symm ▸ h)

end Asymptotics.Face

end
