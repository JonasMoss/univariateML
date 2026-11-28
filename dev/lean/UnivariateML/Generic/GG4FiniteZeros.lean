module

public import Mathlib.Analysis.Analytic.IsolatedZeros
public import Mathlib.Topology.Compactness.Compact
public import Mathlib.Topology.Order.Compact

set_option linter.style.header false

/-! # Finite zero sets of real-analytic functions on compact subsets. -/

@[expose] public section

open Filter Set Topology

namespace UnivariateML.GG4FiniteZeros

/-- A nonzero analytic function has finitely many zeros in any compact
subset of its connected domain of analyticity. -/
theorem finite_on_compact {f : ℝ → ℝ} {U K : Set ℝ}
    (ha : AnalyticOnNhd ℝ f U) (hc : IsPreconnected U)
    (hK : IsCompact K) (hKU : K ⊆ U) (hn : ∃ x ∈ U, f x ≠ 0) :
    {x ∈ K | f x = 0}.Finite := by
  classical
  by_contra hfin
  have hi : {x ∈ K | f x = 0}.Infinite := hfin
  obtain ⟨z, hz, ha'⟩ := hi.exists_accPt_of_subset_isCompact hK (fun _ h ↦ h.1)
  have hf : ∃ᶠ x in 𝓝[≠] z, f x = 0 :=
    (accPt_iff_frequently_nhdsNE.mp ha').mono (fun _ h ↦ h.2)
  obtain ⟨x, hx, hnx⟩ := hn
  exact hnx (ha.eqOn_zero_of_preconnected_of_frequently_eq_zero hc (hKU hz) hf hx)

end UnivariateML.GG4FiniteZeros
end
