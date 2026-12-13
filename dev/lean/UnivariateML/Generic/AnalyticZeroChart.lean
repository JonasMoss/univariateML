module

public import Mathlib.Analysis.Analytic.Constructions
public import Mathlib.Analysis.Calculus.InverseFunctionTheorem.FDeriv
public import Mathlib.Analysis.Calculus.FDeriv.Analytic
public import Mathlib.Analysis.Calculus.FDeriv.Mul
public import Mathlib.Analysis.Normed.Module.HahnBanach
public import Mathlib.Analysis.Normed.Module.FiniteDimension

import Mathlib.Tactic

set_option linter.style.header false

/-!
# An analytic chart covering a regular scalar constraint

A nonzero derivative has a nonzero scalar component. Replacing its linear
part by that component defines a change of coordinates with identity
derivative. In these coordinates every nearby zero lies in a hyperplane.

## Deviations

The chart covers the zeros. For a vector-valued map its image can be larger.
-/

@[expose] public section

namespace UnivariateML.AnalyticZeroChart

open Filter
open scoped Topology

/-- At a zero where the derivative is nonzero, all nearby zeros are covered
by an analytic parametrization from a space of smaller dimension. -/
theorem chart {E F : Type} [NormedAddCommGroup E] [NormedSpace ℝ E] [FiniteDimensional ℝ E]
    [NormedAddCommGroup F] [NormedSpace ℝ F] {g : E → F} {x : E}
    (hg : AnalyticAt ℝ g x) (hz : g x = 0) (hd : fderiv ℝ g x ≠ 0) :
    ∃ S : Submodule ℝ E, Module.finrank ℝ S < Module.finrank ℝ E ∧
      ∃ ψ : S → E, ∀ᶠ y in 𝓝 x, g y = 0 → ∃ w, AnalyticAt ℝ ψ w ∧ ψ w = y := by
  let : CompleteSpace E := FiniteDimensional.completeSpace ℝ E
  obtain ⟨u, hu⟩ : ∃ u, fderiv ℝ g x u ≠ 0 := by
    by_contra! h
    exact hd (ContinuousLinearMap.ext h)
  obtain ⟨ℓ, _, hℓ⟩ := exists_dual_vector ℝ _ (norm_ne_zero_iff.mpr hu)
  let L := ℓ.comp (fderiv ℝ g x)
  have hu' : L u ≠ 0 := by
    change ℓ (fderiv ℝ g x u) ≠ 0
    rw [hℓ]
    exact norm_ne_zero_iff.mpr hu
  let v := (L u)⁻¹ • u
  have hv : L v = 1 := by simp [v, hu']
  let S := L.ker
  have hS : S ≠ ⊤ := by
    intro h
    exact hu' (show u ∈ S by rw [h]; trivial)
  let H : E → E := fun y ↦ y + (ℓ (g y) - ℓ (g x) - L y) • v
  have hA : AnalyticAt ℝ H x :=
    analyticAt_id.add ((((ℓ.analyticAt _).comp hg).sub analyticAt_const |>.sub
      (L.analyticAt x)).smul analyticAt_const)
  have hD : HasStrictFDerivAt (fun y ↦ ℓ (g y)) L x :=
    ℓ.hasStrictFDerivAt.comp x hg.hasStrictFDerivAt
  have hH : HasStrictFDerivAt H ((ContinuousLinearEquiv.refl ℝ E) : E →L[ℝ] E) x := by
    have h := (hasStrictFDerivAt_id (𝕜 := ℝ) x).add
      (((hD.sub_const (ℓ (g x))).sub L.hasStrictFDerivAt).smul_const v)
    rw [sub_self, ContinuousLinearMap.zero_smulRight, add_zero] at h
    exact h
  let R := hH.toOpenPartialHomeomorph H
  have hx : x ∈ R.source := hH.mem_toOpenPartialHomeomorph_source
  have hi : AnalyticAt ℝ R.symm (H x) :=
    R.analyticAt_symm' hx hA hH.hasFDerivAt.fderiv
  refine ⟨S, Submodule.finrank_lt hS, R.symm ∘ S.subtypeL, ?_⟩
  filter_upwards [R.open_source.mem_nhds hx, hA.continuousAt.eventually
    hi.eventually_analyticAt] with y hy ha
  intro hgy
  have hmem : H y ∈ S := by
    change L (H y) = 0
    simp [H, hgy, hz, hv]
  let w : S := ⟨H y, hmem⟩
  change AnalyticAt ℝ R.symm (S.subtypeL w) at ha
  exact ⟨w, ha.comp (S.subtypeL.analyticAt w), R.left_inv hy⟩

end UnivariateML.AnalyticZeroChart

end
