module

public import Asymptotics.Basic.Gaussian
import Mathlib.Analysis.Matrix.Normed

set_option linter.style.header false

/-!
# From entrywise uniform laws to an operator norm law

The map from a real matrix to its Euclidean operator is continuous for
the entrywise maximum norm. The same threshold works for all parameters
and all sample sizes. A finite union bound then handles all entries.

## Deviations

The dimension is fixed and may be zero. Neither the random family nor
the supremum over the deterministic parameter set needs to be measurable.
-/

public section

open Filter Topology MeasureTheory Set
open scoped InnerProductSpace Matrix.Norms.Elementwise

namespace Asymptotics

variable {d : ℕ}

local notation "E" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ)

private theorem entry (A : Matrix (Fin d) (Fin d) ℝ) (i j : Fin d) :
    ⟪op A (EuclideanSpace.single j 1), EuclideanSpace.single i 1⟫_ℝ = A i j := by
  simp only [EuclideanSpace.inner_single_right, conj_trivial, one_mul]
  change (op A (EuclideanSpace.single j 1)).ofLp i = _
  simp [Matrix.ofLp_toEuclideanCLM, PiLp.ofLp_single, Matrix.col_apply]

theorem operator_law {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {S : ℕ → Set E} {H : ℕ → Ω → E → E →L[ℝ] E} {J : Matrix (Fin d) (Fin d) ℝ}
    (hh : ∀ i j : Fin d, ∀ ε > (0 : ℝ), Tendsto (fun n ↦ P {ω | ∃ q ∈ S n,
      ε ≤ |⟪H n ω q (EuclideanSpace.single j 1), EuclideanSpace.single i 1⟫_ℝ + J i j|})
      atTop (𝓝 0)) :
    ∀ ε > (0 : ℝ), Tendsto (fun n ↦ P {ω | ∃ q ∈ S n, ε ≤ ‖H n ω q + op J‖})
      atTop (𝓝 0) := by
  intro ε hε
  have hc : Continuous op := (op).toAlgEquiv.toLinearMap.continuous_of_finiteDimensional
  obtain ⟨δ, hd, hδ⟩ := Metric.continuousAt_iff.mp (hc.continuousAt (x := 0)) ε hε
  simp only [map_zero, dist_zero_right] at hδ
  let B (n : ℕ) (k : Fin d × Fin d) : Set Ω := {ω | ∃ q ∈ S n,
    δ ≤ |⟪H n ω q (EuclideanSpace.single k.2 1), EuclideanSpace.single k.1 1⟫_ℝ + J k.1 k.2|}
  have hlim : Tendsto (fun n ↦ ∑ k, P (B n k)) atTop (𝓝 0) := by
    simpa only [Finset.sum_const_zero] using
      tendsto_finsetSum (Finset.univ : Finset (Fin d × Fin d)) (fun k _ ↦ hh k.1 k.2 δ hd)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ le_trans (measure_mono ?_) (measure_iUnion_fintype_le P (B n))
  rintro ω ⟨q, hq, hbad⟩
  by_contra h
  obtain ⟨A, hA⟩ := (op).surjective (H n ω q)
  change op A = H n ω q at hA
  have ha : ‖A + J‖ < δ := by
    apply (Matrix.norm_lt_iff hd).mpr
    intro i j
    rw [Real.norm_eq_abs, Matrix.add_apply, ← entry A i j, hA]
    exact lt_of_not_ge fun hi ↦ h (mem_iUnion.mpr ⟨(i, j), q, hq, hi⟩)
  have hv := hδ ha
  rw [map_add, hA] at hv
  exact hbad.not_gt hv

end Asymptotics
end
