module

public import Asymptotics.Basic.ScalarScore
public import Asymptotics.Families.EdgeHeld
public import Asymptotics.Families.EdgeBulkApprox
public import Asymptotics.Families.EdgeField

set_option linter.style.header false

/-! # Uniform approximation of the held-shape likelihood

The empirical and exact contrasts use exactly the same crossing marks.
Their difference therefore vanishes uniformly on bounded trial sets,
including widths arbitrarily close to zero. The scalar score is embedded
in the coordinate used by the existing joint field limit.

## Deviations

On the zero-width face the formulas represent likelihoods only at
admissible joins. Uniform approximation alone does not identify which
face maximizes the criterion.
-/

public section

open Filter MeasureTheory Real RealInnerProductSpace
namespace Asymptotics.ThinEdge

local notation "E" => EuclideanSpace ℝ (Fin 1)
local notation "op" => Matrix.toEuclideanCLM (n := Fin 1) (𝕜 := ℝ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
  {s : IIDSample P ν} {φ f : ℝ → ℝ} {c I : ℝ}

theorem scalar_linear (s : IIDSample P ν) (f : ℝ → ℝ) (n : ℕ) (ω : Ω) (z : E) :
    ⟪normalizedScore s (scalarScore f) n ω, z⟫ =
      z 0 * ((∑ i : Fin n, f (s.obs i ω)) / sqrt n) := by
  rw [normalizedScore, real_inner_smul_left, sum_inner]
  simp only [scalarScore, PiLp.inner_apply, Fin.sum_univ_one, Real.inner_apply,
    ← Finset.sum_mul, ← Fin.sum_univ_eq_sum_range]
  ring

theorem scalar_quadratic (I : ℝ) (z : E) :
    ⟪op (scalarInfo I) z, z⟫ = I * z 0 ^ 2 := by
  rw [real_inner_comm, Matrix.inner_toEuclideanCLM]
  simp [scalarInfo, dotProduct, Matrix.mulVec, sq]
  ring

theorem BroadExpansion.approx (h : BroadExpansion s φ f c I) (hc : 0 < c)
    {M : ℝ} (hM : 0 < M) :
    ∀ᵐ ω ∂P, ∀ ε > (0 : ℝ), ∀ᶠ n : ℕ in atTop, ∀ (L : ℝ → ℝ) (D A : ℝ) (z : E),
      |D| ≤ M → 0 ≤ A → A ≤ M → |z 0| ≤ M →
      |heldGain L φ c (fun i : Fin n ↦ s.obs i ω) D A (z 0) -
        (empirical L (depths s c n ω) D A + ⟪normalizedScore s (scalarScore f) n ω, z⟫ -
          ⟪op (scalarInfo I) z, z⟫ / 2)| ≤ ε := by
  filter_upwards [h.scaled hc hM] with ω hw
  intro ε hε
  filter_upwards [hw _ (half_pos hε), scaled_normalizer hM (half_pos hε)]
    with n hn hn' L D A z hd ha ha' hz
  have hb := hn D (z 0) hd hz
  have hh := hn' A (z 0) ha ha' hz
  have ht := (abs_sub _ _).trans (add_le_add hb hh)
  rw [add_halves] at ht
  rw [scalar_linear, scalar_quadratic]
  unfold heldGain sampleGain empirical depths
  refine le_trans (le_of_eq ?_) ht
  congr 1
  ring

end Asymptotics.ThinEdge
