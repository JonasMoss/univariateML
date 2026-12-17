module

public import Asymptotics.Families.EdgeBothJoin
import Mathlib.Analysis.Calculus.ImplicitContDiff

set_option linter.style.header false

/-! # Solving a scalar join equation for shape

The shape is locally determined by join and thin width whenever its
partial derivative in the join equation is nonzero.

## Deviations

The smooth solution ignores any lower bound on shape. This is the
unconstrained chart used before testing shape feasibility.
-/

public section

open MeasureTheory Real Filter Topology
namespace Asymptotics.ThinEdge

private theorem scalar_invertible {f : LinePoint → ℝ} {v : ℝ}
    (hf : ContDiffAt ℝ 2 f ((0, 0), v)) (hd : deriv (fun u ↦ f ((0, 0), u)) v ≠ 0) :
    (fderiv ℝ f ((0, 0), v) ∘L .inr ℝ (ℝ × ℝ) ℝ).IsInvertible := by
  let L := fderiv ℝ f ((0, 0), v) ∘L .inr ℝ (ℝ × ℝ) ℝ
  have ht := (hf.differentiableAt (by norm_num)).hasFDerivAt.comp v
    (hasFDerivAt_prodMk_right (𝕜 := ℝ) ((0, 0) : ℝ × ℝ) v)
  have hL : L 1 ≠ 0 := by
    rw [← show deriv (fun u ↦ f ((0, 0), u)) v = L 1 from ht.hasDerivAt.deriv]
    exact hd
  have he (x : ℝ) : L x = x * L 1 := by
    simpa using L.map_smul x (1 : ℝ)
  change L.IsInvertible
  refine .of_inverse (g := (L 1)⁻¹ • ContinuousLinearMap.id ℝ ℝ) ?_ ?_
  · ext
    change L ((L 1)⁻¹ * 1) = 1
    rw [he]
    field_simp
  · ext
    change (L 1)⁻¹ * L 1 = 1
    exact inv_mul_cancel₀ hL

theorem join_implicit {j : ℝ × ℝ → ℝ} {v : ℝ} (h₀ : j (0, v) = 0)
    (hs : ContDiffAt ℝ 2 j (0, v)) (hd : deriv (fun u ↦ j (0, u)) v ≠ 0) :
    ∃ U : ℝ × ℝ → ℝ, U (0, 0) = v ∧ ContDiffAt ℝ 2 U (0, 0) ∧
      ∀ᶠ p : LinePoint in 𝓝 ((0, 0), v), p.1.1 = j (p.1.2, p.2) ↔ p.2 = U p.1 := by
  let f := fun p : LinePoint ↦ j (p.1.2, p.2) - p.1.1
  have hf : ContDiffAt ℝ 2 f ((0, 0), v) :=
    (hs.comp ((0, 0), v) (f := fun p : LinePoint ↦ (p.1.2, p.2)) (by fun_prop)).sub (by fun_prop)
  have hi := scalar_invertible hf (by simpa [f] using hd)
  have hn : (2 : WithTop ℕ∞) ≠ 0 := by norm_num
  refine ⟨hf.implicitFunction hn hi, hf.implicitFunction_apply_self hn hi,
    hf.contDiffAt_implicitFunction hn hi, ?_⟩
  filter_upwards [hf.eventually_apply_eq_iff_implicitFunction hn hi] with p he
  simp only [f, h₀, sub_zero, sub_eq_zero] at he
  exact eq_comm.trans (he.trans eq_comm)

end Asymptotics.ThinEdge
