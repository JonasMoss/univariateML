module

public import Asymptotics.Families.NIGNormalBase
import Mathlib.Analysis.Calculus.ContDiff.WithLp
import Mathlib.Tactic

set_option linter.style.header false

/-! # Smooth straightening of the normal NIG chart

The shape coordinate is unchanged. The derivative of the chart at
the normal law fixes every displacement allowed by the linear tangent
constraints.

## Deviations

The held charts extend across zero shape for differentiation. The
extension with negative shape does not represent a physical model.
-/

@[expose] public section
open Real Filter Topology
namespace Asymptotics.NIGNormalFit
open NIGBoundaryNormalInformation NIGNormalDecision NIGBoundaryHeldChart

theorem chart_zero (m : Mask) : chart m 0 = 0 := by
  ext i
  cases m <;> fin_cases i <;> simp [chart, smallRoot]

theorem chart_shape (m : Mask) (u : V) : chart m u 3 = u 3 := by
  cases m <;> rfl

theorem chart_smooth (m : Mask) : ContDiffAt ℝ 3 (chart m) 0 := by
  have hc (i : Fin 4) : ContDiffAt ℝ 3 (fun u : V ↦ u i) 0 := contDiffAt_piLp_apply 2
  have hv : ContDiffAt ℝ 3 (fun u : V ↦ 1 + u 1) 0 := contDiffAt_const.add (hc 1)
  have hs := hv.sqrt (by simp)
  cases m with
  | free => exact contDiffAt_id
  | location k =>
    apply contDiffAt_piLp' 2
    intro i
    fin_cases i
    · exact hc 0
    · exact hc 1
    · have hd : ContDiffAt ℝ 3 (fun u : V ↦ 1 + u 1 - 4*(u 0+k)^2*u 3) 0 :=
        hv.sub ((contDiffAt_const.mul (((hc 0).add contDiffAt_const).pow 2)).mul (hc 3))
      exact ((contDiffAt_const.mul ((hc 0).add contDiffAt_const)).mul (hc 3)).div
        (hs.add (hd.sqrt (by simp))) (by norm_num)
    exact hc 3
  | both k =>
    apply contDiffAt_piLp' 2
    intro i
    fin_cases i
    · exact ((contDiffAt_const.mul hv).div
        (contDiffAt_const.add ((contDiffAt_const.mul hv).mul (hc 3))) (by simp)).sub
          contDiffAt_const
    · exact hc 1
    · exact (contDiffAt_const.mul hs).mul (hc 3)
    exact hc 3

private theorem line_deriv {m : Mask} {u : V} (hu : tangent m u) (i : Fin 4) :
    HasDerivAt (fun t : ℝ ↦ chart m (t • u) i) (u i) 0 := by
  have hc (j : Fin 4) : HasDerivAt (fun t : ℝ ↦ (t • u) j) (u j) 0 := by
    simpa using (hasDerivAt_id' (0 : ℝ)).mul_const (u j)
  have hv := (hc 1).const_add 1
  cases m with
  | free => exact hc i
  | location k =>
    fin_cases i
    · exact hc 0
    · exact hc 1
    · have hd := hv.sub ((((hc 0).add_const k).pow 2).const_mul 4 |>.mul (hc 3))
      have hs := (hv.sqrt (by simp)).add (hd.sqrt (by simp))
      apply ((((hc 0).add_const k).const_mul 2).mul (hc 3)).div hs (by norm_num) |>.congr_deriv
      simp only [tangent] at hu
      simp [hu]
      ring
    exact hc 3
  | both k =>
    simp only [tangent] at hu
    fin_cases i
    · have hd := ((hv.const_mul (k^2)).mul (hc 3)).const_add 1
      apply (((hv.const_mul k).div hd (by simp)).sub_const k).congr_deriv
      simp [hu.2]
      ring
    · exact hc 1
    · apply (((hv.sqrt (by simp)).const_mul k).mul (hc 3)).congr_deriv
      simp [hu.1]
    exact hc 3

theorem chart_deriv {m : Mask} {u : V} (hu : tangent m u) : fderiv ℝ (chart m) 0 u = u := by
  have ht : HasDerivAt (fun t : ℝ ↦ t • u) u 0 := by
    simpa using (hasDerivAt_id' (0 : ℝ)).smul_const u
  have hf := ((chart_smooth m).differentiableAt (by norm_num)).hasFDerivAt
  have he : HasFDerivAt (chart m) (fderiv ℝ (chart m) 0) ((0 : ℝ) • u) := by simpa using hf
  ext i
  have h : HasDerivAt (fun t : ℝ ↦ chart m (t • u)) (fderiv ℝ (chart m) 0 u) 0 :=
    HasFDerivAt.comp_hasDerivAt (l := chart m) 0 he ht
  exact ((EuclideanSpace.proj (𝕜 := ℝ) i).hasFDerivAt.comp_hasDerivAt 0 h).unique
    (line_deriv hu i)

end Asymptotics.NIGNormalFit
