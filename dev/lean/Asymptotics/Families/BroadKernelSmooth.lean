module

public import Asymptotics.Families.BroadSmooth

set_option linter.style.header false

/-! # Joint smoothness of the two broad loss kernels

Scale, shape and observation vary together on the positive half-line.
At a clipped residual of zero both losses vanish for every positive shape.

## Deviations

No differentiability at a zero residual is assumed. The smoothness and
zero-value lemmas share the same positive-shape domain for both kernels.
-/

public section

open Real
namespace Asymptotics.ThinEdge

variable {q : JointParam} {u : ℝ}

private theorem coord_smooth (i : Fin 2) (x : ℝ) (q : JointParam) :
    ContDiffAt ℝ 2 (fun z : ℝ × JointParam ↦ z.2 i) (x,q) :=
  ((PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ) i).contDiff.comp contDiff_snd).contDiffAt

theorem power_kernel_smooth (_hq : 0 < q 1) {x : ℝ} (hx : 0 < x) :
    ContDiffAt ℝ 2 (fun z : ℝ × JointParam ↦ powPhi (z.2 1) (z.1 / exp (z.2 0))) (x, q) := by
  unfold powPhi
  have h₀ := coord_smooth 0 x q
  have h₁ := coord_smooth 1 x q
  fun_prop (disch := positivity)

theorem student_kernel_smooth (hq : 0 < q 1) {x : ℝ} (hx : 0 < x) :
    ContDiffAt ℝ 2 (fun z : ℝ × JointParam ↦ stuPhi (z.2 1) (z.1 / exp (z.2 0))) (x, q) := by
  unfold stuPhi
  have h₀ := coord_smooth 0 x q
  have h₁ := coord_smooth 1 x q
  fun_prop (disch := positivity)

theorem power_kernel_zero (hu : 0 < u) : powPhi u 0 = 0 :=
  zero_rpow hu.ne'

theorem student_kernel_zero (_hu : 0 < u) : stuPhi u 0 = 0 := by
  simp [stuPhi]

end Asymptotics.ThinEdge
