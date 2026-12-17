module

public import Asymptotics.Families.NIGNormalBase
import Mathlib.Analysis.Calculus.ContDiff.WithLp
import Mathlib.Tactic

set_option linter.style.header false

/-! # A compact family of smooth NIG likelihoods

Scale the four coordinates by r² and the observation by r. Multiplying
the smooth log density by r² removes the only remaining singularity
at r = 0. This gives a common smooth neighborhood for bounded r and rx.

## Deviations

The function is the quadratic Bessel approximation to log density.
-/

@[expose] public section
open Set Real
namespace Asymptotics.NIGNormalFit
open NIGBoundaryNormalInformation NIGBoundaryNormalSeam

noncomputable def packed (r w : ℝ) (u : V) :=
  let v := 1 + r^2*u 1
  let z := (w-r^3*u 0)/sqrt v
  let a := r*u 2*z
  let d := (1+a)^2 + u 3*z^2
  r^2 * (-log (2*π)/2-3*log d/4 + 3*(r^2*u 3)/(8*sqrt d) -
    3*(r^2*u 3)^2/(16*d) - log v/2) - z^2/(sqrt d+1+a)

theorem packed_eq (r x : ℝ) (u : V) (_hr : 0 < r) :
    packed r (r*x) u = r^2 * proxy (r^2 • u) x := by
  let z := (x-r^2*u 0)/sqrt (1+r^2*u 1)
  have hz : (r*x-r^3*u 0)/sqrt (1+r^2*u 1) = r*z := by unfold z; ring
  have hd : (1+r*u 2*(r*z))^2 + u 3*(r*z)^2 = D (r^2*u 2) (r^2*u 3) z := by
    unfold D
    ring
  have ha : r*u 2*(r*z) = r^2*u 2*z := by ring
  simp only [packed,proxy,smoothSecond,smoothLog,PiLp.smul_apply,smul_eq_mul,hz,hd]
  rw [ha]
  unfold z
  ring


theorem packed_smooth (r w : ℝ) :
    ContDiffAt ℝ 3 (fun p : ℝ × ℝ × V ↦ packed p.1 p.2.1 p.2.2) (r,w,0) := by
  have hp (i : Fin 4) : ContDiffAt ℝ 3 (fun p : ℝ × ℝ × V ↦ p.2.2 i) (r,w,0) :=
    (show ContDiffAt ℝ 3 (fun u : V ↦ u i) 0 from contDiffAt_piLp_apply 2).comp
      (r,w,0) (f := fun p : ℝ × ℝ × V ↦ p.2.2) (by fun_prop)
  have h0 := hp 0
  have h1 := hp 1
  have h2 := hp 2
  have h3 := hp 3
  simp only [packed]
  fun_prop (disch := simp <;> norm_num)

end Asymptotics.NIGNormalFit
