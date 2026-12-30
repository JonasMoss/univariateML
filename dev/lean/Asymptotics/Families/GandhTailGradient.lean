module

public import Asymptotics.Families.GandhTailInverse
import Mathlib.Analysis.SpecialFunctions.Log.Deriv

/-!
# The Tukey score in public coordinates

Write the Jacobian as σ times the exponential tail factor times J.
Both the log derivative of J and the inverse derivative then have
only J and σ in the denominator.

## Deviations

These derivatives apply on the open positive-tail model at fixed skew.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport

namespace Asymptotics.GandhTail

noncomputable section

variable {p q : Param} {g z : ℝ}

open RealInnerProductSpace

variable {u : E}

def jz (g h z : ℝ) := g * exp (g*z) + h * (B g z + z * exp (g*z))

def slope (g h z : ℝ) := -((1+h)*z + jz g h z * (J g h z)⁻¹)

def directH (g h z : ℝ) := -(z^2/2 + z * B g z * (J g h z)⁻¹)

def du (g z : ℝ) (u : E) : E →L[ℝ] ℝ :=
  slope g (u 2) z • dZ g z u + (-(u 1)⁻¹) • pr 1 + directH g (u 2) z • pr 2

def grad (g x : ℝ) (u : E) :=
  (InnerProductSpace.toDual ℝ E).symm (du g (Z g x u) u)

def ell (g x : ℝ) (u : E) := log (pdf g x (pack u))

theorem dual_grad (g x : ℝ) (u : E) : innerSL ℝ (grad g x u) = du g (Z g x u) u :=
  (InnerProductSpace.toDual ℝ E).apply_symm_apply _

theorem direction (g x : ℝ) (u v : E) :
    ⟪grad g x u, v⟫ =
      slope g (u 2) (Z g x u) * dZ g (Z g x u) u v +
      (-(u 1)⁻¹) * v 1 + directH g (u 2) (Z g x u) * v 2 := by
  change innerSL ℝ (grad g x u) v = _
  rw [dual_grad]
  rfl

theorem ell_eq (hu : u ∈ O) (g x : ℝ) :
    ell g x u = -((Z g x u)^2/2) - log (u 1) - u 2 * ((Z g x u)^2/2) -
      log (J g (u 2) (Z g x u)) := by
  have h : pdf g x (pack u) =
      exp (score (Gandh.shape g) (u 1) (u 2) (Z g x u)) := by
    rw [pdf,ite_eq_left (in_range hu g x)]
    rfl
  rw [ell,h,log_exp,score,show jac (Gandh.shape g) (u 1) (u 2) (Z g x u) =
    u 1 * exp (u 2 * ((Z g x u)^2/2)) * J g (u 2) (Z g x u) from rfl,
    log_mul (mul_pos hu.1 (exp_pos _)).ne' (J_pos _ _ hu).ne',
    log_mul hu.1.ne' (exp_pos _).ne',log_exp]
  ring

theorem deriv_ell (hu : u ∈ O) (g x : ℝ) :
    HasFDerivAt (ell g x) (innerSL ℝ (grad g x u)) u := by
  rw [dual_grad]
  have h1 := (pr 1).hasFDerivAt (x := u)
  have h2 := (pr 2).hasFDerivAt (x := u)
  have hz := deriv_Z hu g x
  have hb := (Gandh.deriv_B g (Z g x u)).comp_hasFDerivAt u hz
  have hl := (Gandh.deriv_L g (Z g x u)).comp_hasFDerivAt u hz
  have hg := ((hasFDerivAt_const g u).mul hz).exp
  have hj := hg.add (h2.mul (hz.mul hb))
  have h := ((hl.neg.sub (h1.log hu.1.ne')).sub
    (h2.mul hl)).sub (hj.log (J_pos g _ hu).ne')
  refine (h.congr_fderiv ?_).congr_of_eventuallyEq ?_
  · ext v
    simp [du,slope,directH,jz,pr,Gandh.shape,J,B]
    ring
  · filter_upwards [open_O.mem_nhds hu] with v hv
    exact ell_eq hv g x

end
end Asymptotics.GandhTail
end
