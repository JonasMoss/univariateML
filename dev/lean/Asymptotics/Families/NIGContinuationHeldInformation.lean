module

public import Asymptotics.Families.NIGBoundaryNormalInformation
public import Asymptotics.Families.NIGBoundaryHeldChart
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.NIGBoundaryNormalInformation
namespace Asymptotics.NIGContinuationHeldInformation

/-- The held-both mean moves both with variance and with shape. The
shape derivative is not obtained by simply deleting two columns. -/
theorem held_center_difference {β μ v v₀ b : ℝ} (hv : 0<v) (hb : 0≤b) :
    (μ+β*v/(1+β^2*v*b))-(μ+β*v₀)=
      (β*(v-v₀)-β^3*v*v₀*b)/(1+β^2*v*b) := by
  have hden : 0<1+β^2*v*b := by positivity
  field_simp
  ring

theorem held_center_scaled {β μ v₀ z w : ℝ} {v b r : ℕ→ℝ}
    (hv : ∀ n,0<v n) (hb : ∀ n,0≤b n)
    (hvlim : Tendsto v atTop (𝓝 v₀)) (hblim : Tendsto b atTop (𝓝 0))
    (hV : Tendsto (fun n ↦ r n*(v n-v₀)) atTop (𝓝 w))
    (hB : Tendsto (fun n ↦ r n*b n) atTop (𝓝 z)) :
    Tendsto (fun n ↦ r n*((μ+β*v n/(1+β^2*v n*b n))-(μ+β*v₀))) atTop
      (𝓝 (β*w-β^3*v₀^2*z)) := by
  have hD := (((hvlim.const_mul (β^2)).mul hblim).const_add 1)
  have hN := (hV.const_mul β).sub (((hvlim.const_mul (β^3)).mul_const v₀).mul hB)
  have H := hN.div hD (by simp)
  simp only [mul_zero,add_zero,div_one] at H
  convert H using 1
  · funext n
    rw [held_center_difference (hv n) (hb n)]
    dsimp
    ring
  · ring

/-- Information quadratic form on the held-location tangent cone. -/
theorem held_mu_information (k m v z : ℝ) :
    (∫ x,(projection m v (k*z) z x)^2 ∂gaussianReal 0 1)=
      m^2+v^2/2+(3*k^2/2+3/8)*z^2 := by
  rw [projection_second]
  ring

/-- Information quadratic form on the doubly-held tangent cone. Here k
is beta*sqrt(v₀), q is relative variance displacement, and z is shape. -/
theorem held_both_information (k q z : ℝ) :
    (∫ x,(projection (k*q-k^3*z) q (k*z) z x)^2 ∂gaussianReal 0 1)=
      (k*q-k^3*z)^2+q^2/2+(3*k^2/2+3/8)*z^2 := by
  rw [projection_second]
  ring

#print axioms held_center_scaled
#print axioms held_mu_information
#print axioms held_both_information
end Asymptotics.NIGContinuationHeldInformation
end
