module

public import Asymptotics.Families.NIGRegular
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false

public section

open Real Set
namespace Asymptotics.NIGNormalConeChart

/-- These are the mean/variance and the two moment shape coordinates
in the normal-apex chart (gamma² = alpha² - beta²). -/
@[expose] noncomputable def variance (α δ γ : ℝ) := δ*α^2/γ^3
@[expose] noncomputable def center (β δ γ μ : ℝ) := μ+δ*β/γ
@[expose] noncomputable def A (α β δ γ : ℝ) := β/(α*sqrt (δ*γ))
@[expose] noncomputable def B (α δ γ : ℝ) := γ/(δ*α^2)

theorem B_pos {α δ γ : ℝ} (hα : 0 < α) (hδ : 0 < δ) (hγ : 0 < γ) :
    0 < B α δ γ := by unfold B; positivity

theorem variance_sqrt {α δ γ : ℝ} (hα : 0 < α) (hδ : 0 < δ) (hγ : 0 < γ) :
    sqrt (variance α δ γ) = α*sqrt (δ*γ)/γ^2 := by
  have hs : 0 ≤ α*sqrt (δ*γ)/γ^2 := by positivity
  have he : (α*sqrt (δ*γ)/γ^2)^2=variance α δ γ := by
    unfold variance
    rw [div_pow,mul_pow,sq_sqrt (by positivity)]
    field_simp
  rw [← he,sqrt_sq hs]

/-- A held tilt is a sloping constraint through the cone, not the
unconstrained shape half-plane. -/
theorem held_tilt_relation {α β δ γ : ℝ} (hα : 0 < α) (hδ : 0 < δ) (hγ : 0 < γ) :
    A α β δ γ = β*sqrt (variance α δ γ)*B α δ γ := by
  rw [variance_sqrt hα hδ hγ]
  unfold A B
  field_simp
  rw [sq_sqrt (by positivity)]
  ring

theorem shape_sum {α β δ γ : ℝ} (hα : 0 < α) (hδ : 0 < δ) (hγ : 0 < γ)
    (h : α^2=β^2+γ^2) :
    (A α β δ γ)^2+B α δ γ = 1/(δ*γ) := by
  unfold A B
  rw [div_pow,mul_pow,sq_sqrt (by positivity)]
  field_simp
  linear_combination -h

/-- Holding physical location enforces this curved constraint. At the
apex a finite center displacement couples the first-order A and B
coordinates, even if tilt is not held. -/
theorem held_location_relation {α β δ γ μ : ℝ} (hα : 0 < α) (hδ : 0 < δ) (hγ : 0 < γ)
    (h : α^2=β^2+γ^2) :
    (center β δ γ μ-μ)*((A α β δ γ)^2+B α δ γ) =
      sqrt (variance α δ γ)*A α β δ γ := by
  rw [shape_sum hα hδ hγ h,variance_sqrt hα hδ hγ]
  unfold center A
  field_simp
  ring

/-- In the doubly-held model the mean at the normal trace is not a free
nuisance. The finite chart identity is
(center-mu)(1+beta² variance B)=beta variance. -/
theorem doubly_held_relation {α β δ γ μ : ℝ} (hα : 0 < α) (hδ : 0 < δ) (hγ : 0 < γ)
    (h : α^2=β^2+γ^2) :
    (center β δ γ μ-μ)*(1+β^2*variance α δ γ*B α δ γ) =
      β*variance α δ γ := by
  unfold center variance B
  field_simp
  linear_combination β*δ*h.symm

end Asymptotics.NIGNormalConeChart
end
