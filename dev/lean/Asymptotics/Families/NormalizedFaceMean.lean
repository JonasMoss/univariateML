module

public import Asymptotics.Families.CenteredLogNormalizer

set_option linter.style.header false

/-! # From a normalized likelihood ratio to its mean expansion

This specializes the exponential integral expansion to a normalized
density ratio indexed by displacements from the true parameter.

## Deviations

The bound is local on the feasible set, and the pointwise derivative
at truth is assumed almost everywhere.
-/

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal
namespace Asymptotics.Chaining

variable {d : ℕ} {T : Type*} [MeasurableSpace T] {ν : Measure T} [IsProbabilityMeasure ν]
local notation "V" => EuclideanSpace ℝ (Fin d)

/-- The population quadratic expansion follows from normalization and C1
score domination on feasible displacements, with differentiability only almost everywhere at truth.
The density-ratio-square bound is required only for the Taylor integral,
not for the empirical-process shell. -/
theorem normalized_mean_expansion_within (C : Set V) (truth : V) (ℓ : T → V → ℝ)
    (S : T → V → V) (J : V →L[ℝ] V) {ρ : ℝ} (hρ : 0 < ρ)
    (hℓ : ∀ q, Measurable (fun x ↦ ℓ x q))
    (hder : ∀ᵐ x ∂ν, HasFDerivAt (ℓ x) (innerSL ℝ (S x truth)) truth)
    (hscore : Measurable (fun x ↦ S x truth))
    (B D : T → ℝ) (hB : ∀ x, 0 ≤ B x) (hBint : Integrable B ν)
    (henv : ∀ x, ‖S x truth‖ ≤ B x)
    (hcontrast : ∀ h ∈ C, ‖h‖ ≤ ρ → ∀ x, |ℓ x (truth + h) - ℓ x truth| ≤ B x * ‖h‖)
    (hDint : Integrable D ν)
    (hD : ∀ h : V, h∈C → ‖h‖ ≤ ρ → ∀ x : T,
      ((1+exp (ℓ x (truth+h)-ℓ x truth))/2)*(B x)^2+(B x)^2/2 ≤ D x)
    (hnormal : ∀ h : V, h∈C → ‖h‖ ≤ ρ → (∫ x, exp (ℓ x (truth+h)-ℓ x truth) ∂ν) = 1)
    (hprojection : ∀ h : V, MemLp (fun x ↦ ⟪S x truth,h⟫) 2 ν)
    (hmean : ∀ h : V, (∫ x, ⟪S x truth,h⟫ ∂ν) = 0)
    (hsecond : ∀ h : V, (∫ x, ⟪S x truth,h⟫^2 ∂ν) = ⟪J h,h⟫) :
    ∀ ε > (0:ℝ), ∃ δ > (0:ℝ), ∀ h : V, h∈C → ‖h‖ ≤ ρ → ‖h‖ < δ →
      |(∫ x, shellResidual ℓ (fun x ↦ S x truth) truth h x ∂ν) +
        ⟪J h,h⟫/2| ≤ ε*‖h‖^2 := by
  let score := fun x ↦ S x truth
  let Δ (h : V) (x : T) := ℓ x (truth+h)-ℓ x truth
  have hder' : ∀ᵐ x ∂ν, HasFDerivWithinAt (fun h ↦ Δ h x) (innerSL ℝ (score x)) C 0 := by
    filter_upwards [hder] with x hx
    apply HasFDerivAt.hasFDerivWithinAt
    rw [hasFDerivAt_iff_isLittleO]
    simpa [Δ, score] using hasFDerivAt_iff_isLittleO_nhds_zero.mp hx
  have hΔm (h : V) : Measurable (Δ h) := (hℓ _).sub (hℓ _)
  intro ε he
  obtain ⟨δ, hδ, hq⟩ := exp_integral_expansion_within C (fun x h ↦ Δ h x) score J hρ
    (fun x ↦ by simp [Δ]) hΔm hder' hscore B D hB hBint henv hcontrast hDint hD
    hprojection hsecond ε he
  refine ⟨δ, hδ, fun h hc hh hh' ↦ ?_⟩
  have hΔint : Integrable (Δ h) ν :=
    (hBint.mul_const ‖h‖).mono' (hΔm h).aestronglyMeasurable (ae_of_all _ fun x ↦ by
      simpa [Real.norm_eq_abs, Δ] using hcontrast h hc hh x)
  have hR : (∫ x, shellResidual ℓ score truth h x ∂ν) = ∫ x, Δ h x ∂ν := by
    unfold shellResidual
    rw [integral_sub hΔint ((hprojection h).integrable (by norm_num)), hmean, sub_zero]
  have hq' := hq h hc hh hh'
  have hn : (∫ x, exp (Δ h x) ∂ν) = 1 := hnormal h hc hh
  rw [hn, sub_self, zero_sub, ← neg_add', abs_neg] at hq'
  rw [hR]
  exact hq'

end Asymptotics.Chaining
end
