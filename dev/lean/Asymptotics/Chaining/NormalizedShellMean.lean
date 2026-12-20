module

public import Asymptotics.Chaining.NormalizedFaceMean
public import Asymptotics.Held.ProjectionCLT

set_option linter.style.header false

public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open Asymptotics.Chaining
open scoped ENNReal NNReal

namespace Asymptotics.Chaining

variable {d : ℕ} {T : Type*} [MeasurableSpace T] {ν : Measure T} [IsProbabilityMeasure ν]
local notation "V" => EuclideanSpace ℝ (Fin d)

/-- The population quadratic expansion follows from normalization and C1
score domination, without differentiating the moving-join Hessian.
The density-ratio-square bound is required only for the Taylor integral,
not for the empirical-process shell. -/
theorem normalized_mean_expansion (truth : V) (ℓ : T → V → ℝ)
    (S : T → V → V) (J : V →L[ℝ] V) {ρ : ℝ} (hρ : 0 < ρ)
    (hℓ : ∀ q, Measurable (fun x ↦ ℓ x q))
    (hder : ∀ x q, q ∈ Metric.closedBall truth ρ →
      HasFDerivAt (ℓ x) (innerSL ℝ (S x q)) q)
    (hscore : Measurable (fun x ↦ S x truth))
    (B D : T → ℝ) (hB : ∀ x, 0 ≤ B x) (hBint : Integrable B ν)
    (henv : ∀ x q, q ∈ Metric.closedBall truth ρ → ‖S x q‖ ≤ B x)
    (hDint : Integrable D ν)
    (hD : ∀ h : V, ‖h‖ ≤ ρ → ∀ x : T,
      ((1+exp (ℓ x (truth+h)-ℓ x truth))/2)*(B x)^2+(B x)^2/2 ≤ D x)
    (hnormal : ∀ h : V, ‖h‖ ≤ ρ → (∫ x, exp (ℓ x (truth+h)-ℓ x truth) ∂ν) = 1)
    (hprojection : ∀ h : V, MemLp (fun x ↦ ⟪S x truth,h⟫) 2 ν)
    (hmean : ∀ h : V, (∫ x, ⟪S x truth,h⟫ ∂ν) = 0)
    (hsecond : ∀ h : V, (∫ x, ⟪S x truth,h⟫^2 ∂ν) = ⟪J h,h⟫) :
    ∀ ε > (0:ℝ), ∃ δ > (0:ℝ), ∀ h : V, ‖h‖ ≤ ρ → ‖h‖ < δ →
      |(∫ x, shellResidual ℓ (fun x ↦ S x truth) truth h x ∂ν) +
        ⟪J h,h⟫/2| ≤ ε*‖h‖^2 := by
  have hθ := Metric.mem_closedBall_self (x := truth) hρ.le
  intro ε he
  obtain ⟨δ, hδ, hq⟩ := normalized_mean_expansion_within univ truth ℓ S J hρ hℓ
    (ae_of_all _ fun x ↦ hder x truth hθ) hscore B D hB hBint (fun x ↦ henv x truth hθ)
    (fun h _ hh x ↦ by
      have he := (convex_closedBall truth ρ).norm_image_sub_le_of_norm_hasFDerivWithin_le
        (fun p hp ↦ (hder x p hp).hasFDerivWithinAt)
        (fun p hp ↦ by rw [innerSL_apply_norm]; exact henv x p hp) hθ
        (show truth + h ∈ Metric.closedBall truth ρ by
          rwa [Metric.mem_closedBall, dist_eq_norm, add_sub_cancel_left])
      simpa [Real.norm_eq_abs, add_sub_cancel_left] using he)
    hDint (fun h _ ↦ hD h) (fun h _ ↦ hnormal h) hprojection hmean hsecond ε he
  exact ⟨δ, hδ, fun h hh hh' ↦ hq h (mem_univ h) hh hh'⟩

/-- Assemble the dimension-independent shell witness from a normalized
C1 model and its score moments. The dimension restriction occurs only
when the empirical shell theorem is invoked. -/
theorem normalized_shell_witness (k : ℕ) (hk : k = 2 ∨ k = 4 ∨ k = 6)
    (p : InteriorPoint V) (ℓ : T → V → ℝ) (S : T → V → V)
    (I : Matrix (Fin d) (Fin d) ℝ) (hmom : ScoreMoments ν (fun x ↦ S x p.truth) I)
    (hscoreLp : MemLp (fun x ↦ S x p.truth) 2 ν)
    {ρ : ℝ} (hρ : 0 < ρ) (hball : Metric.closedBall p.truth ρ ⊆ p.domain)
    (hℓ : ∀ q, Measurable (fun x ↦ ℓ x q))
    (hm : ∀ q, Measurable (fun x ↦ S x q))
    (hder : ∀ x q, q ∈ Metric.closedBall p.truth ρ →
      HasFDerivAt (ℓ x) (innerSL ℝ (S x q)) q)
    (hc : ∀ x, ContinuousOn (S x) (Metric.closedBall p.truth ρ))
    (B D : T → ℝ) (hB : ∀ x, 0 ≤ B x) (hBLp : MemLp B k ν)
    (henv : ∀ x q, q ∈ Metric.closedBall p.truth ρ → ‖S x q‖ ≤ B x)
    (hDint : Integrable D ν)
    (hD : ∀ h : V, ‖h‖ ≤ ρ → ∀ x : T,
      ((1+exp (ℓ x (p.truth+h)-ℓ x p.truth))/2)*(B x)^2+(B x)^2/2 ≤ D x)
    (hnormal : ∀ h : V, ‖h‖ ≤ ρ → (∫ x, exp (ℓ x (p.truth+h)-ℓ x p.truth) ∂ν) = 1) :
    ∃ J : V ≃L[ℝ] V, (J : V →L[ℝ] V) = Matrix.toEuclideanCLM (𝕜 := ℝ) I ∧
      Nonempty (ShellLocalLikelihood k ν p ℓ (fun x ↦ S x p.truth) J) := by
  let op := Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin d)
  let J : V ≃L[ℝ] V := ContinuousLinearEquiv.equivOfInverse (op I) (op I⁻¹)
    (Held.op_inv_left hmom.posDef) (Held.op_inv_right hmom.posDef)
  obtain ⟨L,hbound,hvanish,hfields⟩ := shell_fields_of_score (ν := ν) (θ := p.truth) k hk hρ ℓ S
    hℓ hm (fun x q hq ↦ (hder x q hq).hasFDerivWithinAt) hc B hBLp henv
  refine ⟨J,rfl,⟨⟨⟨ρ,hρ,hball,hmom.measurable_score,hscoreLp,hmom.centered,?_,?_,?_⟩,
    L,hbound,hvanish,
    fun r hr hrρ ↦ (hfields r hr hrρ).1,fun r hr hrρ ↦ (hfields r hr hrρ).2.1,
    fun r hr hrρ ↦ (hfields r hr hrρ).2.2.1,fun r hr hrρ ↦ (hfields r hr hrρ).2.2.2,hk⟩⟩⟩
  · apply normalized_mean_expansion p.truth ℓ S (op I) hρ hℓ hder
      hmom.measurable_score B D hB (hBLp.integrable (by exact_mod_cast (show 1 ≤ k by omega)))
      henv hDint hD hnormal
      hmom.square_integrable hmom.centered
    intro h
    have hv := hmom.variance h
    rw [variance_eq_sub (hmom.square_integrable h),hmom.centered h,
      zero_pow (by decide : 2 ≠ 0),sub_zero] at hv
    exact hv
  · intro x y
    exact (information_inner_comm hmom.posDef.isHermitian x y).trans (real_inner_comm _ _)
  · intro x hx
    have hne : x.ofLp ≠ 0 := fun h ↦ hx (by simpa using congrArg (WithLp.toLp 2) h)
    have hh := hmom.posDef.dotProduct_mulVec_pos hne
    change 0 < ⟪op I x,x⟫
    rw [real_inner_comm,Matrix.inner_toEuclideanCLM]
    exact hh

end Asymptotics.Chaining
end
