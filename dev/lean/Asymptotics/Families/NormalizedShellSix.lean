module

public import Asymptotics.Families.NormalizedShellMean
public import Asymptotics.Families.SixthShell
public import Asymptotics.Singular.SkewNormalExpectation
import Mathlib.MeasureTheory.Integral.DominatedConvergence

set_option linter.style.header false

public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open Asymptotics.Chaining
open Asymptotics.Singular.SkewNormal (expQuotient expQuotient_continuousAt expQuotient_bound expQuotient_identity)
open scoped ENNReal NNReal

namespace Asymptotics.Chaining

variable {d : ℕ} {T : Type*} [MeasurableSpace T] {ν : Measure T} [IsProbabilityMeasure ν]
local notation "V" => EuclideanSpace ℝ (Fin d)

/-- Assemble the dimension-independent shell witness from a normalized
C1 model and its score moments. The dimension restriction occurs only
when the empirical shell theorem is invoked. -/
theorem normalized_shell_witness_six
    (p : InteriorPoint V) (ℓ : T → V → ℝ) (S : T → V → V)
    (I : Matrix (Fin d) (Fin d) ℝ) (hmom : ScoreMoments ν (fun x ↦ S x p.truth) I)
    (hscoreLp : MemLp (fun x ↦ S x p.truth) 2 ν)
    {ρ : ℝ} (hρ : 0 < ρ) (hball : Metric.closedBall p.truth ρ ⊆ p.domain)
    (hℓ : ∀ q, Measurable (fun x ↦ ℓ x q))
    (hm : ∀ q, Measurable (fun x ↦ S x q))
    (hder : ∀ x q, q ∈ Metric.closedBall p.truth ρ →
      HasFDerivAt (ℓ x) (innerSL ℝ (S x q)) q)
    (hc : ∀ x, ContinuousOn (S x) (Metric.closedBall p.truth ρ))
    (B D : T → ℝ) (hB : ∀ x, 0 ≤ B x) (hBLp : MemLp B 6 ν)
    (henv : ∀ x q, q ∈ Metric.closedBall p.truth ρ → ‖S x q‖ ≤ B x)
    (hDint : Integrable D ν)
    (hD : ∀ h : V, ‖h‖ ≤ ρ → ∀ x : T,
      ((1+exp (ℓ x (p.truth+h)-ℓ x p.truth))/2)*(B x)^2+(B x)^2/2 ≤ D x)
    (hnormal : ∀ h : V, ‖h‖ ≤ ρ → (∫ x, exp (ℓ x (p.truth+h)-ℓ x p.truth) ∂ν) = 1) :
    ∃ J : V ≃L[ℝ] V, (J : V →L[ℝ] V) = Matrix.toEuclideanCLM (𝕜 := ℝ) I ∧
      Nonempty (ShellSixLocalLikelihood ν p ℓ (fun x ↦ S x p.truth) J) := by
  let op := Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin d)
  have hunit := (Matrix.isUnit_iff_isUnit_det I).mp hmom.posDef.isUnit
  have hmid (x : V) : op I (op I⁻¹ x) = x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv _ hunit,map_one]
    rfl
  have hleft (x : V) : op I⁻¹ (op I x) = x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.nonsing_inv_mul _ hunit,map_one]
    rfl
  let J : V ≃L[ℝ] V := ContinuousLinearEquiv.equivOfInverse (op I) (op I⁻¹) hleft hmid
  obtain ⟨L,hbound,hvanish,hfields⟩ := shell_fields_of_score_six (ν := ν) (θ := p.truth) hρ ℓ S
    hℓ hm (fun x q hq ↦ (hder x q hq).hasFDerivWithinAt) hc B hBLp henv
  refine ⟨J,rfl,⟨⟨ρ,hρ,hball,hmom.measurable_score,hscoreLp,hmom.centered,L,hbound,hvanish,
    fun r hr hrρ ↦ (hfields r hr hrρ).1,fun r hr hrρ ↦ (hfields r hr hrρ).2.1,
    fun r hr hrρ ↦ (hfields r hr hrρ).2.2.1,fun r hr hrρ ↦ (hfields r hr hrρ).2.2.2,
    ?_,?_,?_⟩⟩⟩
  · apply normalized_mean_expansion p.truth ℓ S (op I) hρ hℓ hder
      hmom.measurable_score B D hB (hBLp.integrable (by norm_num)) henv hDint hD hnormal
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
