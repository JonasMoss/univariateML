module

public import Asymptotics.Inference.Observed

set_option linter.style.header false

/-!
# Relative error of the gradient at a consistent estimate

The empirical Hessian is uniformly close to its expectation at truth
on a sufficiently small ball. The mean value bound controls the error
in the linearized score by a small multiple of the scaled displacement.
No stationarity condition is needed, so the estimate can lie on a face.

## Deviations

The likelihood derivatives are taken on an ambient open neighborhood.
The estimator only needs consistency. The bound is relative, and
there is no assumption of tightness on the root sample size scale.
-/

public section

open Set Filter Topology MeasureTheory

namespace Asymptotics.LocalLikelihood

variable {Ω X E : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  [NormedAddCommGroup E] [InnerProductSpace ℝ E] [FiniteDimensional ℝ E]
  [MeasurableSpace E] [BorelSpace E] {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}
  {p : InteriorPoint E} {L : X → E → ℝ} {g : X → E → E} {H : X → E → E →L[ℝ] E}

/-- Relative score expansion at an arbitrary consistent estimator. -/
theorem gradient_remainder (h : LocalLikelihood (ν := ν) p L g H)
    (s : IIDSample P ν) (m : EstimatorSequence Ω E) (hcons : Consistent P m.estimate p.truth)
    (J : E →L[ℝ] E) (hm : (∫ x, H x p.truth ∂ν) = -J) (ε : ℝ) (hε : 0 < ε) :
    Tendsto (fun n ↦ P {ω | ¬ ‖normalizedScore s (fun y ↦ g y (m.estimate n ω)) n ω -
      (normalizedScore s (fun y ↦ g y p.truth) n ω - J (rootNError m.estimate p.truth n ω))‖ ≤
      ε * ‖rootNError m.estimate p.truth n ω‖}) atTop (𝓝 0) := by
  obtain ⟨r, hr, hrad, hu⟩ := h.uniform_hessian_near_truth s J hm hε
  have ht := hu.add ((tendstoInMeasure_iff_dist.mp hcons) r hr)
  rw [zero_add] at ht
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  apply le_trans _ (measure_union_le _ _)
  apply measure_mono
  intro ω hω
  by_contra hc
  obtain ⟨hclose,hnear⟩ := not_or.mp hc
  let y := m.estimate n ω
  let D := Metric.closedBall p.truth r
  have hy : y ∈ D := Metric.mem_closedBall.mpr (le_of_not_ge hnear)
  let F (z : E) := empiricalMean s (fun x ↦ g x z) n ω + J z
  let B (z : E) := empiricalMean s (fun x ↦ H x z) n ω + J
  have hd (z : E) (hz : z ∈ D) : HasFDerivWithinAt F (B z) D z :=
    (((HasFDerivAt.fun_sum (u := Finset.range n) fun i _ ↦ h.deriv_gradient
      (s.obs i ω) z (Metric.closedBall_subset_closedBall hrad hz)).const_smul (n : ℝ)⁻¹).add
      J.hasFDerivAt).hasFDerivWithinAt
  have hb (z : E) (hz : z ∈ D) : ‖B z‖ ≤ ε :=
    le_of_not_ge fun he ↦ hclose ⟨z,hz,he⟩
  have hmv := Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le hd hb
    (convex_closedBall _ _) (Metric.mem_closedBall_self hr.le) hy
  have hscale : Real.sqrt (n : ℝ) * (n : ℝ)⁻¹ = (Real.sqrt (n : ℝ))⁻¹ := by
    have hn' : (0 : ℝ) < n := by exact_mod_cast hn
    have hs := Real.sq_sqrt hn'.le
    have hpos := Real.sqrt_pos.mpr hn'
    field_simp
    nlinarith
  have heq : normalizedScore s (fun x ↦ g x y) n ω -
      (normalizedScore s (fun x ↦ g x p.truth) n ω - J (rootNError m.estimate p.truth n ω)) =
      Real.sqrt (n : ℝ) • (F y - F p.truth) := by
    simp only [F, empiricalMean, smul_sub, smul_add, smul_smul, hscale, normalizedScore,
      rootNError, map_smul, map_sub, y]
    abel
  apply hω
  rw [heq, norm_smul, Real.norm_of_nonneg (Real.sqrt_nonneg _)]
  refine (mul_le_mul_of_nonneg_left hmv (Real.sqrt_nonneg _)).trans ?_
  rw [rootNError, norm_smul, Real.norm_of_nonneg (Real.sqrt_nonneg _), mul_left_comm]

end Asymptotics.LocalLikelihood
end
