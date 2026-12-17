module

public import Asymptotics.Families.NIGNormalScaled
public import Asymptotics.Families.NIGNormalAttain
import Mathlib.Tactic

set_option linter.style.header false

/-! # Root-n localization at the NIG normal corner

The one-sided likelihood expansion costs one quarter of the information
lower bound. The remaining quadratic term dominates the score and the
unit gap allowed by comparison with the Gaussian truth.

## Deviations

This is a uniform conditional statement on a bounded score window.
A separate consistency argument must put all near maximizers in the
fixed neighborhood where the one-sided expansion applies.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.NIGNormalFit
open NIGNormalDecision NIGBoundaryNormalInformation

private theorem norm_bound {z v : V} {M L : ℝ} (hz : ‖z‖ ≤ M) (hl : -1 ≤ L)
    (hu : L - objective z v ≤ curvature / 4 * ‖v‖ ^ 2) :
    ‖v‖ ≤ max 1 (4 * (M + 1) / curvature) := by
  rcases le_or_gt ‖v‖ 1 with hv | hv
  · exact le_max_of_le_left hv
  apply le_max_of_le_right
  apply (le_div_iff₀ curvature_pos).mpr
  apply le_of_mul_le_mul_right _ (show 0 < ‖v‖ by linarith)
  have hi := (real_inner_le_norm z v).trans (mul_le_mul_of_nonneg_right hz (norm_nonneg v))
  unfold objective at hu
  nlinarith only [hu,hi,hl,curved v,hv]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem rate (m : Mask) (s : IIDSample P (gaussianReal 0 1)) {M : ℝ} (hM : 0 < M) :
    ∃ δ > 0, ∃ R > 0, ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ‖normalizedScore s score n ω‖ ≤ M →
      (∀ p, Close m s n ω p → ‖coords p‖ < δ) →
      ∀ p, Close m s n ω p → ‖√(n : ℝ) • coords p‖ ≤ R := by
  obtain ⟨r,hr,C,hC,hc⟩ := cubic
  have hε : 0 < curvature / 4 := div_pos curvature_pos (by norm_num)
  obtain ⟨δ,hd,hu⟩ := upper (global_upper hr hC hc) s hε
  refine ⟨δ,hd,max 1 (4 * (M + 1) / curvature),
    (div_pos (by positivity) curvature_pos).trans_le (le_max_right _ _),?_⟩
  filter_upwards [hu,close_truth m s] with ω hu ht
  filter_upwards [hu,ht] with n hu ht hz hloc p hp
  apply norm_bound hz _ (hu _ (coords_pos hp.1.1) (hloc p hp).le)
  simp only [ll,actual_eq hp.1.1,Finset.sum_sub_distrib]
  have h := ht p hp
  unfold sampleLogLikelihood at h
  linarith only [h]

end Asymptotics.NIGNormalFit
