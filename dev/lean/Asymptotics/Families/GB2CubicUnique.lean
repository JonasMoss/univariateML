module

public import Asymptotics.Families.GB2CubicLikelihood
import Mathlib.Probability.Distributions.Gaussian.IsGaussianProcess.Basic

set_option linter.style.header false

/-! # Uniqueness of the limiting GB2 width on compact intervals

Regress the continuous Gaussian path on its increment across the
window. The regression coefficient is strictly increasing because
every positive smoothing layer is pointwise strictly increasing in
width. This also proves uniqueness with any continuous added drift.

## Deviations

Uniqueness on a compact window includes the possibility of an endpoint
maximum. This result does not address positivity of the maximizing width.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory Set
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift LeftGB2DoubleParetoExperiment RateupArgmaxUnique
noncomputable section

variable {A B T : ℝ}

theorem width_strict (hT : 0 < T) : StrictMono (width T) := by
  intro s t h
  have hs : (s : ℝ) < (t : ℝ) := h
  unfold width
  gcongr

theorem tilt_strict (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) :
    StrictMono (fun s ↦ covariance A B T s hi) := by
  intro s t h
  simp only [covariance,width_hi]
  exact cov_strict hA hB hT (width_bounds hT s).1 (width_strict hT h)

theorem tilt_cont (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) :
    Continuous (fun s ↦ covariance A B T s hi) := by
  simp only [covariance,width_hi,covKernel]
  apply Continuous.const_mul
  apply continuous_of_dominated (bound := fun x ↦ ((A+B)*T) * bump A B T x)
  · exact fun s ↦ ((bump_meas _ _ _).mul (bump_meas _ _ _)).aestronglyMeasurable
  · intro s
    filter_upwards with x
    obtain ⟨hs,hs'⟩ := width_bounds hT s
    obtain ⟨hb,hu⟩ := bump_bound hA hB hs x
    have ht := (bump_pos hA hB hT x).le
    rw [norm_of_nonneg (mul_nonneg hb ht)]
    exact mul_le_mul_of_nonneg_right (hu.trans
      (mul_le_mul_of_nonneg_left hs' (add_pos hA hB).le)) ht
  · exact (bump_integrable hA hB hT.le).const_mul _
  · exact ae_of_all _ fun x ↦ ((bump_cont A B x).comp (width_continuous T)).mul continuous_const

theorem Marginals.unique {Q : Measure Paths} [IsProbabilityMeasure Q]
    (hm : Marginals A B T Q) (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) (d : Paths) :
    ∀ᵐ f ∂Q, ∀ s t : Window, IsMaxOn (f+d : Paths) univ s →
      IsMaxOn (f+d : Paths) univ t → s=t := by
  obtain ⟨hG,hC⟩ := gaussian_marginals_process Q _ (cov_psd hA hB hT) hm
  let J := information A B * T^3
  have hJ : 0 < J := mul_pos (information_pos hA hB) (pow_pos hT _)
  have h0 (s) : covariance A B T s lo = 0 := by simp [covariance,covKernel]
  have hv : Var[fun f : Paths ↦ f hi - f lo;Q] = J := by
    rw [← covariance_self (by fun_prop : AEMeasurable (fun f : Paths ↦ f hi - f lo) Q)]
    have hh := covariance_sub_sub (hG.hasGaussianLaw_eval hi).memLp_two
      (hG.hasGaussianLaw_eval lo).memLp_two (hG.hasGaussianLaw_eval hi).memLp_two
      (hG.hasGaussianLaw_eval lo).memLp_two
    simp only [Pi.sub_def] at hh
    rw [hh,hC,hC,hC,hC,h0,h0]
    simp [covariance,width_hi,cov_diag hT.le,show covKernel A B 0 T = 0 by simp [covKernel],J]
  let g : Paths := ⟨fun s ↦ covariance A B T s hi / J,(tilt_cont hA hB hT).div_const J⟩
  have hg : StrictMono g := fun s t h ↦
    (div_lt_div_iff_of_pos_right hJ).mpr (tilt_strict hA hB hT h)
  apply gaussian_tilt_unique Q hG lo hi g d hg.injective (hv.symm ▸ hJ)
  intro s
  rw [covariance_fun_sub_right (hG.hasGaussianLaw_eval s).memLp_two
    (hG.hasGaussianLaw_eval hi).memLp_two (hG.hasGaussianLaw_eval lo).memLp_two,
    hC,hC,h0,sub_zero,hv]
  exact (div_mul_cancel₀ _ hJ.ne').symm

end
end Asymptotics.GB2Cubic
end
