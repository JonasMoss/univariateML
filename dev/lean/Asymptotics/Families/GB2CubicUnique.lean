module

public import Asymptotics.Families.GB2CubicLikelihood

set_option linter.style.header false

/-! # Uniqueness of the limiting GB2 width on compact intervals

Regress the continuous Gaussian path on its increment across the
window. The regression coefficient is strictly increasing because
every positive smoothing layer is pointwise strictly increasing in
width. This also proves uniqueness with any continuous added drift.
At widths T times the square of a shrinking scale the covariance with
any fixed width is of fourth order in that scale.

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

private theorem mass (A B : ℝ) {t : ℝ} (ht : 0 < t) :
    (∫ x, bump A B t x) = t^2 * ∫ x, bump A B 1 x := by
  have h := Measure.integral_comp_mul_left (bump A B t) t
  have he (x : ℝ) : bump A B t (t*x) = t*bump A B 1 x := by
    rw [bump_eq,bump_eq,layer,layer,mul_div_cancel_left₀ _ ht.ne',div_one]
    ring
  simp only [he, integral_const_mul,abs_of_pos (inv_pos.mpr ht),smul_eq_mul] at h
  rw [← mul_inv_cancel_left₀ ht.ne' (∫ x, bump A B t x),← h]
  ring

private theorem cov_bound (hA : 0 < A) (hB : 0 < B) {s t : ℝ} (hs : 0 ≤ s) (ht : 0 < t) :
    covKernel A B s t ∈ Set.Icc 0
      (peak A B * ((A+B)*s) * (t^2 * ∫ x, bump A B 1 x)) := by
  have hp : 0 < peak A B := by unfold peak; positivity
  unfold covKernel
  constructor
  · exact mul_nonneg hp.le (integral_nonneg fun x ↦
      mul_nonneg (bump_bound hA hB hs x).1 (bump_pos hA hB ht x).le)
  rw [← mass A B ht,mul_assoc (peak A B)]
  apply mul_le_mul_of_nonneg_left _ hp.le
  rw [← integral_const_mul]
  apply integral_mono (product_integrable hA hB hs ht.le)
    ((bump_integrable hA hB ht.le).const_mul _)
  exact fun x ↦ mul_le_mul_of_nonneg_right (bump_bound hA hB hs x).2 (bump_pos hA hB ht x).le

theorem cov_vanish (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) (s : Window) :
    Tendsto (fun n ↦ (radius n ^ 3)⁻¹ * covariance A B T s (near n)) atTop (𝓝 0) := by
  let K := peak A B * ((A+B)*width T s) * (T^2 * ∫ x, bump A B 1 x)
  have hh (n : ℕ) := cov_bound hA hB (width_bounds hT s).1
    (mul_pos hT (pow_pos (radius_pos n) 2))
  simp only [covariance,width_near]
  have ht : Tendsto (fun n ↦ radius n*K) atTop (𝓝 0) := by simpa using radius_limit.mul_const K
  refine squeeze_zero (fun n ↦ mul_nonneg (by positivity [radius_pos n]) (hh n).1) ?_ ht
  intro n
  have hr := radius_pos n
  refine (mul_le_mul_of_nonneg_left (hh n).2 (inv_nonneg.mpr (pow_pos hr 3).le)).trans_eq ?_
  unfold K
  field_simp

theorem conditions (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) :
    CubicGaussian.Conditions T (information A B) (covariance A B T) :=
  ⟨cov_psd hA hB hT,by simp [covariance,covKernel],by simp [covariance,covKernel],
    fun s ↦ cov_diag (width_bounds hT s).1,tilt_cont hA hB hT,tilt_strict hA hB hT,
    cov_vanish hA hB hT⟩

theorem Marginals.unique {Q : Measure Paths} [IsProbabilityMeasure Q]
    (hm : Marginals A B T Q) (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) (d : Paths) :
    ∀ᵐ f ∂Q, ∀ s t : Window, IsMaxOn (f+d : Paths) univ s →
      IsMaxOn (f+d : Paths) univ t → s=t :=
  CubicGaussian.unique (conditions hA hB hT) hm hT (information_pos hA hB) d

end
end Asymptotics.GB2Cubic
end
