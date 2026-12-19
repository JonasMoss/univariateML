module

public import Asymptotics.Families.HuberCoreLikelihood

set_option linter.style.header false

/-! # Covariance geometry of the Laplace core

The covariance at the right endpoint is a strictly increasing
direction. Strictness follows already at the center by continuity.
The mixed covariance is at most quadratic in the smaller width.

## Deviations

The covariance is written as half a full-line integral of even
functions, equivalently a positive half-line integral.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped NNReal
namespace Asymptotics.HuberCore
open HuberLaplaceWindow LeftHuberLaplaceMoments LeftHuberLaplaceExperiment
open LeftHuberLaplaceFDD
open GB2Cubic (Window Paths width step lo hi width_bounds width_continuous step_limit
  step_cube step_pos step_nonneg scaled_width width_lo width_hi width_strict best best_max
  best_measurable outcome outcome_continuous radius radius_pos radius_limit near width_near)
noncomputable section

attribute [local instance] LeftHuberLaplaceMoments.probability

variable {s t T : ℝ}

theorem cov_diag (hs : 0 ≤ s) : cov s s = (1/20) * s^3 := by
  rcases hs.eq_or_lt with rfl|h
  · simp [cov]
  have h₂ := (cross_contrast h h)
  have ht : Tendsto (fun w : ℝ ↦ w*s) (𝓝[>] 0) (𝓝[>] 0) := by
    refine tendsto_nhdsWithin_iff.mpr ⟨?_,?_⟩
    · simpa using (tendsto_id.mono_left (show 𝓝[>] (0:ℝ) ≤ 𝓝 0 from
        nhdsWithin_le_nhds)).mul_const s
    filter_upwards [self_mem_nhdsWithin] with w hw
    exact mul_pos hw h
  refine tendsto_nhds_unique h₂ (((contrast_second.comp ht).mul_const (s^3)).congr' ?_)
  filter_upwards [self_mem_nhdsWithin] with w hw
  have hw' : 0 < w := hw
  simp only [Function.comp_apply,sq]
  field_simp

theorem zero_value (hs : 0 ≤ s) : bump s 0 = s/2 := by
  rcases hs.eq_or_lt with rfl|h
  · simp
  simp only [bump,abs_zero,ite_eq_left h.le,sub_zero]
  field_simp

theorem product_int (hs : 0 ≤ s) (ht : 0 ≤ t) :
    Integrable (fun x ↦ bump s x * bump t x) := by
  rcases hs.eq_or_lt with rfl|hs
  · simp
  rcases ht.eq_or_lt with rfl|ht
  · simp
  exact product_integrable hs ht

theorem cov_strict (hT : 0 < T) (hs : 0 ≤ s) (hst : s < t) : cov s T < cov t T := by
  have ht := hs.trans hst.le
  apply mul_lt_mul_of_pos_left _ (by norm_num : (0:ℝ) < 1/2)
  rw [← sub_pos,← integral_sub (product_int ht hT.le) (product_int hs hT.le)]
  refine integral_pos_of_integrable_nonneg_ne_zero
    (((bump_obs ht).mul (bump_obs hT.le)).sub ((bump_obs hs).mul (bump_obs hT.le)))
    ((product_int ht hT.le).sub (product_int hs hT.le)) ?_ (x := 0) ?_
  · intro x
    change 0 ≤ bump t x * bump T x - bump s x * bump T x
    rw [← sub_mul]
    exact mul_nonneg (change_bounds hs hst.le x).1 (bump_nonneg hT x)
  rw [zero_value hs,zero_value ht,zero_value hT.le,← sub_mul]
  exact (mul_pos (by linarith) (by positivity)).ne'

theorem tilt_strict (hT : 0 < T) : StrictMono (fun s ↦ covariance T s hi) := by
  intro s t h
  simp only [covariance,width_hi]
  exact cov_strict hT (width_bounds hT s).1 (width_strict hT h)

theorem tilt_cont (hT : 0 < T) : Continuous (fun s ↦ covariance T s hi) := by
  simp only [covariance,width_hi,cov]
  apply Continuous.const_mul
  apply continuous_of_dominated (bound := fun x ↦ bump T x * bump T x)
  · exact fun s ↦ ((bump_obs (width_bounds hT s).1).mul
      (bump_continuous hT)).aestronglyMeasurable
  · intro s
    filter_upwards with x
    obtain ⟨hs,hs'⟩ := width_bounds hT s
    rw [norm_of_nonneg (mul_nonneg (bounds hs x).1 (bump_nonneg hT x))]
    exact mul_le_mul_of_nonneg_right (sub_nonneg.mp (change_bounds hs hs' x).1)
      (bump_nonneg hT x)
  · exact product_int hT.le hT.le
  · exact ae_of_all _ fun x ↦ (bump_path (width_continuous T)
      (fun s ↦ (width_bounds hT s).1) x).mul continuous_const

theorem cov_bound (hs : 0 ≤ s) (ht : 0 < t) :
    cov s t ∈ Icc 0 (s * t^2 / 4) := by
  have hp (x : ℝ) := mul_nonneg (bounds hs x).1 (bump_nonneg ht x)
  refine ⟨mul_nonneg (by norm_num : (0:ℝ) ≤ 1/2) (integral_nonneg hp),?_⟩
  let c := s/2 * (t/2)
  have hi : IntegrableOn (fun _ : ℝ ↦ c) (Icc (-t) t) volume :=
    integrableOn_const measure_Icc_lt_top.ne
  have h := (integrable_indicator_iff measurableSet_Icc).mpr hi
  unfold cov
  refine (mul_le_mul_of_nonneg_left (integral_mono (product_int hs ht.le) h ?_)
    (by norm_num : (0:ℝ) ≤ 1/2)).trans_eq ?_
  · intro x
    by_cases hx : |x| ≤ t
    · rw [indicator_of_mem (abs_le.mp hx)]
      exact mul_le_mul (bounds hs x).2 (bump_le_half ht x) (bump_nonneg ht x) (by positivity)
    rw [indicator_of_notMem (fun h ↦ hx (abs_le.mpr h))]
    simp only [show bump t x = 0 from ite_eq_right hx,mul_zero,le_refl]
  rw [integral_indicator measurableSet_Icc,setIntegral_const,smul_eq_mul,
    Real.volume_real_Icc_of_le (by linarith)]
  unfold c
  ring

theorem cov_vanish (hT : 0 < T) (s : Window) :
    Tendsto (fun n ↦ (radius n ^ 3)⁻¹ * covariance T s (near n)) atTop (𝓝 0) := by
  let K := width T s * T^2 / 4
  have hh (n : ℕ) := cov_bound (width_bounds hT s).1
    (mul_pos hT (pow_pos (radius_pos n) 2))
  simp only [covariance,width_near]
  have ht : Tendsto (fun n ↦ radius n*K) atTop (𝓝 0) := by simpa using radius_limit.mul_const K
  refine squeeze_zero (fun n ↦ mul_nonneg (by positivity [radius_pos n]) (hh n).1) ?_ ht
  intro n
  have hr := radius_pos n
  refine (mul_le_mul_of_nonneg_left (hh n).2 (inv_nonneg.mpr (pow_pos hr 3).le)).trans_eq ?_
  unfold K
  field_simp

end
end Asymptotics.HuberCore
end
