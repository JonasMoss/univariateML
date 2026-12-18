module

public import Asymptotics.Families.GB2CubicUnique

set_option linter.style.header false

/-! # Decorrelation across GB2 smoothing scales

Use widths T times the square of a shrinking scale. Their Gaussian
standard deviations are proportional to the cube of that scale.
The covariance with any fixed width is of fourth order, by integrating
the narrower layer and bounding the other by its maximum.

## Deviations

The index sequence is chosen for the proof of positive gain. It need
not exhaust a dense subset of the width interval.
-/

@[expose] public section
open Real Filter Topology MeasureTheory
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift
noncomputable section

def radius (n : ℕ) := 1/((n : ℝ)+1)

theorem radius_pos (n : ℕ) : 0 < radius n := by unfold radius; positivity

theorem radius_limit : Tendsto radius atTop (𝓝 0) :=
  tendsto_one_div_add_atTop_nhds_zero_nat

def near (n : ℕ) : Window := ⟨2 * radius n ^ 2 - 1,by
  have hp := radius_pos n
  have hl : radius n ≤ 1 := (div_le_one (by positivity)).mpr (by linarith)
  rw [Metric.mem_closedBall,Real.dist_eq,sub_zero,abs_le]
  constructor <;> nlinarith⟩

theorem width_near (T : ℝ) (n : ℕ) : width T (near n) = T * radius n ^ 2 := by
  unfold width near
  dsimp
  ring

variable {A B T : ℝ}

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

end
end Asymptotics.GB2Cubic
end
