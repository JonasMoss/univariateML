module

public import Asymptotics.Families.GB2CubicCovariance

set_option linter.style.header false

/-! # Joint moments of the actual GB2 log likelihood ratios

The exact log normalizer and the mean of each smoothing layer are of
second order in its width. Their products disappear on the cubic scale.
Consequently the uncentered mixed second moment has the same limit as
the mixed layer moment. At zero width the sharp contrast is exactly zero.

## Deviations

The location and both rates are fixed. Widths may include zero.
-/

@[expose] public section
open Real Filter Topology MeasureTheory
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoMoment LeftGB2DoubleParetoDrift GB2DoubleParetoEnvelope
open LeftGB2DoubleParetoExperiment
noncomputable section

def offset (A B w : ℝ) := correction (A*w) (B*w)
def ratio (A B w x : ℝ) := offset A B w - bump A B w x

variable {A B s t : ℝ}

@[simp] theorem ratio_zero (A B x : ℝ) : ratio A B 0 x = 0 := by
  simp [ratio,offset,correction_zero]

theorem ratio_eq (hA : 0 < A) (hB : 0 < B) (ht : 0 < t) (x : ℝ) :
    ratio A B t x = GB2LogLaw.logDensity 0 t⁻¹ (A*t) (B*t) x - limitLog A B 0 x :=
  (contrast_split hA hB ht x).symm

theorem ratio_normalized (hA : 0 < A) (hB : 0 < B) (ht : 0 ≤ t) :
    (∫ x, exp (ratio A B t x) ∂law A B) = 1 := by
  let _ := probability hA hB
  rcases ht.eq_or_lt with rfl|ht
  · simp
  simp_rw [ratio_eq hA hB ht]
  exact contrast_normalized hA hB ht

theorem layer_two (hA : 0 < A) (hB : 0 < B) (ht : 0 ≤ t) :
    MemLp (bump A B t) 2 (law A B) := by
  let _ := probability hA hB
  exact MemLp.of_bound (bump_meas _ _ _).aestronglyMeasurable ((A+B)*t)
    (ae_of_all _ fun x ↦ by
      rw [norm_of_nonneg (bump_bound hA hB ht x).1]
      exact (bump_bound hA hB ht x).2)

theorem ratio_two (hA : 0 < A) (hB : 0 < B) (ht : 0 ≤ t) :
    MemLp (ratio A B t) 2 (law A B) := by
  let _ := probability hA hB
  exact (memLp_const _).sub (layer_two hA hB ht)

theorem ratio_mean (hA : 0 < A) (hB : 0 < B) (ht : 0 ≤ t) :
    (∫ x, ratio A B t x ∂law A B) = offset A B t - ∫ x, bump A B t x ∂law A B := by
  let _ := probability hA hB
  rw [show ratio A B t = fun x ↦ offset A B t - bump A B t x from rfl,
    integral_sub (integrable_const _) ((layer_two hA hB ht).integrable (by norm_num))]
  simp

private theorem second_order {f : ℝ → ℝ} {L : ℝ} (hf : f 0 = 0)
    (h : Tendsto (fun r ↦ f r / r ^ 2) (𝓝[>] 0) (𝓝 L)) (ht : 0 ≤ t) :
    Tendsto (fun r ↦ f (r*t) / r^2) (𝓝[>] 0) (𝓝 (L*t^2)) := by
  rcases ht.eq_or_lt with rfl|ht
  · simp [hf]
  have hr : Tendsto (fun r ↦ r*t) (𝓝[>] 0) (𝓝[>] 0) := by
    apply tendsto_nhdsWithin_iff.mpr
    exact ⟨by simpa using (tendsto_nhdsWithin_of_tendsto_nhds
      (s := Set.Ioi (0:ℝ)) (show Tendsto (fun r : ℝ ↦ r*t) (𝓝 0) (𝓝 (0*t)) from
        (tendsto_id.mul_const t))), eventually_mem_nhdsWithin.mono fun _ hx ↦ mul_pos hx ht⟩
  apply ((h.comp hr).mul_const (t^2)).congr'
  filter_upwards [self_mem_nhdsWithin] with r hr'
  have hp : 0 < r := hr'
  simp only [Function.comp_apply]
  field_simp

private theorem product_eq (hA : 0 < A) (hB : 0 < B) (hs : 0 ≤ s) (ht : 0 ≤ t) :
    (∫ x, ratio A B s x * ratio A B t x ∂law A B) =
      (∫ x, bump A B s x * bump A B t x ∂law A B) + offset A B s * offset A B t -
      offset A B s * (∫ x, bump A B t x ∂law A B) -
      offset A B t * (∫ x, bump A B s x ∂law A B) := by
  let _ := probability hA hB
  have hu := layer_two hA hB hs
  have hv := layer_two hA hB ht
  have hi := (hu.integrable_mul hv).add (integrable_const (offset A B s * offset A B t))
  have hj := (hv.integrable (by norm_num)).const_mul (offset A B s)
  have hk := (hu.integrable (by norm_num)).const_mul (offset A B t)
  have he (x : ℝ) : ratio A B s x * ratio A B t x =
      bump A B s x * bump A B t x + offset A B s * offset A B t -
      offset A B s * bump A B t x - offset A B t * bump A B s x := by unfold ratio; ring
  simp_rw [he]
  rw [integral_sub (f := fun x ↦ bump A B s x * bump A B t x + offset A B s * offset A B t -
        offset A B s * bump A B t x) (hi.sub hj) hk,
    integral_sub (f := fun x ↦ bump A B s x * bump A B t x + offset A B s * offset A B t) hi hj,
    integral_add (f := fun x ↦ bump A B s x * bump A B t x) (hu.integrable_mul hv)
      (integrable_const _),integral_const_mul,integral_const_mul]
  simp [integral_const_mul]

theorem ratio_cov (hA : 0 < A) (hB : 0 < B) (hs : 0 ≤ s) (ht : 0 ≤ t) :
    Tendsto (fun r : ℝ ↦ (∫ x, ratio A B (r*s) x * ratio A B (r*t) x ∂law A B) / r^3)
      (𝓝[>] 0) (𝓝 (covKernel A B s t)) := by
  have hc := fun {u} (hu : 0 ≤ u) ↦ second_order (f := offset A B)
    (by simp [offset,correction_zero]) (correction_scaled hA hB) hu
  have hm := fun {u} (hu : 0 ≤ u) ↦ second_order (f := fun w ↦ ∫ x, bump A B w x ∂law A B)
    (by simp) (bump_mean hA hB) hu
  have hr : Tendsto (fun r : ℝ ↦ r) (𝓝[>] 0) (𝓝 0) := tendsto_id.mono_left nhdsWithin_le_nhds
  have h := (((product_limit hA hB hs ht).add (hr.mul ((hc hs).mul (hc ht)))).sub
    (hr.mul ((hc hs).mul (hm ht)))).sub (hr.mul ((hc ht).mul (hm hs)))
  simp only [zero_mul,add_zero,sub_zero] at h
  apply h.congr'
  filter_upwards [self_mem_nhdsWithin] with r hr'
  have hp : 0 < r := hr'
  rw [product_eq hA hB (mul_nonneg hp.le hs) (mul_nonneg hp.le ht)]
  field_simp

theorem cov_diag (ht : 0 ≤ t) :
    covKernel A B t t = information A B * t^3 := by
  rcases ht.eq_or_lt with rfl|ht
  · simp [covKernel]
  have h := Measure.integral_comp_mul_left (fun x ↦ bump A B t x * bump A B t x) t
  have he (x : ℝ) : bump A B t (t*x) * bump A B t (t*x) = ((A+B)*t)^2 * kernel x^2 := by
    rw [bump_eq,layer,mul_div_cancel_left₀ _ ht.ne']
    ring
  simp only [he,integral_const_mul,abs_of_pos (inv_pos.mpr ht),smul_eq_mul] at h
  unfold covKernel peak information
  rw [← mul_inv_cancel_left₀ ht.ne' (∫ x, bump A B t x * bump A B t x),← h]
  ring

end
end Asymptotics.GB2Cubic
end
