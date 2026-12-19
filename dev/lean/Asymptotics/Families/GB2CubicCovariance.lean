module

public import Asymptotics.Families.GB2CubicKernel

set_option linter.style.header false

/-! # The covariance of the GB2 smoothing process

After rescaling the integration variable by the common width step,
the only moving factor in a product of layers is the sharp density.
The same substitution controls increments uniformly down to zero.
Strict monotonicity of each layer gives an injective covariance
direction for the Gaussian maximum.

## Deviations

The two rate parameters and join are held at their true values.
-/

@[expose] public section
open Real Filter Topology MeasureTheory
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoMoment LeftGB2DoubleParetoDrift GB2DoubleParetoEnvelope
noncomputable section

def peak (A B : ℝ) := A*B/(A+B)

def covKernel (A B s t : ℝ) := peak A B * ∫ x, bump A B s x * bump A B t x

variable {A B s t T : ℝ}

theorem density_le (hA : 0 < A) (hB : 0 < B) (x : ℝ) :
    exp (limitLog A B 0 x) ≤ peak A B := by
  have h := density_scaled hA hB one_pos x
  rw [one_mul] at h
  rw [h]
  apply mul_le_of_le_one_right (by positivity)
  exact exp_le_one_iff.mpr (by
    have hp : 0 ≤ penalty A B x := by
      unfold penalty
      positivity [le_max_right (-x) 0,le_max_right x 0]
    linarith)

theorem exp_integrable (hT : 0 < T) : Integrable (fun x : ℝ ↦ exp (-|x|/T)) := by
  have h := Burr.integrable_abs_pow_exp 0 (inv_pos.mpr hT)
  simpa only [pow_zero,one_mul,neg_mul,← div_eq_inv_mul,neg_div] using h

theorem bump_pos (hA : 0 < A) (hB : 0 < B) (ht : 0 < t) (x : ℝ) : 0 < bump A B t x := by
  rw [bump_eq]
  exact mul_pos (add_pos hA hB) (mul_pos ht (kernel_pos _))

theorem bump_bound (hA : 0 < A) (hB : 0 < B) (ht : 0 ≤ t) (x : ℝ) :
    0 ≤ bump A B t x ∧ bump A B t x ≤ (A+B)*t := by
  rw [bump_eq]
  exact ⟨mul_nonneg (add_pos hA hB).le (layer_bounds ht x).1,
    mul_le_mul_of_nonneg_left (layer_bounds ht x).2 (add_pos hA hB).le⟩

theorem bump_meas (A B t : ℝ) : Measurable (bump A B t) := by
  unfold bump
  exact ((GB2DoubleParetoLayerDegenerate.residual_measurable _ _).const_mul _).const_mul _

@[simp] theorem bump_zero (A B x : ℝ) : bump A B 0 x = 0 := by simp [bump]

theorem bump_integrable (hA : 0 < A) (hB : 0 < B) (ht : 0 ≤ t) :
    Integrable (bump A B t) := by
  rcases ht.eq_or_lt with rfl|ht
  · rw [show bump A B 0 = fun _ ↦ 0 from funext (bump_zero A B)]
    exact integrable_zero _ _ _
  apply ((exp_integrable ht).const_mul ((A+B)*t)).mono' (bump_meas _ _ _).aestronglyMeasurable
  filter_upwards with x
  rw [norm_of_nonneg (bump_bound hA hB ht.le x).1,bump_eq,layer,← mul_assoc]
  apply mul_le_mul_of_nonneg_left _ (by positivity)
  simpa only [abs_div,abs_of_pos ht,neg_div] using kernel_bound (x/t)

theorem product_integrable (hA : 0 < A) (hB : 0 < B) (hs : 0 ≤ s) (ht : 0 ≤ t) :
    Integrable (fun x ↦ bump A B s x * bump A B t x) := by
  apply ((bump_integrable hA hB hs).mul_const ((A+B)*t)).mono'
    ((bump_meas _ _ _).mul (bump_meas _ _ _)).aestronglyMeasurable
  filter_upwards with x
  have h := (bump_bound hA hB hs x).1
  rw [Pi.mul_apply,norm_of_nonneg (mul_nonneg h (bump_bound hA hB ht x).1)]
  exact mul_le_mul_of_nonneg_left (bump_bound hA hB ht x).2 h

theorem cov_strict (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) (hs : 0 ≤ s) (hst : s < t) :
    covKernel A B s T < covKernel A B t T := by
  apply mul_lt_mul_of_pos_left _ (show 0 < peak A B by unfold peak; positivity)
  rw [← sub_pos,← integral_sub (product_integrable hA hB (hs.trans hst.le) hT.le)
    (product_integrable hA hB hs hT.le)]
  have hp (x : ℝ) : 0 < bump A B t x * bump A B T x - bump A B s x * bump A B T x := by
    apply sub_pos.mpr
    apply mul_lt_mul_of_pos_right _ (bump_pos hA hB hT x)
    rw [bump_eq,bump_eq]
    exact mul_lt_mul_of_pos_left (layer_mono hs hst x) (by positivity)
  rw [integral_pos_iff_support_of_nonneg (fun x ↦ (hp x).le)
    ((product_integrable hA hB (hs.trans hst.le) hT.le).sub (product_integrable hA hB hs hT.le))]
  simp [Function.support, (hp _).ne']

theorem substitute (A B : ℝ) {r : ℝ} (hr : 0 < r) (f g : ℝ → ℝ)
    (he : ∀ x, f (r * x) = r ^ 2 * g x) :
    (∫ x, f x ∂law A B) = r^3 * ∫ x, exp (limitLog A B 0 (r*x)) * g x := by
  rw [law_integral]
  have h := Measure.integral_comp_mul_left (fun x ↦ exp (limitLog A B 0 x)*f x) r
  simp only [he,abs_of_pos (inv_pos.mpr hr),smul_eq_mul,
    mul_left_comm (exp _) (r^2),integral_const_mul] at h
  rw [← mul_inv_cancel_left₀ hr.ne' (∫ x, exp (limitLog A B 0 x)*f x),← h]
  ring

theorem product_limit (hA : 0 < A) (hB : 0 < B) (hs : 0 ≤ s) (ht : 0 ≤ t) :
    Tendsto (fun r : ℝ ↦ (∫ x, bump A B (r*s) x * bump A B (r*t) x ∂law A B) / r^3)
      (𝓝[>] 0) (𝓝 (covKernel A B s t)) := by
  let g (x : ℝ) := bump A B s x * bump A B t x
  have hg : Integrable g := product_integrable hA hB hs ht
  have hd : Tendsto (fun r : ℝ ↦ ∫ x, exp (limitLog A B 0 (r*x)) * g x)
      (𝓝[>] 0) (𝓝 (∫ x, peak A B * g x)) := by
    apply tendsto_integral_filter_of_dominated_convergence (fun x ↦ peak A B * g x)
    · exact Eventually.of_forall fun r ↦
        ((continuous_exp.comp ((continuous_limit A B 0).comp
          (continuous_id.const_mul r))).aestronglyMeasurable.mul hg.aestronglyMeasurable)
    · filter_upwards with r
      filter_upwards with x
      have hp : 0 ≤ g x := mul_nonneg (bump_bound hA hB hs x).1 (bump_bound hA hB ht x).1
      rw [norm_of_nonneg (mul_nonneg (exp_pos _).le hp)]
      exact mul_le_mul_of_nonneg_right (density_le hA hB _) hp
    · exact hg.const_mul _
    · filter_upwards with x
      have he : exp (limitLog A B 0 (0*x)) = peak A B := by
        simp [limitLog,peak,exp_log (show 0 < A*B/(A+B) by positivity)]
      rw [← he]
      exact ((continuous_exp.comp ((continuous_limit A B 0).comp (continuous_id.mul_const x))).mul
        (continuous_const (y := g x))).continuousAt.continuousWithinAt
  rw [integral_const_mul] at hd
  apply hd.congr'
  filter_upwards [self_mem_nhdsWithin] with r hr
  have hr' : 0 < r := hr
  rw [substitute A B hr' _ g (by
    intro x
    simp only [g,bump_eq,layer_scale hr']
    ring),mul_div_cancel_left₀ _ (by positivity)]

end
end Asymptotics.GB2Cubic
end
