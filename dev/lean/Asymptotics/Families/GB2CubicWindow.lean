module

public import Asymptotics.Families.GB2CubicContrast
public import Asymptotics.Families.RateupCompactCusp

set_option linter.style.header false

/-! # The cube-root width window

Index [0,T] linearly by the unit ball. At sample size n the fitted
reciprocal power is the index times n to the power minus one third.
Subtracting the normalizer leaves an increment with an integrable
square after the common change of variable.

## Deviations

The affine index maps the left endpoint to the sharp model. At
sample size zero the whole window is defined to be sharp.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoMoment LeftGB2DoubleParetoDrift GB2DoubleParetoEnvelope
noncomputable section

abbrev Window := Metric.closedBall (0 : ℝ) 1
def lo : Window := ⟨-1,by simp [Metric.mem_closedBall]⟩
def hi : Window := ⟨1,by simp [Metric.mem_closedBall]⟩

def width (T : ℝ) (s : Window) := T * (1 + (s : ℝ)) / 2

@[simp] theorem width_lo (T : ℝ) : width T lo = 0 := by simp [width,lo]
@[simp] theorem width_hi (T : ℝ) : width T hi = T := by simp [width,hi]; ring

def step (n : ℕ) := (n : ℝ) ^ (-(3 : ℝ)⁻¹)

theorem step_nonneg (n : ℕ) : 0 ≤ step n := by unfold step; positivity

theorem step_pos {n : ℕ} (hn : 0 < n) : 0 < step n := by unfold step; positivity

theorem step_cube {n : ℕ} (hn : 0 < n) : (n : ℝ)*step n^3 = 1 := by
  have h : 0 < (n : ℝ) := by exact_mod_cast hn
  unfold step
  rw [← rpow_mul_natCast h.le]
  norm_num
  rw [rpow_neg_one,mul_inv_cancel₀ h.ne']

theorem step_limit : Tendsto step atTop (𝓝[>] 0) := by
  apply tendsto_nhdsWithin_iff.mpr
  exact ⟨(tendsto_rpow_neg_atTop (by norm_num : 0 < (3 : ℝ)⁻¹)).comp
    tendsto_natCast_atTop_atTop,(eventually_gt_atTop 0).mono fun _ h ↦ step_pos h⟩

variable {A B T : ℝ}

theorem width_bounds (hT : 0 < T) (s : Window) : 0 ≤ width T s ∧ width T s ≤ T := by
  have h : |(s : ℝ)| ≤ 1 := by simpa only [Real.dist_eq,sub_zero] using
    (show dist (s : ℝ) 0 ≤ 1 from s.property)
  unfold width
  constructor <;> nlinarith [(abs_le.mp h).1,(abs_le.mp h).2]

theorem width_continuous (T : ℝ) : Continuous (width T) := by unfold width; fun_prop

def D (A B T : ℝ) (n : ℕ) (s : Window) := ratio A B (step n * width T s)

theorem D_meas (A B T : ℝ) (n : ℕ) (s : Window) : Measurable (D A B T n s) :=
  measurable_const.sub (bump_meas _ _ _)

theorem scaled_width (hT : 0 < T) (n : ℕ) (s : Window) :
    0 ≤ step n * width T s := mul_nonneg (step_nonneg n) (width_bounds hT s).1

private theorem layer_cont (x : ℝ) : Continuous (fun u ↦ layer u x) := by
  apply continuous_iff_continuousAt.mpr
  intro u
  by_cases hu : u = 0
  · subst u
    rw [ContinuousAt,layer_zero]
    have hl : Tendsto (fun t : ℝ ↦ |t|) (𝓝 0) (𝓝 0) := by simpa using (continuous_abs.tendsto (0:ℝ))
    refine squeeze_zero_norm (fun t ↦ ?_) hl
    · unfold layer
      rw [norm_mul,Real.norm_eq_abs,norm_of_nonneg (kernel_pos _).le]
      exact mul_le_of_le_one_right (abs_nonneg _) ((kernel_bound _).trans
        (exp_le_one_iff.mpr (neg_nonpos.mpr (abs_nonneg _))))
  unfold layer kernel
  fun_prop (disch := first | exact hu | positivity)

theorem bump_cont (A B x : ℝ) : Continuous (fun u ↦ bump A B u x) := by
  simp_rw [bump_eq]
  exact (layer_cont x).const_mul _

theorem offset_cont (hA : 0 < A) (hB : 0 < B) {w : ℝ} (hw : 0 ≤ w) :
    ContinuousAt (offset A B) w := by
  have hc {f : ℝ → ℝ} (hf : Continuous f) (hp : 0 < f w) :
      ContinuousAt (fun u ↦ log (Gamma (f u))) w :=
    ((hasDerivAt_Gamma_of_pos hp).continuousAt.comp hf.continuousAt).log
      (Gamma_pos_of_pos hp).ne'
  unfold offset correction
  exact ((hc (by fun_prop) (by positivity)).sub
    (hc (by fun_prop) (by positivity))).sub (hc (by fun_prop) (by positivity))

theorem D_cont (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) (n : ℕ) (x : ℝ) :
    Continuous (fun s ↦ D A B T n s x) := by
  apply continuous_iff_continuousAt.mpr
  intro s
  exact ((offset_cont hA hB (scaled_width hT n s)).sub (bump_cont A B x).continuousAt).comp
    (f := fun s ↦ step n * width T s)
    ((width_continuous T).const_mul (step n)).continuousAt

theorem ratio_bound (hA : 0 < A) (hB : 0 < B) {w : ℝ} (hw : 0 ≤ w) (x : ℝ) :
    |ratio A B w x| ≤ (A+B)*w := by
  let _ := probability hA hB
  have hi : Integrable (fun y ↦ exp (ratio A B w y)) (law A B) :=
    integrable_of_integral_eq_one (ratio_normalized hA hB hw)
  have hu : offset A B w ≤ (A+B)*w := by
    have hh := integral_mono (μ := law A B) (integrable_const (exp (offset A B w - (A+B)*w)))
      hi (fun y ↦ exp_le_exp.mpr (sub_le_sub_left (bump_bound hA hB hw y).2 _))
    rw [ratio_normalized hA hB hw] at hh
    exact sub_nonpos.mp (exp_le_one_iff.mp (by simpa using hh))
  have hl : 0 ≤ offset A B w := by
    have hh := integral_mono (μ := law A B) hi (integrable_const (exp (offset A B w)))
      (fun y ↦ exp_le_exp.mpr (sub_le_self _ (bump_bound hA hB hw y).1))
    rw [ratio_normalized hA hB hw] at hh
    exact one_le_exp_iff.mp (by simpa using hh)
  unfold ratio
  exact abs_le.mpr ⟨by linarith [(bump_bound hA hB hw x).2],
    by linarith [(bump_bound hA hB hw x).1]⟩

theorem D_bound (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) (n : ℕ) (s : Window) (x : ℝ) :
    |D A B T n s x| ≤ (A+B)*(step n*T) :=
  (ratio_bound hA hB (scaled_width hT n s) x).trans
    (mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left (width_bounds hT s).2
      (step_nonneg n)) (add_pos hA hB).le)

theorem D_mean (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) (n : ℕ) :
    Continuous (fun s ↦ ∫ x, D A B T n s x ∂law A B) := by
  let _ := probability hA hB
  exact continuous_of_dominated (fun s ↦ (D_meas A B T n s).aestronglyMeasurable)
    (fun s ↦ ae_of_all _ fun x ↦ by rw [Real.norm_eq_abs]; exact D_bound hA hB hT n s x)
    (integrable_const ((A+B)*(step n*T))) (ae_of_all _ (D_cont hA hB hT n))

end
end Asymptotics.GB2Cubic
end
