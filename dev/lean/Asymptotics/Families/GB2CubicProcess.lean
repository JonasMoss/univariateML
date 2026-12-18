module

public import Asymptotics.Families.GB2CubicWindow
public import Asymptotics.Families.RateupArgmaxUnique

set_option linter.style.header false

/-! # Continuous Gaussian fluctuations on a compact width interval

The same width substitution controls all increments and gives the
joint covariance. A deterministic normalization drops out of the
centered paths, so the increment estimate needs only the smoothing
layer. The finite projections still use the actual log ratios.

## Deviations

The two tail rates and the join are held fixed. The index is the
affine representation of the nonnegative width window.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory
open scoped NNReal
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift GB2DoubleParetoEnvelope RateupCompactCusp
noncomputable section

abbrev Paths := C(Window,ℝ)

def covariance (A B T : ℝ) (s t : Window) := covKernel A B (width T s) (width T t)

def Marginals (A B T : ℝ) (Q : Measure Paths) :=
  ∀ I : Finset Window, Q.map (fun f : Paths ↦ I.restrict (f : Window → ℝ)) =
    RateupGaussianProcess.gaussianMarginal (covariance A B T) I

variable {A B T : ℝ}

theorem cross_limit (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) (s t : Window) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) * ∫ x, D A B T n s x * D A B T n t x ∂law A B)
      atTop (𝓝 (covariance A B T s t)) := by
  apply ((ratio_cov hA hB (width_bounds hT s).1 (width_bounds hT t).1).comp step_limit).congr'
  filter_upwards [eventually_gt_atTop 0] with n hn
  dsimp only [Function.comp_apply,D]
  rw [div_eq_iff (pow_pos (step_pos hn) 3).ne',mul_right_comm (n : ℝ),step_cube hn,one_mul]

theorem cov_psd (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) (I : Finset Window) :
    (Matrix.of (fun s t : I ↦ covariance A B T s t)).PosSemidef :=
  RateupGaussianProcess.kernel_posSemidef_of_moments (D A B T)
    (fun n s ↦ ratio_two hA hB (scaled_width hT n s)) _ (cross_limit hA hB hT) I

def incrementBound (A B T : ℝ) : ℝ≥0 :=
  (peak A B * ((A+B)*T)^2 * ∫ x : ℝ, exp (-|x|/T)).toNNReal

private theorem bound (A B : ℝ) (hT : 0 < T) (s t : Window) (x : ℝ) :
    (bump A B (width T s) x - bump A B (width T t) x)^2 ≤
      ((A+B)*T)^2 * dist s t ^ 2 * exp (-|x|/T) := by
  obtain ⟨hs,hs'⟩ := width_bounds hT s
  obtain ⟨ht,ht'⟩ := width_bounds hT t
  have hw : |width T s - width T t| = T/2 * dist s t := by
    rw [show width T s - width T t = T/2*((s:ℝ)-(t:ℝ)) by unfold width; ring,
      abs_mul,abs_of_pos (by positivity : 0 < T/2)]
    rfl
  have hh := layer_increment hs ht hs' ht' x
  rw [hw] at hh
  rw [bump_eq,bump_eq,← mul_sub,mul_pow,← sq_abs (layer _ _ - _)]
  refine (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (abs_nonneg _) hh 2)
    (sq_nonneg (A+B))).trans_eq ?_
  rw [mul_pow (T/2 * dist s t),mul_pow 2,← exp_nat_mul,
    show ((2:ℕ):ℝ)*(-|x|/(2*T)) = -|x|/T by push_cast; ring]
  ring

theorem increments (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) (n : ℕ) (s t : Window) :
    (n : ℝ) * (∫ x, ((D A B T n s x - offset A B (step n * width T s)) -
      (D A B T n t x - offset A B (step n * width T t)))^2 ∂law A B) ≤
      (incrementBound A B T : ℝ) * dist s t ^ (2 : ℝ) := by
  by_cases hn : n = 0
  · subst n
    rw [Nat.cast_zero,zero_mul]
    positivity
  have hn' := Nat.pos_of_ne_zero hn
  let g x := (bump A B (width T s) x - bump A B (width T t) x)^2
  rw [substitute A B (step_pos hn') _ g (by
    intro x
    simp only [g,D,ratio,bump_eq,layer_scale (step_pos hn')]
    ring),← mul_assoc,step_cube hn',one_mul,Real.rpow_two]
  let c := peak A B * ((A+B)*T)^2 * dist s t ^ 2
  have hp : 0 < peak A B := by unfold peak; positivity
  refine (integral_mono_of_nonneg (ae_of_all _ fun x ↦
    mul_nonneg (exp_pos _).le (sq_nonneg _)) ((exp_integrable hT).const_mul c) ?_).trans ?_
  · filter_upwards with x
    unfold c
    rw [mul_assoc (peak A B),mul_assoc (peak A B)]
    exact mul_le_mul (density_le hA hB _) (bound A B hT s t x) (sq_nonneg _) hp.le
  · rw [integral_const_mul]
    unfold c incrementBound
    rw [Real.coe_toNNReal _ (by positivity)]
    exact le_of_eq (by ring)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem centered_limit (hA : 0 < A) (hB : 0 < B) (hT : 0 < T)
    (sample : IIDSample P (law A B)) :
    ∃ Q : ProbabilityMeasure Paths, TendstoInDistribution
      (centeredPath sample (D A B T) (D_cont hA hB hT) (D_mean hA hB hT))
      atTop id (fun _ ↦ P) (Q : Measure Paths) ∧ Marginals A B T Q := by
  let _ := probability hA hB
  obtain ⟨c,hc,hcov⟩ := Chaining.scalar_unit_cover
  exact centered_functional_limit_offset sample (D A B T) (D_meas A B T)
    (fun n s ↦ ratio_two hA hB (scaled_width hT n s))
    (D_cont hA hB hT) (D_mean hA hB hT) lo (by simp [D])
    hc hcov one_pos (by norm_num : (1 : ℝ) < 2) (incrementBound A B T)
    (fun n s ↦ offset A B (step n * width T s)) (increments hA hB hT)
    (covariance A B T) (cov_psd hA hB hT) (cross_limit hA hB hT)
    (fun n ↦ (A+B)*(step n*T)) (by
      simpa using ((tendsto_nhdsWithin_iff.mp step_limit).1.mul_const T).const_mul (A+B))
    (.of_forall (D_bound hA hB hT))
    (fun n s ↦ ratio_normalized hA hB (scaled_width hT n s))

end
end Asymptotics.GB2Cubic
end
