module

public import Asymptotics.Families.HuberCoreKernel

set_option linter.style.header false

/-! # Functional convergence of the Huber core fluctuations

The squared increment is of order the squared change of width
times the probability of entering the larger core. This yields
a uniform second moment bound at cube-root scale.

## Deviations

The effective Laplace scale and location are fixed. The index is
the rescaled squared cutoff in a fixed interval starting at zero.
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

open RateupCompactCusp
variable {T : ℝ}

def D (T : ℝ) (n : ℕ) (s : Window) := contrast (step n * width T s)
def covariance (T : ℝ) (s t : Window) := cov (width T s) (width T t)
def Marginals (T : ℝ) (Q : Measure Paths) :=
  ∀ I : Finset Window, Q.map (fun f : Paths ↦ I.restrict (f : Window → ℝ)) =
    RateupGaussianProcess.gaussianMarginal (covariance T) I

theorem D_cont (hT : 0 < T) (n : ℕ) (x : ℝ) : Continuous (fun s ↦ D T n s x) :=
  (correction_path ((width_continuous T).const_mul _) (scaled_width hT n)).sub
    (bump_path ((width_continuous T).const_mul _) (scaled_width hT n) x)

theorem D_meas (hT : 0 < T) (n : ℕ) (s : Window) : Measurable (D T n s) :=
  (bump_obs (scaled_width hT n s)).measurable.const_sub _

theorem D_two (hT : 0 < T) (n : ℕ) (s : Window) : MemLp (D T n s) 2 law :=
  (memLp_const _).sub (bump_two (scaled_width hT n s))

theorem D_bound (hT : 0 < T) (n : ℕ) (s : Window) (x : ℝ) :
    |D T n s x| ≤ step n * T :=
  (contrast_bound (scaled_width hT n s) x).trans
    (mul_le_mul_of_nonneg_left (width_bounds hT s).2 (step_nonneg n))

theorem D_mean (hT : 0 < T) (n : ℕ) :
    Continuous (fun s ↦ ∫ x, D T n s x ∂law) := by
  apply continuous_of_dominated (bound := fun _ ↦ step n * T)
  · exact fun s ↦ (D_meas hT n s).aestronglyMeasurable
  · exact fun s ↦ ae_of_all _ fun x ↦ by rw [Real.norm_eq_abs]; exact D_bound hT n s x
  · exact integrable_const _
  · exact ae_of_all _ (D_cont hT n)

theorem cross_limit (hT : 0 < T) (s t : Window) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) * ∫ x, D T n s x * D T n t x ∂law)
      atTop (𝓝 (covariance T s t)) := by
  rcases (width_bounds hT s).1.eq_or_lt with hs|hs
  · simp [D,covariance,cov,← hs]
  rcases (width_bounds hT t).1.eq_or_lt with ht|ht
  · simp [D,covariance,cov,← ht]
  apply ((cross_contrast hs ht).comp step_limit).congr'
  filter_upwards [eventually_gt_atTop 0] with n hn
  dsimp only [Function.comp_apply,D]
  rw [div_eq_iff (pow_pos (step_pos hn) 3).ne',mul_right_comm (n : ℝ),step_cube hn,one_mul]

theorem cov_psd (hT : 0 < T) (I : Finset Window) :
    (Matrix.of (fun s t : I ↦ covariance T s t)).PosSemidef :=
  RateupGaussianProcess.kernel_posSemidef_of_moments (D T)
    (D_two hT) _ (cross_limit hT) I

theorem supported_square {a b r : ℝ} (ha : 0 ≤ a) (hb : 0 ≤ b) (har : a ≤ r) (hbr : b ≤ r) :
    (∫ x, (bump a x - bump b x)^2 ∂law) ≤ r * ((a-b)/2)^2 := by
  rw [law_integral]
  let c := (1/2 : ℝ) * ((a-b)/2)^2
  have hi : IntegrableOn (fun _ : ℝ ↦ c) (Icc (-r) r) volume :=
    integrableOn_const measure_Icc_lt_top.ne
  refine (integral_mono_of_nonneg (ae_of_all _ fun _ ↦ by positivity)
    ((integrable_indicator_iff measurableSet_Icc).mpr hi) ?_).trans ?_
  · filter_upwards with x
    by_cases hx : |x| ≤ r
    · rw [indicator_of_mem (abs_le.mp hx)]
      apply mul_le_mul _ _ (sq_nonneg _) (by norm_num : (0:ℝ) ≤ 1/2)
      · exact div_le_div_of_nonneg_right (exp_le_one_iff.mpr
          (neg_nonpos.mpr (abs_nonneg _))) (by norm_num)
      rw [← sq_abs,← sq_abs ((a-b)/2),abs_div,abs_of_pos (by norm_num : (0:ℝ) < 2)]
      exact pow_le_pow_left₀ (abs_nonneg _) (increment ha hb x) _
    rw [indicator_of_notMem (fun h ↦ hx (abs_le.mpr h)),bump,ite_eq_right
      (fun h ↦ hx (h.trans har)),bump,ite_eq_right (fun h ↦ hx (h.trans hbr))]
    simp
  · rw [integral_indicator measurableSet_Icc,setIntegral_const,smul_eq_mul,
      Real.volume_real_Icc_of_le (by linarith)]
    unfold c
    exact le_of_eq (by ring)

theorem increments (hT : 0 < T) (n : ℕ) (s t : Window) :
    (n : ℝ) * (∫ x, ((D T n s x - correction (step n * width T s)) -
      (D T n t x - correction (step n * width T t)))^2 ∂law) ≤
        ((T^3 / 16).toNNReal : ℝ) * dist s t ^ (2 : ℝ) := by
  by_cases hn : n = 0
  · subst n
    rw [Nat.cast_zero,zero_mul]
    positivity
  have h := supported_square (scaled_width hT n t) (scaled_width hT n s)
    (mul_le_mul_of_nonneg_left (width_bounds hT t).2 (step_nonneg _))
    (mul_le_mul_of_nonneg_left (width_bounds hT s).2 (step_nonneg _))
  have hw : |width T t - width T s| = T/2 * dist s t := by
    rw [show width T t - width T s = T/2*((t:ℝ)-(s:ℝ)) by unfold width; ring,
      abs_mul,abs_of_pos (by positivity : 0 < T/2),dist_comm]
    rfl
  simp only [D,contrast,sub_right_comm _ (bump _ _) (correction _),sub_self,
    zero_sub,neg_sub_neg]
  refine (mul_le_mul_of_nonneg_left h (Nat.cast_nonneg n)).trans_eq ?_
  rw [← mul_sub,div_pow,mul_pow (step n),← sq_abs (width T t - width T s),hw,
    Real.rpow_two,Real.coe_toNNReal _ (by positivity)]
  linear_combination T^3 * dist s t ^ 2 / 16 * step_cube (Nat.pos_of_ne_zero hn)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem centered_limit (hT : 0 < T) (sample : IIDSample P law) :
    ∃ Q : ProbabilityMeasure Paths, TendstoInDistribution
      (centeredPath sample (D T) (D_cont hT) (D_mean hT))
      atTop id (fun _ ↦ P) (Q : Measure Paths) ∧ Marginals T Q := by
  obtain ⟨c,hc,hcov⟩ := Chaining.scalar_unit_cover
  refine centered_functional_limit_offset sample (D T) (D_meas hT) (D_two hT)
    (D_cont hT) (D_mean hT) lo (by simp [D]) hc hcov one_pos (by norm_num : (1 : ℝ) < 2)
    (T^3 / 16).toNNReal (fun n s ↦ correction (step n * width T s)) (increments hT)
    (covariance T) (cov_psd hT) (cross_limit hT)
    (fun n ↦ step n * T) (by simpa using (tendsto_nhdsWithin_iff.mp step_limit).1.mul_const T)
    (.of_forall (D_bound hT)) ?_
  intro n s
  rcases (scaled_width hT n s).eq_or_lt with h|h
  · simp [D,← h]
  exact normalized h

end
end Asymptotics.HuberCore
end
