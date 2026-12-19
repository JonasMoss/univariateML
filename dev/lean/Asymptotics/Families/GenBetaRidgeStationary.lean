module

public import Asymptotics.Families.GenBetaRidgeVariance
import Mathlib.MeasureTheory.Integral.IntegralEqImproper

set_option linter.style.header false

/-! # Stationary Gaussian score kernel on the generalized beta ridge

The exact variance bound for the exponential score determines the
Lebesgue square integral by monotone convergence. Logarithmic coordinates
turn the power dilation into translation of a single unit vector.

## Deviations

The results concern deterministic kernels. They do not couple the
empirical process to Gaussian noise or assert an extreme-value law.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory TauCeti.Probability
namespace Asymptotics.GenBetaRidge
noncomputable section

private def damped (a x : ℝ) := exp (-(x / a)) * kernel x ^ 2

private theorem raw_moment {a : ℝ} (ha : 0 < a) :
    IntegrableOn (damped a) (Ioi 0) ∧
    (∫ x in Ioi (0 : ℝ), damped a x) =
      a * (∫ y, (kernel (a * y) + center (1/a)) ^ 2 ∂expMeasure 1) + a * center (1/a)^2 := by
  let := isProbabilityMeasure_expMeasure (show (0 : ℝ) < 1 by norm_num)
  have hm := memLp_of_mem_interior_integrableExpSet (kernel_exp_interior ha) 2
  have hi := (integrable_expMeasure_iff_integrableOn_Ioi one_pos _).mp hm.integrable_sq
  have he (y : ℝ) : damped a (a * y) = exp (-y) * kernel (a * y) ^ 2 := by
    rw [damped, mul_div_cancel_left₀ _ ha.ne']
  constructor
  · have h := (integrableOn_Ioi_comp_mul_left_iff (damped a) 0 ha)
    rw [mul_zero] at h
    apply h.mp
    simpa only [he, one_mul, smul_eq_mul] using hi
  have hz := integral_comp_mul_left_Ioi' (damped a) 0 ha
  rw [mul_zero, smul_eq_mul] at hz
  have hr : (∫ x in Ioi (0 : ℝ), damped a x) =
      a * ∫ y, kernel (a * y)^2 ∂expMeasure 1 := by
    rw [← hz, integral_expMeasure_eq_integral_Ioi one_pos]
    simp only [he, one_mul, smul_eq_mul]
  have hf (y : ℝ) : kernel (a*y)^2 =
      (kernel (a*y) + center (1/a))^2 - (2 * center (1/a)) * (kernel (a*y) + center (1/a))
        + center (1/a)^2 := by ring
  rw [hr]
  simp_rw [hf]
  have hg := (kernel_memLp ha).integrable_sq
  have hu := (kernel_integrable ha).const_mul (2 * center (1/a))
  have hv := hg.sub hu
  simp only [Pi.sub_def] at hv
  rw [integral_add hv (integrable_const _), integral_sub hg hu,
    integral_const_mul, kernel_centered ha, integral_const]
  simp [mul_add]

private theorem damped_limit :
    Tendsto (fun a ↦ ∫ x in Ioi (0 : ℝ), damped a x) atTop (𝓝 info) := by
  have hbound : Tendsto (fun a : ℝ ↦ (3 * info / 2 + deriv psi 1 ^ 2) / a) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop tendsto_id
  apply tendsto_iff_norm_sub_tendsto_zero.mpr
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hbound
    (Eventually.of_forall fun _ ↦ norm_nonneg _) ?_
  filter_upwards [eventually_gt_atTop 0] with a ha
  obtain ⟨hl, hu⟩ := center_bounds ha
  have hc : a * center (1/a)^2 ≤ deriv psi 1 ^ 2 / a := by
    refine (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hl hu 2) ha.le).trans ?_
    apply le_of_eq
    field_simp
  rw [Real.norm_eq_abs, (raw_moment ha).2, add_sub_right_comm, add_div,
    div_div]
  apply (abs_add_le _ _).trans
  rw [abs_of_nonneg (show 0 ≤ a * center (1 / a)^2 by positivity)]
  exact add_le_add (kernel_variance_bound ha) hc

/-- The unweighted squared kernel integrates to the limiting information. -/
theorem kernel_sq_integral :
    (∫ x in Ioi (0 : ℝ), kernel x ^ 2) = info := by
  let μ : Measure ℝ := volume.restrict (Ioi 0)
  let A (n : ℕ) := (n : ℝ) + 1
  let F (n : ℕ) (x : ℝ) := ENNReal.ofReal (damped (A n) x)
  let G (x : ℝ) := ENNReal.ofReal (kernel x ^ 2)
  have hA (n : ℕ) : 0 < A n := by unfold A; positivity
  have hh : Tendsto A atTop atTop := by
    refine tendsto_atTop_mono (fun n ↦ ?_) tendsto_natCast_atTop_atTop
    exact le_add_of_nonneg_right zero_le_one
  have hm (n : ℕ) : AEMeasurable (F n) μ :=
    (raw_moment (hA n)).1.aemeasurable.ennreal_ofReal
  have hmono : ∀ᵐ x ∂μ, Monotone fun n ↦ F n x := by
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
    intro m n hmn
    exact ENNReal.ofReal_le_ofReal (mul_le_mul_of_nonneg_right (exp_le_exp.mpr (neg_le_neg
      (div_le_div_of_nonneg_left (show 0 ≤ x from le_of_lt hx) (hA m)
        (by unfold A; gcongr)))) (sq_nonneg _))
  have ht : ∀ᵐ x ∂μ, Tendsto (fun n ↦ F n x) atTop (𝓝 (G x)) := by
    apply ae_of_all
    intro x
    have h : Tendsto (fun n ↦ x / A n) atTop (𝓝 0) := tendsto_const_nhds.div_atTop hh
    apply ENNReal.tendsto_ofReal
    simpa only [damped, neg_zero, exp_zero, one_mul] using h.neg.rexp.mul_const (kernel x ^ 2)
  have hl := lintegral_tendsto_of_tendsto_of_monotone hm hmono ht
  have hl' : Tendsto (fun n ↦ ∫⁻ x, F n x ∂μ) atTop (𝓝 (ENNReal.ofReal info)) := by
    refine (ENNReal.tendsto_ofReal (damped_limit.comp hh)).congr fun n ↦ ?_
    exact ofReal_integral_eq_lintegral_ofReal (raw_moment (hA n)).1
      (ae_of_all _ fun x ↦ mul_nonneg (exp_pos _).le (sq_nonneg _))
  have he := tendsto_nhds_unique hl hl'
  rw [integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun _ ↦ sq_nonneg _)
    (by apply Measurable.aestronglyMeasurable; unfold kernel; fun_prop)]
  exact congrArg ENNReal.toReal he |>.trans (ENNReal.toReal_ofReal info_pos.le)

theorem kernel_sq_integrable :
    IntegrableOn (fun x ↦ kernel x ^ 2) (Ioi 0) := by
  by_contra h
  exact info_pos.ne' (kernel_sq_integral.symm.trans (integral_undef h))

/-- The moving-average kernel on the logarithmic scale. -/
def stationary (v : ℝ) := exp (v / 2) * kernel (exp v) / sqrt info

theorem stationary_sq_integral : (∫ v, stationary v ^ 2) = 1 := by
  have hi := info_pos
  have he (v : ℝ) : stationary v ^ 2 =
      (exp v • kernel (exp v)^2) / info := by
    rw [stationary, div_pow, mul_pow, sq_sqrt hi.le, sq (exp _), ← exp_add, add_halves,
      smul_eq_mul]
  simp_rw [he]
  rw [integral_div, integral_comp_exp (fun y ↦ kernel y ^ 2),
    kernel_sq_integral, div_self hi.ne']

theorem stationary_memLp : MemLp stationary 2 volume := by
  apply (memLp_two_iff_integrable_sq (by unfold stationary kernel; fun_prop)).mpr
  by_contra h
  exact one_ne_zero (stationary_sq_integral.symm.trans (integral_undef h))

theorem stationary_neg (v : ℝ) : stationary v < 0 := by
  have h₀ : 0 < 1 - exp (-exp v) := sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos (exp_pos _)))
  have h₁ : 1 - exp (-exp v) < 1 := sub_lt_self _ (exp_pos _)
  exact div_neg_of_neg_of_pos (mul_neg_of_pos_of_neg (exp_pos _) (log_neg h₀ h₁))
    (sqrt_pos.mpr info_pos)

def corr (t : ℝ) := ∫ v, stationary v * stationary (v + t)

/-- The white noise covariance depends only on the log-power increment. -/
theorem stationary_cov (t u : ℝ) :
    (∫ v, stationary (v + t) * stationary (v + u)) = corr (u - t) := by
  unfold corr
  rw [← integral_add_right_eq_self (fun v ↦ stationary v * stationary (v + (u - t))) t]
  simp only [add_assoc, add_sub_cancel]

theorem corr_zero : corr 0 = 1 := by simpa [corr, sq] using stationary_sq_integral

theorem corr_neg (t : ℝ) : corr (-t) = corr t := by
  simpa [corr, mul_comm] using (stationary_cov t 0).symm

theorem corr_nonneg (t : ℝ) : 0 ≤ corr t :=
  integral_nonneg fun v ↦ mul_nonneg_of_nonpos_of_nonpos
    (stationary_neg v).le (stationary_neg (v + t)).le

private theorem shifted_unit (t : ℝ) : (∫ v, stationary (v + t) ^ 2) = 1 :=
  (integral_add_right_eq_self (fun v ↦ stationary v ^ 2) t).trans stationary_sq_integral

private theorem shifted_memLp (t : ℝ) : MemLp (fun v ↦ stationary (v + t)) 2 volume := by
  apply (memLp_two_iff_integrable_sq (by unfold stationary kernel; fun_prop)).mpr
  by_contra h
  exact one_ne_zero ((shifted_unit t).symm.trans (integral_undef h))

private theorem small_cross {f g : ℝ → ℝ} {S : Set ℝ} {e : ℝ} (he : 0 < e)
    (hf : MemLp f 2 volume) (hg : MemLp g 2 volume) (hu : (∫ v, f v ^ 2) = 1)
    (hS : (∫ v in S, g v ^ 2) ≤ e ^ 2) :
    (∫ v in S, f v * g v) ≤ e := by
  have hf' := hf.integrable_sq
  have h₁ : (∫ v in S, f v ^ 2) ≤ 1 :=
    (setIntegral_le_integral hf' (ae_of_all _ fun v ↦ sq_nonneg _)).trans_eq hu
  have h₂ : IntegrableOn (fun v ↦ f v * g v) S :=
    ((hf.integrable_mul hg).integrableOn)
  have h₃ := (hf'.integrableOn (s := S)).const_mul (e ^ 2)
  have h₄ := h₂.const_mul (2 * e)
  have h₅ := h₃.sub h₄
  simp only [Pi.sub_def] at h₅
  have h : 0 ≤ ∫ v in S, (e ^ 2 * f v ^ 2 - 2 * e * (f v * g v) + g v ^ 2) :=
    integral_nonneg fun v ↦ by
      simp only [Pi.zero_apply]
      linarith [sq_nonneg (e * f v - g v)]
  rw [integral_add h₅ hg.integrable_sq.integrableOn, integral_sub h₃ h₄, integral_const_mul,
    integral_const_mul] at h
  apply le_of_mul_le_mul_left _ he
  linarith [mul_le_mul_of_nonneg_left h₁ (sq_nonneg e)]

private theorem shifted_tail (u t : ℝ) :
    (∫ v in Ioi u, stationary (v + t) ^ 2) = ∫ v in Ioi (u + t), stationary v ^ 2 := by
  rw [← integral_indicator measurableSet_Ioi, ← integral_indicator measurableSet_Ioi,
    ← integral_add_right_eq_self ((Ioi (u + t)).indicator (fun v ↦ stationary v ^ 2)) t]
  simp only [indicator, mem_Ioi, add_lt_add_iff_right]

theorem corr_atTop : Tendsto corr atTop (𝓝 0) := by
  refine tendsto_order.2 ⟨fun _ h ↦ Eventually.of_forall fun t ↦ h.trans_le (corr_nonneg t), ?_⟩
  intro ε hε
  have he : 0 < ε / 3 := by positivity
  have h₁ : Tendsto (fun u ↦ ∫ v in Iic u, stationary v ^ 2) atBot (𝓝 0) :=
    tendsto_integral_Iic_zero tendsto_id
  obtain ⟨u, hu⟩ := (h₁.eventually (Iio_mem_nhds (pow_pos he 2))).exists
  have h₂ : Tendsto (fun t ↦ ∫ v in Ioi (u + t), stationary v ^ 2) atTop (𝓝 0) :=
    tendsto_integral_Ioi_zero (tendsto_atTop_add_const_left _ u tendsto_id)
  filter_upwards [h₂.eventually (Iio_mem_nhds (pow_pos he 2))] with t ht
  have hl := small_cross (S := Iic u) he (shifted_memLp t) stationary_memLp
    (shifted_unit t) (le_of_lt hu)
  have hr := small_cross (S := Ioi u) he stationary_memLp (shifted_memLp t)
    stationary_sq_integral ((shifted_tail u t).trans_le (le_of_lt ht))
  have hi : Integrable (fun v ↦ stationary v * stationary (v + t)) :=
    stationary_memLp.integrable_mul (shifted_memLp t)
  simp_rw [mul_comm (stationary (_ + t))] at hl
  rw [corr, ← integral_add_compl (measurableSet_Iic (a := u)) hi, compl_Iic]
  linarith only [hl, hr, hε]

private theorem corr_lt_one_of_pos {t : ℝ} (ht : 0 < t) : corr t < 1 := by
  by_contra! h
  let z (v : ℝ) := stationary (v + t)
  have hz : MemLp z 2 volume := shifted_memLp t
  have hi : Integrable (fun v ↦ (stationary v - z v) ^ 2) :=
    (stationary_memLp.sub hz).integrable_sq
  have he : (∫ v, (stationary v - z v) ^ 2) = 0 := by
    apply le_antisymm _ (integral_nonneg fun _ ↦ sq_nonneg _)
    have hx : Integrable (fun v ↦ stationary v * z v) :=
      stationary_memLp.integrable_mul hz
    have hf := stationary_memLp.integrable_sq
    have hg := hx.const_mul 2
    have hd := hf.sub hg
    simp only [Pi.sub_def] at hd
    simp_rw [show ∀ v, (stationary v - z v) ^ 2 =
        stationary v ^ 2 - 2 * (stationary v * z v) + z v ^ 2 from fun _ ↦ by ring]
    rw [integral_add hd hz.integrable_sq, integral_sub hf hg, integral_const_mul,
      stationary_sq_integral]
    change 1 - 2 * corr t + (∫ v, stationary (v + t) ^ 2) ≤ 0
    rw [shifted_unit]
    linarith
  have hae := (integral_eq_zero_iff_of_nonneg (fun _ ↦ sq_nonneg _) hi).mp he
  have hp (u : ℝ) : corr (u - t) = corr u := by
    rw [← stationary_cov t u, corr]
    apply integral_congr_ae
    filter_upwards [hae] with v hv
    change (stationary v - stationary (v + t))^2 = 0 at hv
    rw [sub_eq_zero.mp (sq_eq_zero_iff.mp hv)]
  have hseq (n : ℕ) : corr (t * n) = 1 := by
    induction n with
    | zero => simpa using corr_zero
    | succ n ih =>
      rw [Nat.cast_succ, ← hp, mul_add, mul_one, add_sub_cancel_right, ih]
  have hu : Tendsto (fun n : ℕ ↦ corr (t * n)) atTop (𝓝 0) :=
    corr_atTop.comp (tendsto_natCast_atTop_atTop.const_mul_atTop ht)
  have hv : Tendsto (fun n : ℕ ↦ corr (t * n)) atTop (𝓝 1) :=
    tendsto_const_nhds.congr fun n ↦ (hseq n).symm
  exact zero_ne_one (tendsto_nhds_unique hu hv)

theorem corr_abs_lt_one {t : ℝ} (ht : t ≠ 0) : |corr t| < 1 := by
  rw [abs_of_nonneg (corr_nonneg t)]
  rcases ht.lt_or_gt with h | h
  · rw [← corr_neg]
    exact corr_lt_one_of_pos (neg_pos.mpr h)
  exact corr_lt_one_of_pos h

#print axioms kernel_sq_integral
#print axioms stationary_sq_integral
#print axioms corr_atTop
#print axioms corr_abs_lt_one

end
end Asymptotics.GenBetaRidge
end
