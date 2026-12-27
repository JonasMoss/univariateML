module

public import Asymptotics.Families.FKMLRegularScale
import all Asymptotics.Families.FKMLRegularScale
import all Asymptotics.Families.FKMLJointScore
import Mathlib.Analysis.Calculus.ParametricIntervalIntegral
import Mathlib.Tactic

set_option linter.style.header false

/-!
# FKML shape scores on the regular square

An oriented integral gives the quantile velocity even at shape zero.
Reflection gives the right score. The two scores use the same uniform
observation as the location and log-scale scores.

## Deviations
Issue #114. These are scores at truth, before transfer to the fitted optimizer.
-/

@[expose] public section
noncomputable section
open Real MeasureTheory Set Filter Topology ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLRegular

variable {a b p : ℝ}

def velocity (a p : ℝ) := ∫ u in (1 : ℝ)..p, u ^ (a - 1) * log u

private theorem inside (hp : p ∈ Ioc (0 : ℝ) 1) {u : ℝ} (hu : u ∈ uIcc 1 p) :
    u ∈ Ioc (0 : ℝ) 1 := by
  rw [uIcc_comm, uIcc_of_le hp.2] at hu
  exact ⟨hp.1.trans_le hu.1, hu.2⟩

private theorem intPower (hp : p ∈ Ioc (0 : ℝ) 1) (a : ℝ) :
    IntervalIntegrable (fun u : ℝ ↦ u ^ (a - 1)) volume 1 p := by
  apply ContinuousOn.intervalIntegrable
  exact fun _ hu ↦ continuousWithinAt_id.rpow_const (.inl (inside hp hu).1.ne')

private theorem intLog (hp : p ∈ Ioc (0 : ℝ) 1) (a : ℝ) :
    IntervalIntegrable (fun u : ℝ ↦ u ^ (a - 1) * log u) volume 1 p := by
  apply ContinuousOn.intervalIntegrable
  intro u hu
  have hx := (inside hp hu).1.ne'
  exact (continuousWithinAt_id.rpow_const (.inl hx)).mul (continuousWithinAt_id.log hx)

private theorem tail_int (hp : p ∈ Ioc (0 : ℝ) 1) (a : ℝ) :
    (∫ u in (1 : ℝ)..p, u ^ (a - 1)) = -tail a p := by
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt
    (f := fun u ↦ -tail a u)
    (fun u hu ↦ by simpa [Pi.neg_def] using (tail_deriv a (inside hp hu).1).neg) (intPower hp a)
  simpa [show tail a 1 = 0 by simp [tail]] using h

theorem shape_deriv (hp : p ∈ Ioc (0 : ℝ) 1) (a : ℝ) :
    HasDerivAt (fun t ↦ -tail t p) (velocity a p) a := by
  simp_rw [← tail_int hp]
  refine (intervalIntegral.hasDerivAt_integral_of_dominated_loc_of_deriv_le
    (F := fun t u ↦ u ^ (t - 1)) (F' := fun t u ↦ u ^ (t - 1) * log u)
    (bound := fun u ↦ ‖u ^ ((a - 1) - 1) * log u‖)
    (Ioi_mem_nhds (sub_lt_self a one_pos))
    (Eventually.of_forall fun t ↦ (show Measurable (fun u : ℝ ↦ u ^ (t - 1))
      by fun_prop).aestronglyMeasurable)
    (intPower hp a) (by fun_prop) ?_ (intLog hp (a - 1)).norm ?_).2
  · filter_upwards with u hu t ht
    have hx := inside hp (uIoc_subset_uIcc hu)
    simp only [norm_mul, Real.norm_eq_abs, abs_of_pos (rpow_pos_of_pos hx.1 _)]
    exact mul_le_mul_of_nonneg_right (rpow_le_rpow_of_exponent_ge hx.1 hx.2
      (sub_le_sub_right (show a - 1 ≤ t from le_of_lt ht) 1)) (abs_nonneg _)
  filter_upwards with u hu t _
  convert ((hasDerivAt_id' t).sub_const 1).const_rpow (inside hp (uIoc_subset_uIcc hu)).1 using 1
  ring

theorem velocity_deriv (hp : p ∈ Ioc (0 : ℝ) 1) (a : ℝ) :
    HasDerivAt (velocity a) (p ^ (a - 1) * log p) p := by
  have hm : StronglyMeasurable (fun u : ℝ ↦ u ^ (a - 1) * log u) := by fun_prop
  exact intervalIntegral.integral_hasDerivAt_right (intLog hp a) hm.stronglyMeasurableAtFilter
    ((continuousAt_id.rpow_const (.inl hp.1.ne')).mul (continuousAt_id.log hp.1.ne'))

theorem velocity_zero (hp : p ∈ Ioc (0 : ℝ) 1) :
    velocity 0 p = log p ^ 2 / 2 := by
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt
    (f := fun u ↦ log u ^ 2 / 2) (fun u hu ↦ ?_) (intLog hp 0)
  · simpa [velocity] using h
  convert (((hasDerivAt_log (inside hp hu).1.ne').pow 2).div_const 2) using 1
  simp only [zero_sub, rpow_neg_one]
  norm_num
  ring

private theorem velocity_bound (hp : p ∈ Ioo (0 : ℝ) 1) (a : ℝ) :
    |velocity a p| ≤ |log p| * tail a p := by
  have h : p ∈ Ioc (0 : ℝ) 1 := ⟨hp.1, hp.2.le⟩
  have hi := (intLog h a).symm
  have he : (∫ u in p..1, u ^ (a - 1)) = tail a p := by
    rw [intervalIntegral.integral_symm, tail_int h, neg_neg]
  rw [velocity, intervalIntegral.integral_symm, abs_neg, ← Real.norm_eq_abs,
    ← he, ← intervalIntegral.integral_const_mul]
  refine (intervalIntegral.norm_integral_le_integral_norm hp.2.le).trans ?_
  apply intervalIntegral.integral_mono_on hp.2.le hi.norm ((intPower h a).symm.const_mul _)
  intro u hu
  have hx := hp.1.trans_le hu.1
  rw [norm_mul, Real.norm_of_nonneg (rpow_nonneg hx.le _), Real.norm_eq_abs,
    abs_of_nonpos (log_nonpos hx.le hu.2), abs_of_nonpos (log_nonpos hp.1.le hp.2.le),
    mul_comm]
  exact mul_le_mul_of_nonneg_right (neg_le_neg (log_le_log hp.1 hu.1)) (by positivity)

private theorem weighted_bound (ha : a < 1 / 2) :
    ∃ c K : ℝ, c < 1 / 2 ∧ 0 < K ∧ ∀ p ∈ Ioo (0 : ℝ) 1,
      |velocity a p| * p ^ (-a) ≤ K * p ^ (-c) := by
  obtain ⟨d, hd, hd'⟩ := exists_between (max_lt ha (by norm_num : (0 : ℝ) < 1 / 2))
  obtain ⟨c, hc, hc'⟩ := exists_between hd'
  have hd0 := (max_lt_iff.mp hd).2
  have hda := (max_lt_iff.mp hd).1
  have hcd := sub_pos.mpr hc
  refine ⟨c, (c - d)⁻¹ * d⁻¹, hc', by positivity, ?_⟩
  intro u hu
  have hx := hu.1
  have hi : u ∈ Ioc (0 : ℝ) 1 := ⟨hx, hu.2.le⟩
  have ht : tail (-a) u ≤ d⁻¹ * u ^ (-d) := by
    have hle : tail (-a) u ≤ tail (-d) u := by
      rw [← neg_le_neg_iff, ← tail_int hi, ← tail_int hi,
        intervalIntegral.integral_symm (b := (1 : ℝ)) (a := u),
        intervalIntegral.integral_symm (b := (1 : ℝ)) (a := u),
        neg_le_neg_iff]
      apply intervalIntegral.integral_mono_on hu.2.le (intPower hi _).symm (intPower hi _).symm
      intro x h
      exact rpow_le_rpow_of_exponent_ge (hx.trans_le h.1) h.2 (by linarith)
    refine hle.trans ?_
    rw [tail, ite_eq_right (neg_ne_zero.mpr hd0.ne')]
    field_simp
    linarith
  have he : tail a u * u ^ (-a) = tail (-a) u := by
    by_cases hz : a = 0
    · simp [hz]
    unfold tail
    simp only [ite_eq_right hz, ite_eq_right (neg_ne_zero.mpr hz), Real.rpow_neg hx.le]
    have hn := (rpow_pos_of_pos hx a).ne'
    field_simp
    ring
  have hl : |log u| ≤ (c - d)⁻¹ * u ^ (-(c - d)) := by
    rw [abs_of_nonpos (log_nonpos hx.le hu.2.le), inv_mul_eq_div, le_div_iff₀ hcd]
    have h := log_le_sub_one_of_pos (rpow_pos_of_pos hx (-(c - d)))
    rw [log_rpow hx] at h
    linarith
  refine (mul_le_mul_of_nonneg_right (velocity_bound hu a) (rpow_nonneg hx.le (-a))).trans ?_
  rw [mul_assoc, he]
  refine (mul_le_mul_of_nonneg_left ht (abs_nonneg _)).trans ?_
  refine (mul_le_mul_of_nonneg_right hl (by positivity : 0 ≤ d⁻¹ * u ^ (-d))).trans_eq ?_
  rw [mul_mul_mul_comm, ← rpow_add hx, show -(c - d) + -d = -c by ring]

def shapeFlux (a b p : ℝ) := velocity a p * displacement a b p

def leftScore (a b p : ℝ) :=
  p ^ (a - 1) * log p * displacement a b p + velocity a p * locationScore a b p

theorem shapeFlux_deriv (hp : p ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (shapeFlux a b) (leftScore a b p) p :=
  (velocity_deriv ⟨hp.1, hp.2.le⟩ a).mul (displacement_deriv hp)

theorem measurable_velocity (a : ℝ) : Measurable (velocity a) := by
  unfold velocity intervalIntegral
  simp only [← integral_indicator measurableSet_Ioc]
  apply Measurable.sub <;> apply StronglyMeasurable.measurable <;>
    apply StronglyMeasurable.integral_prod_right <;> apply Measurable.stronglyMeasurable
  · exact (show Measurable (fun z : ℝ × ℝ ↦ z.2 ^ (a - 1) * log z.2) by fun_prop).indicator
      ((measurableSet_lt measurable_const measurable_snd).inter
        (measurableSet_le measurable_snd measurable_fst))
  · exact (show Measurable (fun z : ℝ × ℝ ↦ z.2 ^ (a - 1) * log z.2) by fun_prop).indicator
      ((measurableSet_lt measurable_fst measurable_snd).inter
        (measurableSet_le measurable_snd measurable_const))

theorem measurable_leftScore (a b : ℝ) : Measurable (leftScore a b) := by
  have hm := measurable_velocity a
  unfold leftScore displacement locationScore contribution
  fun_prop

theorem leftScore_memLp_of_lt_one (ha : a < 1 / 2) (hb : b < 1) :
    MemLp (leftScore a b) 2 unitLaw := by
  obtain ⟨c, K, hc, hK, hk⟩ := weighted_bound ha
  have hl := Asymptotics.FKMLJoint.log_memLp.abs
  apply (hl.add ((hl.mul_const (1 - b)).add
    ((power_memLp hc).const_mul ((1 - a) * K)))).mono'
      (measurable_leftScore a b).aestronglyMeasurable
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
  have hx := hu.1
  have hy := sub_pos.mpr hu.2
  have h₁ : |u ^ (a - 1) * log u * displacement a b u| ≤ |log u| := by
    rw [displacement, abs_mul, abs_mul, abs_neg, abs_of_pos (rpow_pos_of_pos hx _),
      abs_inv, abs_of_pos (by positivity : 0 < u ^ (a - 1) + (1 - u) ^ (b - 1)),
      ← div_eq_mul_inv, div_le_iff₀ (by positivity), mul_comm]
    exact mul_le_mul_of_nonneg_left (le_add_of_nonneg_right (by positivity)) (abs_nonneg _)
  have h₂ : |velocity a u * contribution b a (1 - u)| ≤ |log u| * (1 - b) := by
    have h := opposite_bound (a := b) (b := a) (by linarith) (by linarith)
      (show 1 - u ∈ Ioo (0 : ℝ) 1 from ⟨hy, sub_lt_self _ hx⟩)
    rw [sub_sub_cancel, abs_mul] at h
    rw [abs_mul]
    refine (mul_le_mul_of_nonneg_right (velocity_bound hu a) (abs_nonneg _)).trans ?_
    rw [mul_assoc]
    exact mul_le_mul_of_nonneg_left ((mul_le_mul_of_nonneg_right (le_abs_self _)
      (abs_nonneg _)).trans h) (abs_nonneg _)
  have h₃ : |velocity a u * contribution a b u| ≤ (1 - a) * K * u ^ (-c) := by
    rw [abs_mul]
    refine (mul_le_mul_of_nonneg_left (contribution_bound (by linarith) hu)
      (abs_nonneg _)).trans ?_
    rw [mul_left_comm, mul_assoc]
    exact mul_le_mul_of_nonneg_left (hk u hu) (by linarith)
  rw [Real.norm_eq_abs, leftScore, locationScore, mul_sub]
  exact (abs_add_le _ _).trans (add_le_add h₁ ((abs_sub _ _).trans (add_le_add h₂ h₃)))

theorem leftScore_memLp (ha : a < 1 / 2) (hb : b < 1 / 2) :
    MemLp (leftScore a b) 2 unitLaw :=
  leftScore_memLp_of_lt_one ha (by linarith)

theorem shapeFlux_left (ha : a < 1 / 2) :
    Tendsto (shapeFlux a b) (𝓝[>] 0) (𝓝 0) := by
  obtain ⟨c, K, hc, hK, hk⟩ := weighted_bound ha
  have he : 0 < 1 - c := by linarith
  have ht : Tendsto (fun u : ℝ ↦ K * u ^ (1 - c)) (𝓝[>] 0) (𝓝 0) := by
    simpa [Real.zero_rpow he.ne'] using
      ((Real.continuousAt_rpow_const 0 (1 - c) (.inr he.le)).continuousWithinAt
        (s := Ioi 0) |>.tendsto).const_mul K
  apply tendsto_zero_iff_norm_tendsto_zero.mpr
  apply squeeze_zero' (Eventually.of_forall fun _ ↦ norm_nonneg _) _ ht
  filter_upwards [Ioo_mem_nhdsGT (zero_lt_one : (0 : ℝ) < 1)] with u hu
  have hx := hu.1
  have hy := sub_pos.mpr hu.2
  rw [Real.norm_eq_abs, shapeFlux, displacement, abs_mul, abs_neg, abs_inv,
    abs_of_pos (by positivity : 0 < u ^ (a - 1) + (1 - u) ^ (b - 1))]
  refine (mul_le_mul_of_nonneg_left (inv_anti₀ (rpow_pos_of_pos hx (a - 1))
    (le_add_of_nonneg_right (by positivity))) (abs_nonneg _)).trans ?_
  rw [← rpow_neg hx.le, show -(a - 1) = -a + 1 by ring, rpow_add hx, rpow_one,
    show 1 - c = -c + 1 by ring, rpow_add hx, rpow_one, ← mul_assoc, ← mul_assoc]
  exact mul_le_mul_of_nonneg_right (hk u hu) hx.le

theorem shapeFlux_right (hb : b < 1) :
    Tendsto (shapeFlux a b) (𝓝[<] 1) (𝓝 0) := by
  have hf : Tendsto (fun x : ℝ ↦ 1 - x) (𝓝[<] 1) (𝓝[>] 0) := by
    rw [tendsto_nhdsWithin_iff]; constructor
    · simpa using ((show Continuous (fun x : ℝ ↦ 1 - x) by fun_prop).continuousAt
        (x := 1)).continuousWithinAt (s := Iio 1) |>.tendsto
    · filter_upwards [self_mem_nhdsWithin] with x hx using sub_pos.mpr hx
  have hr : Tendsto (displacement a b) (𝓝[<] 1) (𝓝 0) := by
    unfold displacement
    simpa [Function.comp_def, displacement, add_comm] using
      (left_limit (a := b) (b := a) (by linarith)).comp hf
  have hv := (velocity_deriv ⟨zero_lt_one, le_rfl⟩ a).continuousAt.continuousWithinAt
    (s := Iio 1) |>.tendsto
  unfold shapeFlux
  simpa only [mul_zero] using hv.mul hr

def rightScore (a b p : ℝ) := leftScore b a (1 - p)

theorem rightScore_memLp (ha : a < 1 / 2) (hb : b < 1 / 2) :
    MemLp (rightScore a b) 2 unitLaw :=
  (leftScore_memLp hb ha).comp_measurePreserving reflection

theorem leftScore_mean (ha : a < 1 / 2) (hb : b < 1 / 2) :
    ∫ u, leftScore a b u ∂unitLaw = 0 := by
  have hi : IntervalIntegrable (leftScore a b) volume 0 1 := by
    rw [intervalIntegrable_iff_integrableOn_Ioo_of_le zero_le_one]
    exact (leftScore_memLp ha hb).integrable (by norm_num)
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto zero_lt_one
    (fun _ hu ↦ shapeFlux_deriv hu) hi (shapeFlux_left ha) (shapeFlux_right (by linarith))
  rwa [intervalIntegral.integral_of_le zero_le_one, integral_Ioc_eq_integral_Ioo, sub_zero] at h

theorem rightScore_mean (ha : a < 1 / 2) (hb : b < 1 / 2) :
    ∫ u, rightScore a b u ∂unitLaw = 0 := by
  exact ((HasLaw.mk reflection.measurable.aemeasurable reflection.map_eq).integral_comp
    (measurable_leftScore b a).aestronglyMeasurable).trans (leftScore_mean hb ha)

theorem leftScore_integral (ha : a < 1 / 2) (hb : b < 1 / 2) (hp : p ∈ Ioo (0 : ℝ) 1) :
    ∫ u in Ioo 0 p, leftScore a b u = shapeFlux a b p := by
  have hi : IntervalIntegrable (leftScore a b) volume 0 p := by
    rw [intervalIntegrable_iff_integrableOn_Ioo_of_le hp.1.le]
    exact (show IntegrableOn (leftScore a b) (Ioo 0 1) volume from
      (leftScore_memLp ha hb).integrable (by norm_num)).mono_set
        (Ioo_subset_Ioo le_rfl hp.2.le)
  have hr := (shapeFlux_deriv (a := a) (b := b) hp).continuousAt.continuousWithinAt
    (s := Iio p) |>.tendsto
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto hp.1
    (fun _ hu ↦ shapeFlux_deriv ⟨hu.1, hu.2.trans hp.2⟩) hi (shapeFlux_left ha) hr
  rwa [intervalIntegral.integral_of_le hp.1.le, integral_Ioc_eq_integral_Ioo, sub_zero] at h

theorem rightScore_integral (ha : a < 1 / 2) (hb : b < 1 / 2) (hp : p ∈ Ioo (0 : ℝ) 1) :
    ∫ u in Ioo 0 p, rightScore a b u = -shapeFlux b a (1 - p) := by
  have hi : IntervalIntegrable (rightScore a b) volume 0 p := by
    rw [intervalIntegrable_iff_integrableOn_Ioo_of_le hp.1.le]
    exact (show IntegrableOn (rightScore a b) (Ioo 0 1) volume from
      (rightScore_memLp ha hb).integrable (by norm_num)).mono_set
        (Ioo_subset_Ioo le_rfl hp.2.le)
  have hd (u : ℝ) (hu : u ∈ Ioo (0 : ℝ) 1) :
      HasDerivAt (fun t ↦ -shapeFlux b a (1 - t)) (rightScore a b u) u := by
    have h := (shapeFlux_deriv (a := b) (b := a)
      (show 1 - u ∈ Ioo (0 : ℝ) 1 from ⟨sub_pos.mpr hu.2, sub_lt_self _ hu.1⟩)).comp u
        ((hasDerivAt_id' u).const_sub 1)
    simpa [Pi.neg_def, Function.comp_def, rightScore] using h.neg
  have hf : Tendsto (fun x : ℝ ↦ 1 - x) (𝓝[>] 0) (𝓝[<] 1) := by
    rw [tendsto_nhdsWithin_iff]; constructor
    · simpa using ((show Continuous (fun x : ℝ ↦ 1 - x) by fun_prop).continuousAt
        (x := 0)).continuousWithinAt (s := Ioi 0) |>.tendsto
    · filter_upwards [self_mem_nhdsWithin] with x hx using sub_lt_self _ hx
  have hl := ((shapeFlux_right (a := b) (b := a) (by linarith)).comp hf).neg
  rw [neg_zero] at hl
  have hr := (hd p hp).continuousAt.continuousWithinAt (s := Iio p) |>.tendsto
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto hp.1
    (fun u hu ↦ hd u ⟨hu.1, hu.2.trans hp.2⟩) hi hl hr
  rwa [intervalIntegral.integral_of_le hp.1.le, integral_Ioc_eq_integral_Ioo, sub_zero] at h

end Asymptotics.FKMLRegular
