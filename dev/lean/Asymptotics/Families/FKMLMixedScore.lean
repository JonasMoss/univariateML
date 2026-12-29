module

public import Asymptotics.Families.FKMLRegularInformation
public import Asymptotics.Families.FKMLMixedRecords
import all Asymptotics.Families.FKMLRegularScale
import all Asymptotics.Families.FKMLJointScore
import all Asymptotics.Families.FKMLJointSensitivity
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Central scores at one critical or fractional FKML endpoint

## Deviations
Issue #114. Orient the quantile from the fast end. The score holds
that physical endpoint fixed and varies log scale and both shapes.
The record law concerns trial likelihoods, before global maximization.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLRegular Asymptotics.FKMLGlobal Asymptotics.FKMLFractional
namespace Asymptotics.FKMLMixed

variable {a b p : ℝ}

private theorem vel (ha : 0 < a) (hp : p ∈ Ioo (0 : ℝ) 1) :
    velocity a p = 1 / a ^ 2 + p ^ a * log p / a - p ^ a / a ^ 2 := by
  have h := (((hasDerivAt_id' a).const_rpow hp.1).const_sub 1).div
    (hasDerivAt_id' a) ha.ne'
  have he := (shape_deriv ⟨hp.1, hp.2.le⟩ a).unique (h.neg.congr_of_eventuallyEq (by
    filter_upwards [eventually_ne_nhds ha.ne'] with t ht
    simp [tail, ht]))
  rw [he]
  field_simp
  ring

abbrev V := EuclideanSpace ℝ (Fin 3)

def score (a b p : ℝ) : V := WithLp.toLp 2 ![
  scaleScore a b p + locationScore a b p / a,
  leftScore a b p - locationScore a b p / a ^ 2, rightScore a b p]

theorem measurable_score (a b : ℝ) : Measurable (score a b) := by
  have hl := measurable_leftScore a b
  have hr : Measurable (rightScore a b) :=
    (measurable_leftScore b a).comp (measurable_const.sub measurable_id)
  have hm : Measurable (locationScore a b) := by unfold locationScore contribution; fun_prop
  have hs : Measurable (scaleScore a b) := by unfold scaleScore quantile tail; fun_prop
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).measurable.comp
  apply Measurable.of_eval
  intro i
  fin_cases i
  · exact hs.add (hm.div_const a)
  · exact hl.sub (hm.div_const _)
  · exact hr

section Closed
variable (ha : a ∈ Ico (1 / 2 : ℝ) 1) (hb : b ∈ Ico (-1 : ℝ) (1 / 2))
include ha hb

private theorem weighted (f : ℝ → ℝ) (hf : Measurable f) (h2 : MemLp f 2 unitLaw)
    (h : ∀ u ∈ Ioo (0 : ℝ) 1, |u ^ a * f u| ≤ 2) :
    MemLp (fun u ↦ u ^ a * f u * locationScore a b u) 2 unitLaw := by
  have hr := (contribution_memLp (b := a) hb.2).comp_measurePreserving reflection
  apply ((hr.abs.const_mul 2).add (h2.abs.const_mul (1 - a))).mono'
    (by apply Measurable.aestronglyMeasurable; unfold locationScore contribution; fun_prop)
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
  rw [norm_eq_abs, locationScore, mul_sub]
  apply (abs_sub _ _).trans
  apply add_le_add
  · rw [abs_mul]
    exact mul_le_mul_of_nonneg_right (h u hu) (abs_nonneg _)
  rw [abs_mul]
  refine (mul_le_mul_of_nonneg_left (contribution_bound ha.2 hu) (abs_nonneg _)).trans_eq ?_
  rw [abs_mul, abs_of_pos (rpow_pos_of_pos hu.1 _), Real.rpow_neg hu.1.le]
  have hx := rpow_pos_of_pos hu.1 a
  change _ = (1 - a) * |f u|
  field_simp

theorem components_closed : ∀ i : Fin 3, MemLp (fun u ↦ score a b u i) 2 unitLaw := by
  have ha0 : 0 < a := by linarith [ha.1]
  have hb1 : b < 1 := by linarith [hb.2]
  have h₀ := weighted ha hb _ measurable_const (memLp_const (1 : ℝ)) (by
    intro u hu
    rw [mul_one, abs_of_pos (rpow_pos_of_pos hu.1 _)]
    exact (rpow_le_one hu.1.le hu.2.le ha0.le).trans (by norm_num))
  intro i
  fin_cases i
  · have ht : MemLp (fun u ↦ tail b (1 - u) * locationScore a b u) 2 unitLaw := by
      apply (((reflected_tail_memLp hb.2).abs.const_mul (1 - b)).comp_measurePreserving
        reflection |>.add (memLp_const (1 - a))).mono'
        (by apply Measurable.aestronglyMeasurable; unfold tail locationScore contribution; fun_prop)
      filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
      rw [norm_eq_abs, locationScore, mul_sub]
      apply (abs_sub _ _).trans
      exact add_le_add (same_bound hb1 ⟨sub_pos.mpr hu.2, sub_lt_self _ hu.1⟩)
        (opposite_bound ha.2 hb1 hu)
    apply ((ht.add (h₀.mul_const a⁻¹)).sub (memLp_const (1 : ℝ))).ae_eq
    filter_upwards with u
    change _ + u ^ a * 1 * locationScore a b u * a⁻¹ - 1 =
      scaleScore a b u + locationScore a b u / a
    rw [scaleScore, quantile, show tail a u = _ from ite_eq_right ha0.ne']
    ring
  · have h₁ := weighted ha hb log measurable_log FKMLJoint.log_memLp (by
      intro u hu
      rw [abs_mul, abs_of_pos (rpow_pos_of_pos hu.1 _)]
      exact (FKMLJoint.Sensitivity.log_power ha.1 hu).trans (by linarith [hu.1]))
    have hd : MemLp (fun u ↦ u ^ (a - 1) * log u * displacement a b u) 2 unitLaw := by
      apply FKMLJoint.log_memLp.abs.mono'
        (by apply Measurable.aestronglyMeasurable; unfold displacement; fun_prop)
      filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
      have hx := hu.1
      have hy := sub_pos.mpr hu.2
      rw [norm_eq_abs, displacement, abs_mul, abs_mul, abs_neg, abs_of_pos (rpow_pos_of_pos hx _),
        abs_inv, abs_of_pos (by positivity : 0 < u ^ (a - 1) + (1 - u) ^ (b - 1)),
        ← div_eq_mul_inv, div_le_iff₀ (by positivity), mul_comm]
      exact mul_le_mul_of_nonneg_left (le_add_of_nonneg_right (by positivity)) (abs_nonneg _)
    apply ((hd.add (h₁.mul_const a⁻¹)).sub (h₀.mul_const (a ^ 2)⁻¹)).ae_eq
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
    simp [score, leftScore, vel ha0 hu, div_eq_mul_inv]
    ring
  exact (leftScore_memLp_of_lt_one hb.2 ha.2).comp_measurePreserving reflection

omit ha hb in
private theorem inner_eq (a b u : ℝ) (v : V) :
    ⟪score a b u, v⟫ = fullScore a b (v 0 / a - v 1 / a ^ 2) (v 0) (v 1) (v 2) u := by
  simp [score, PiLp.inner_apply, Fin.sum_univ_succ, RCLike.inner_apply, fullScore, projection]
  ring

private theorem square (v : V) : MemLp (fun u ↦ ⟪score a b u, v⟫) 2 unitLaw := by
  have h := components_closed ha hb
  apply ((((h 0).const_mul (v 0)).add ((h 1).const_mul (v 1))).add
    ((h 2).const_mul (v 2))).ae_eq
  filter_upwards with u
  simp [PiLp.inner_apply, Fin.sum_univ_succ, RCLike.inner_apply]
  ring

private def flux (a b : ℝ) (v : V) (u : ℝ) :=
  (v 0 / a - v 1 / a ^ 2) * displacement a b u + v 0 * scaleFlux a b u +
    v 1 * shapeFlux a b u - v 2 * shapeFlux b a (1 - u)

omit ha hb in
private theorem derive (v : V) (hp : p ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (flux a b v) ⟪score a b p, v⟫ p := by
  have h := (shapeFlux_deriv (a := b) (b := a)
    (show 1 - p ∈ Ioo (0 : ℝ) 1 from ⟨sub_pos.mpr hp.2, sub_lt_self _ hp.1⟩)).comp p
      ((hasDerivAt_id' p).const_sub 1)
  rw [inner_eq]
  unfold flux
  convert ((((displacement_deriv (a := a) (b := b) hp).const_mul
    (v 0 / a - v 1 / a ^ 2)).add ((scaleFlux_deriv (a := a) (b := b) hp).const_mul (v 0))).add
      ((shapeFlux_deriv (a := a) (b := b) hp).const_mul (v 1))).sub (h.const_mul (v 2)) using 1
  all_goals first | rfl | simp [fullScore, projection, rightScore]

omit hb in
private theorem fast_left :
    Tendsto (shapeFlux a b) (𝓝[>] 0) (𝓝 0) := by
  have ha0 : 0 < a := by linarith [ha.1]
  let C := 1 / a ^ 2 + 2 / a + 1 / a ^ 2
  have h := (tendsto_zero_iff_norm_tendsto_zero.mp
    (left_limit (b := b) ha.2)).const_mul C
  rw [mul_zero] at h
  apply tendsto_zero_iff_norm_tendsto_zero.mpr
  apply squeeze_zero' (Eventually.of_forall fun _ ↦ norm_nonneg _) _ h
  filter_upwards [Ioo_mem_nhdsGT (zero_lt_one : (0 : ℝ) < 1)] with u hu
  rw [shapeFlux, norm_mul]
  apply mul_le_mul_of_nonneg_right _ (norm_nonneg _)
  rw [norm_eq_abs, vel ha0 hu]
  refine (abs_sub _ _).trans (add_le_add ((abs_add_le _ _).trans (add_le_add ?_ ?_)) ?_)
  · exact le_of_eq (abs_of_nonneg (by positivity))
  · rw [abs_div, abs_mul, abs_of_pos ha0, abs_of_pos (rpow_pos_of_pos hu.1 _)]
    exact div_le_div_of_nonneg_right ((FKMLJoint.Sensitivity.log_power ha.1 hu).trans
      (by linarith [hu.1])) ha0.le
  rw [abs_div, abs_of_pos (rpow_pos_of_pos hu.1 _), abs_of_nonneg (sq_nonneg _)]
  exact div_le_div_of_nonneg_right (rpow_le_one hu.1.le hu.2.le ha0.le) (sq_nonneg _)

private theorem ends (v : V) :
    Tendsto (flux a b v) (𝓝[>] 0) (𝓝 0) ∧ Tendsto (flux a b v) (𝓝[<] 1) (𝓝 0) := by
  have h₁ : a ∈ Ico (-1 : ℝ) 1 := ⟨by linarith [ha.1], ha.2⟩
  have h₂ : b ∈ Ico (-1 : ℝ) 1 := ⟨hb.1, by linarith [hb.2]⟩
  have hl : Tendsto (fun x : ℝ ↦ 1 - x) (𝓝[>] 0) (𝓝[<] 1) := by
    rw [tendsto_nhdsWithin_iff]; constructor
    · simpa using ((show Continuous (fun x : ℝ ↦ 1 - x) by fun_prop).continuousAt
        (x := 0)).continuousWithinAt (s := Ioi 0) |>.tendsto
    filter_upwards [self_mem_nhdsWithin] with x hx using sub_lt_self _ hx
  have hr : Tendsto (fun x : ℝ ↦ 1 - x) (𝓝[<] 1) (𝓝[>] 0) := by
    rw [tendsto_nhdsWithin_iff]; constructor
    · simpa using ((show Continuous (fun x : ℝ ↦ 1 - x) by fun_prop).continuousAt
        (x := 1)).continuousWithinAt (s := Iio 1) |>.tendsto
    filter_upwards [self_mem_nhdsWithin] with x hx using sub_pos.mpr hx
  have hd : Tendsto (displacement a b) (𝓝[<] 1) (𝓝 0) := by
    unfold displacement
    simpa [Function.comp_def, displacement, add_comm] using (left_limit (b := a) h₂.2).comp hr
  unfold flux
  constructor
  · simpa [Function.comp_def] using ((((left_limit (b := b) ha.2).const_mul
      (v 0 / a - v 1 / a ^ 2)).add ((flux_left h₁ h₂).const_mul (v 0))).add
        ((fast_left (b := b) ha).const_mul (v 1))).sub
          (((shapeFlux_right (a := b) ha.2).comp hl).const_mul (v 2))
  simpa [Function.comp_def] using (((hd.const_mul (v 0 / a - v 1 / a ^ 2)).add
    ((flux_right h₁ h₂).const_mul (v 0))).add ((shapeFlux_right (a := a) h₂.2).const_mul
      (v 1))).sub (((shapeFlux_left (b := a) hb.2).comp hr).const_mul (v 2))

def info (a b : ℝ) := scoreCovariance unitLaw (score a b)

theorem moments_closed : ScoreMoments unitLaw (score a b) (info a b) := by
  apply ScoreMoments.of_projections (measurable_score a b) (square ha hb)
  · intro v
    have hi : IntervalIntegrable (fun u ↦ ⟪score a b u, v⟫) volume 0 1 := by
      rw [intervalIntegrable_iff_integrableOn_Ioo_of_le zero_le_one]
      exact (square ha hb v).integrable (by norm_num)
    have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto zero_lt_one
      (fun _ hu ↦ derive v hu) hi (ends ha hb v).1 (ends ha hb v).2
    rwa [intervalIntegral.integral_of_le zero_le_one, integral_Ioc_eq_integral_Ioo, sub_zero] at h
  intro v hv
  have he (u : ℝ) (hu : u ∈ Ioo (0 : ℝ) 1) : flux a b v u = 0 := by
    have hi : IntervalIntegrable (fun p ↦ ⟪score a b p, v⟫) volume 0 u := by
      rw [intervalIntegrable_iff_integrableOn_Ioo_of_le hu.1.le]
      exact (show IntegrableOn (fun p ↦ ⟪score a b p, v⟫) (Ioo 0 1) volume from
        (square ha hb v).integrable (by norm_num)).mono_set (Ioo_subset_Ioo le_rfl hu.2.le)
    have hr := (derive (a := a) (b := b) v hu).continuousAt.continuousWithinAt
      (s := Iio u) |>.tendsto
    have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto hu.1
      (fun _ hp ↦ derive v ⟨hp.1, hp.2.trans hu.2⟩) hi (ends ha hb v).1 hr
    rw [intervalIntegral.integral_of_le hu.1.le, integral_Ioc_eq_integral_Ioo, sub_zero] at h
    rw [← h]
    exact integral_eq_zero_of_ae (ae_mono (show volume.restrict (Ioo 0 u) ≤ unitLaw from
      Measure.restrict_mono (Ioo_subset_Ioo le_rfl hu.2.le) le_rfl) hv)
  have hv' := velocity_separates (x := v 0 / a - v 1 / a ^ 2) (y := v 0) (z := v 1)
    (w := v 2) ha.2 (show b < 1 by linarith [hb.2]) (by
      intro u hu
      have hx := hu.1
      have hy := sub_pos.mpr hu.2
      have hd : displacement b a (1 - u) = displacement a b u := by
        simp [displacement, add_comm]
      have h := he u hu
      unfold flux scaleFlux shapeFlux at h
      rw [hd] at h
      apply (mul_eq_zero.mp (show _ * displacement a b u = 0 by linear_combination h)).resolve_right
      exact (show displacement a b u < 0 from neg_neg_of_pos (by positivity)).ne)
  ext i
  fin_cases i
  · exact hv'.2.1
  · exact hv'.2.2.1
  · exact hv'.2.2.2

end Closed

variable (ha : a ∈ Ioo (1 / 2 : ℝ) 1) (hb : b ∈ Ico (-1 : ℝ) (1 / 2))
include ha hb

theorem components : ∀ i : Fin 3, MemLp (fun u ↦ score a b u i) 2 unitLaw :=
  components_closed ⟨ha.1.le, ha.2⟩ hb

theorem moments : ScoreMoments unitLaw (score a b) (info a b) :=
  moments_closed ⟨ha.1.le, ha.2⟩ hb

open Asymptotics.Endpoint Asymptotics.Edge.Window
attribute [local instance] poissonLaw_probability

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {m : ℕ}

theorem left_joint (s : IIDSample P unitLaw) (v : Fin m → ℝ) :
    TendstoInDistribution (fun n w ↦
      (sampleRecord 1 (1 / a) (leftGaps s a b) v n w, normalizedScore s (score a b) n w))
      atTop (fun z : PoissonSpace × V ↦ (limitRecord (1 / a) v z.1, z.2))
      (fun _ ↦ P) ((poissonLaw (1 / a)).prod (multivariateGaussian 0 (info a b))) := by
  have h := moments ha hb
  exact record_score s (leftGaps s a b) ((measurable_gap a b).comp measurable_inside)
    (fun _ _ ↦ rfl) ha ⟨hb.1, by linarith [hb.2]⟩ h.measurable_score h.memLp (h.clt s) v

/-- Read the three coordinates as log scale, right shape, left shape. -/
theorem right_joint (s : IIDSample P unitLaw) (v : Fin m → ℝ) :
    TendstoInDistribution (fun n w ↦
      (sampleRecord 1 (1 / a) (rightGaps s b a) v n w,
        normalizedScore s (fun u ↦ score a b (1 - u)) n w))
      atTop (fun z : PoissonSpace × V ↦ (limitRecord (1 / a) v z.1, z.2))
      (fun _ ↦ P) ((poissonLaw (1 / a)).prod (multivariateGaussian 0 (info a b))) := by
  have h := moments ha hb
  let s' : IIDSample P unitLaw :=
    { obs := fun i w ↦ 1 - s.obs i w
      independent := s.independent.comp (fun _ x ↦ 1 - x) (fun _ ↦ reflection.measurable)
      law := fun i ↦ (HasLaw.mk reflection.measurable.aemeasurable reflection.map_eq).comp
        (s.law i) }
  exact record_score s (rightGaps s b a)
    ((measurable_gap a b).comp (measurable_const.sub measurable_inside))
    (fun _ _ ↦ rfl) ha ⟨hb.1, by linarith [hb.2]⟩
    (h.measurable_score.comp reflection.measurable) (h.memLp.comp_measurePreserving reflection)
    (h.clt s') v

end Asymptotics.FKMLMixed
