module

public import Asymptotics.Families.FKMLRegularLocation
public import Asymptotics.Families.FKMLGlobalRadial
import all Asymptotics.Families.FKMLJointScore
import Mathlib.Tactic

set_option linter.style.header false

/-!
# FKML location and log-scale score projections below both critical lines

The unbounded quantile cancels against its own derivative in each tail.
The opposite tail contributes a bounded cross term. No moment assumption
on the observations is needed.

## Deviations
These limits concern scores at truth for issue #114. Shape directions and
the transfer from scores to global maximizers require separate arguments.
-/

@[expose] public section
noncomputable section
open Real MeasureTheory Set Filter Topology ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLRegular

variable {a b p : ℝ}

def quantile (a b p : ℝ) := tail b (1 - p) - tail a p

def scaleScore (a b p : ℝ) := quantile a b p * locationScore a b p - 1

theorem quantile_deriv (hp : p ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (quantile a b) (p ^ (a - 1) + (1 - p) ^ (b - 1)) p := by
  have h := physical_deriv ((0, 1), a, b) hp
  unfold physical at h
  unfold quantile
  simpa using h

private theorem tail_mvt (a : ℝ) (hp : p ∈ Ioo (0 : ℝ) 1) (ha : a ≤ 1) :
    0 ≤ tail a p ∧ tail a p ≤ (1 - p) * p ^ (a - 1) := by
  obtain ⟨z, hz, he⟩ := exists_hasDerivAt_eq_slope (tail a) (fun u ↦ -(u ^ (a - 1))) hp.2
    (fun u hu ↦ (tail_deriv a (hp.1.trans_le hu.1)).continuousAt.continuousWithinAt)
    (fun u hu ↦ tail_deriv a (hp.1.trans hu.1))
  have h := Real.rpow_le_rpow_of_nonpos hp.1 hz.1.le (sub_nonpos.mpr ha)
  rw [show tail a 1 = 0 by simp [tail], eq_div_iff (sub_pos.mpr hp.2).ne'] at he
  have heq : tail a p = (1 - p) * z ^ (a - 1) := by linarith
  rw [heq]
  exact ⟨mul_nonneg (sub_pos.mpr hp.2).le (rpow_nonneg (hp.1.trans hz.1).le _),
    mul_le_mul_of_nonneg_left h (sub_pos.mpr hp.2).le⟩

theorem reflected_tail_memLp (ha : a < 1 / 2) :
    MemLp (tail (-a)) 2 unitLaw := by
  by_cases hz : a = 0
  · subst a
    unfold tail
    simpa [tail, Pi.neg_def] using Asymptotics.FKMLJoint.log_memLp.neg
  have hi := power_memLp ha
  unfold tail
  simpa [tail, hz, Pi.sub_def, Pi.mul_def, div_eq_mul_inv] using
    ((memLp_const (1 : ℝ)).sub hi).mul_const (-a)⁻¹

private theorem same_bound (ha : a < 1) (hp : p ∈ Ioo (0 : ℝ) 1) :
    |tail a p * contribution a b p| ≤ (1 - a) * |tail (-a) p| := by
  have he : tail a p * p ^ (-a) = tail (-a) p := by
    by_cases hz : a = 0
    · simp [hz]
    unfold tail
    simp only [ite_eq_right hz, ite_eq_right (neg_ne_zero.mpr hz), Real.rpow_neg hp.1.le]
    have hn := (rpow_pos_of_pos hp.1 a).ne'
    field_simp
    ring
  rw [abs_mul, ← he, abs_mul, abs_of_pos (rpow_pos_of_pos hp.1 (-a))]
  exact (mul_le_mul_of_nonneg_left (contribution_bound ha hp) (abs_nonneg _)).trans_eq
    (by ring)

private theorem opposite_bound (ha : a < 1) (hb : b < 1) (hp : p ∈ Ioo (0 : ℝ) 1) :
    |tail b (1 - p) * contribution a b p| ≤ 1 - a := by
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  have hc := sub_pos.mpr ha
  obtain ⟨h0, ht⟩ := tail_mvt b ⟨hy, sub_lt_self _ hx⟩ hb.le
  rw [sub_sub_cancel] at ht
  unfold contribution
  rw [abs_of_nonneg (by positivity), ← mul_div_assoc, div_le_iff₀ (by positivity)]
  refine (mul_le_mul_of_nonneg_right ht (by positivity)).trans ?_
  rw [show a - 2 = a - 1 - 1 by ring, Real.rpow_sub hx (a - 1) 1, rpow_one]
  have h : (1 - p) ^ (b - 1) * p ^ (a - 1) ≤
      (p ^ (a - 1) + (1 - p) ^ (b - 1)) ^ 2 := by
    rw [sq]
    exact mul_le_mul (le_add_of_nonneg_left (by positivity))
      (le_add_of_nonneg_right (by positivity)) (by positivity) (by positivity)
  refine le_trans (le_of_eq ?_) (mul_le_mul_of_nonneg_left h hc.le)
  field_simp

private theorem weighted_memLp (ha : a < 1 / 2) (hb : b < 1 / 2) :
    MemLp (fun u ↦ quantile a b u * contribution a b u) 2 unitLaw := by
  apply ((memLp_const (1 - a)).add ((reflected_tail_memLp ha).abs.const_mul (1 - a))).mono'
    (by apply Measurable.aestronglyMeasurable; unfold quantile tail contribution; fun_prop)
  unfold unitLaw
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
  rw [Real.norm_eq_abs, quantile, sub_mul]
  exact (abs_sub _ _).trans (add_le_add (opposite_bound (by linarith) (by linarith) hu)
    (same_bound (by linarith) hu))

theorem scaleScore_memLp (ha : a < 1 / 2) (hb : b < 1 / 2) :
    MemLp (scaleScore a b) 2 unitLaw := by
  have h := (((weighted_memLp hb ha).comp_measurePreserving reflection).neg.sub
    (weighted_memLp ha hb)).sub (memLp_const (1 : ℝ))
  apply h.ae_eq
  filter_upwards with u
  simp only [Pi.sub_apply, Pi.neg_apply, Function.comp_apply, scaleScore, locationScore,
    quantile, sub_sub_cancel]
  ring

def scaleFlux (a b p : ℝ) := quantile a b p * displacement a b p

theorem scaleFlux_deriv (hp : p ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (scaleFlux a b) (scaleScore a b p) p := by
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  have hn : p ^ (a - 1) + (1 - p) ^ (b - 1) ≠ 0 := by positivity
  convert (quantile_deriv (a := a) (b := b) hp).mul (displacement_deriv hp) using 1
  · rfl
  rw [scaleScore, displacement, mul_neg, mul_inv_cancel₀ hn]
  ring

section
variable (ha : a ∈ Ico (-1 : ℝ) 1) (hb : b ∈ Ico (-1 : ℝ) 1)
include ha hb

theorem flux_left : Tendsto (scaleFlux a b) (𝓝[>] 0) (𝓝 0) := by
  have hl := left_limit (a := a) (b := b) (by linarith [ha.2])
  have hs : Tendsto (fun u ↦ scaleFlux a b u ^ 2) (𝓝[>] 0) (𝓝 0) := by
    apply squeeze_zero' (Eventually.of_forall fun u ↦ sq_nonneg _)
      (g := fun u ↦ -32 * displacement a b u) _ (by simpa using hl.const_mul (-32))
    filter_upwards [Ioo_mem_nhdsGT (zero_lt_one : (0 : ℝ) < 1)] with u hu
    have hx := hu.1
    have hy := sub_pos.mpr hu.2
    let D := u ^ (a - 1) + (1 - u) ^ (b - 1)
    have hd : 0 < D := by unfold D; positivity
    have hq : quantile a b u ^ 2 ≤ 32 * D := by
      unfold quantile D
      nlinarith [tail_square (a := a) ⟨ha.1, by linarith [ha.2]⟩ hu,
        tail_square (a := b) ⟨hb.1, by linarith [hb.2]⟩ ⟨hy, sub_lt_self _ hx⟩,
        sq_nonneg (tail b (1 - u) + tail a u)]
    change (quantile a b u * -D⁻¹) ^ 2 ≤ -32 * -D⁻¹
    field_simp
    linarith
  apply tendsto_zero_iff_norm_tendsto_zero.mpr
  simpa [Real.sqrt_sq_eq_abs, Real.norm_eq_abs] using hs.sqrt

theorem flux_right : Tendsto (scaleFlux a b) (𝓝[<] 1) (𝓝 0) := by
  have hf : Tendsto (fun x : ℝ ↦ 1 - x) (𝓝[<] 1) (𝓝[>] 0) := by
    rw [tendsto_nhdsWithin_iff]; constructor
    · simpa using ((show Continuous (fun x : ℝ ↦ 1 - x) by fun_prop).continuousAt
        (x := 1)).continuousWithinAt (s := Iio 1) |>.tendsto
    · filter_upwards [self_mem_nhdsWithin] with x hx using sub_pos.mpr hx
  have h := ((flux_left hb ha).comp hf).neg
  rw [neg_zero] at h
  refine h.congr' (Eventually.of_forall fun u ↦ ?_)
  simp only [Function.comp_apply, scaleFlux, quantile, displacement, sub_sub_cancel]
  rw [add_comm ((1 - u) ^ (b - 1))]
  ring

end

variable (ha : a ∈ Ico (-1 : ℝ) (1 / 2)) (hb : b ∈ Ico (-1 : ℝ) (1 / 2))
include ha hb

theorem scaleScore_mean : ∫ u, scaleScore a b u ∂unitLaw = 0 := by
  have hi : IntervalIntegrable (scaleScore a b) volume 0 1 := by
    rw [intervalIntegrable_iff_integrableOn_Ioo_of_le zero_le_one]
    exact (scaleScore_memLp ha.2 hb.2).integrable (by norm_num)
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto zero_lt_one
    (fun _ hu ↦ scaleFlux_deriv hu) hi
    (flux_left ⟨ha.1, by linarith [ha.2]⟩ ⟨hb.1, by linarith [hb.2]⟩)
    (flux_right ⟨ha.1, by linarith [ha.2]⟩ ⟨hb.1, by linarith [hb.2]⟩)
  rwa [intervalIntegral.integral_of_le zero_le_one, integral_Ioc_eq_integral_Ioo, sub_zero] at h

theorem scaleScore_integral (hp : p ∈ Ioo (0 : ℝ) 1) :
    ∫ u in Ioo 0 p, scaleScore a b u = scaleFlux a b p := by
  have hi : IntervalIntegrable (scaleScore a b) volume 0 p := by
    rw [intervalIntegrable_iff_integrableOn_Ioo_of_le hp.1.le]
    exact (show IntegrableOn (scaleScore a b) (Ioo 0 1) volume from
      (scaleScore_memLp ha.2 hb.2).integrable (by norm_num)).mono_set
        (Ioo_subset_Ioo le_rfl hp.2.le)
  have hr := (scaleFlux_deriv (a := a) (b := b) hp).continuousAt.continuousWithinAt
    (s := Iio p) |>.tendsto
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto hp.1
    (fun _ hu ↦ scaleFlux_deriv ⟨hu.1, hu.2.trans hp.2⟩) hi
    (flux_left ⟨ha.1, by linarith [ha.2]⟩ ⟨hb.1, by linarith [hb.2]⟩) hr
  rwa [intervalIntegral.integral_of_le hp.1.le, integral_Ioc_eq_integral_Ioo, sub_zero] at h

def projection (a b x y u : ℝ) := x * locationScore a b u + y * scaleScore a b u

theorem projection_memLp (x y : ℝ) : MemLp (projection a b x y) 2 unitLaw :=
  ((locationScore_memLp ha.2 hb.2).const_mul x).add ((scaleScore_memLp ha.2 hb.2).const_mul y)

theorem projection_integral (x y : ℝ) (hp : p ∈ Ioo (0 : ℝ) 1) :
    ∫ u in Ioo 0 p, projection a b x y u =
      (x + y * quantile a b p) * displacement a b p := by
  have hle : volume.restrict (Ioo 0 p) ≤ unitLaw :=
    Measure.restrict_mono (Ioo_subset_Ioo le_rfl hp.2.le) le_rfl
  have hl := ((locationScore_memLp ha.2 hb.2).integrable (by norm_num)).mono_measure hle
  have hs := ((scaleScore_memLp ha.2 hb.2).integrable (by norm_num)).mono_measure hle
  unfold projection
  rw [integral_add (hl.const_mul x) (hs.const_mul y), integral_const_mul,
    integral_const_mul, locationScore_integral ha.2 hb.2 hp, scaleScore_integral ha hb hp,
    scaleFlux]
  ring

/-- Positive definiteness of the two-dimensional location and log-scale block. -/
theorem projection_information_pos {x y : ℝ} (hne : (x, y) ≠ (0, 0)) :
    0 < ∫ u, (projection a b x y u) ^ 2 ∂unitLaw := by
  apply lt_of_le_of_ne' (integral_nonneg fun _ ↦ sq_nonneg _)
  intro hz
  have he := (integral_eq_zero_iff_of_nonneg_ae (ae_of_all _ fun _ ↦ sq_nonneg _)
    (projection_memLp ha hb x y).integrable_sq).mp hz
  have vanish (u : ℝ) (hu : u ∈ Ioo (0 : ℝ) 1) : x + y * quantile a b u = 0 := by
    have h : (x + y * quantile a b u) * displacement a b u = 0 := by
      rw [← projection_integral ha hb x y hu]
      apply integral_eq_zero_of_ae
      filter_upwards [ae_mono (show volume.restrict (Ioo 0 u) ≤ unitLaw from
        Measure.restrict_mono (Ioo_subset_Ioo le_rfl hu.2.le) le_rfl) he] with z hz'
      exact sq_eq_zero_iff.mp hz'
    have hx := hu.1
    have hy := sub_pos.mpr hu.2
    exact (mul_eq_zero.mp h).resolve_right
      (show displacement a b u < 0 from neg_neg_of_pos (by positivity)).ne
  have hp : (1 / 4 : ℝ) ∈ Ioo (0 : ℝ) 1 := by constructor <;> norm_num
  have hq : (3 / 4 : ℝ) ∈ Ioo (0 : ℝ) 1 := by constructor <;> norm_num
  have hparam : ((0, 1), a, b) ∈ domain :=
    ⟨zero_lt_one, ⟨ha.1, by linarith [ha.2]⟩, ⟨hb.1, by linarith [hb.2]⟩⟩
  have hlt : quantile a b (1 / 4) < quantile a b (3 / 4) := by
    simpa [physical, quantile] using physical_strictMono hparam hp hq (by norm_num)
  have hy : y = 0 := (mul_eq_zero.mp (show y * (quantile a b (1 / 4) -
      quantile a b (3 / 4)) = 0 by linarith [vanish _ hp, vanish _ hq])).resolve_right
        (sub_ne_zero.mpr hlt.ne)
  exact hne (Prod.ext (by simpa [hy] using vanish _ hp) hy)

/-- Every fixed linear combination of both scores has a Gaussian limit. -/
theorem projection_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (s : IIDSample P unitLaw) (x y : ℝ) :
    TendstoInDistribution (normalizedScore s (projection a b x y)) atTop id (fun _ ↦ P)
      (gaussianReal 0 (∫ u, (projection a b x y u) ^ 2 ∂unitLaw).toNNReal) := by
  refine centered_clt s ?_ (projection_memLp ha hb x y) ?_
  · unfold projection scaleScore quantile tail locationScore contribution
    fun_prop
  · have hl := (locationScore_memLp ha.2 hb.2).integrable (by norm_num)
    have hs := (scaleScore_memLp ha.2 hb.2).integrable (by norm_num)
    unfold projection
    rw [integral_add (hl.const_mul x) (hs.const_mul y), integral_const_mul,
      integral_const_mul, locationScore_mean ha.2 hb.2, scaleScore_mean ha hb]
    ring

end Asymptotics.FKMLRegular
