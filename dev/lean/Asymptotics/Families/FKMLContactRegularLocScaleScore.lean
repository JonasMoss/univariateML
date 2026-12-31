module

public import Asymptotics.Families.FKMLContactGapScore
public import Asymptotics.Families.FKMLContactScaleMean
import all Asymptotics.Families.FKMLRegularScale
import Mathlib.Tactic

set_option linter.style.header false

/-! # FKML scale score at a fixed contact endpoint

Issue #142. Location and scale change together to hold the left endpoint
fixed. Their boundary fluxes cancel. The score converges jointly with
the contact spacing to an independent Gaussian variable.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Threshold
namespace Asymptotics.FKMLContact

def anchoredScore (r u : ℝ) := locationScore 1 r u + scaleScore 1 r u

def anchoredInfo (r : ℝ) := ∫ u, anchoredScore r u ^ 2 ∂unitLaw

theorem anchored_measurable (r : ℝ) : Measurable (anchoredScore r) := by
  unfold anchoredScore scaleScore quantile locationScore contribution tail
  fun_prop

theorem anchoredScore_eq (r u : ℝ) :
    anchoredScore r u = (u + tail r (1-u)) * contribution r 1 (1-u) - 1 := by
  simp [anchoredScore, scaleScore, locationScore, quantile,
    show tail 1 u = 1-u by simp [tail], show contribution 1 r u = 0 by simp [contribution]]
  ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (s : IIDSample P unitLaw) {r : ℝ} (hr : r ∈ Ico (-1:ℝ) (1/2))

include hr in
theorem anchored_memLp : MemLp (anchoredScore r) 2 unitLaw := by
  have h := ((contribution_memLp (b := 1) hr.2).abs.add
    ((reflected_tail_memLp hr.2).abs.const_mul (1-r))).comp_measurePreserving reflection
  apply (h.add (memLp_const (1:ℝ))).mono' (anchored_measurable r).aestronglyMeasurable
  unfold unitLaw
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
  rw [norm_eq_abs, anchoredScore_eq, add_mul]
  apply (abs_sub _ _).trans
  rw [abs_one]
  apply add_le_add_left
  apply (abs_add_le _ _).trans
  refine add_le_add ?_ (same_bound (by linarith [hr.2]) ⟨sub_pos.mpr hu.2,sub_lt_self _ hu.1⟩)
  rw [abs_mul,abs_of_pos hu.1]
  exact mul_le_of_le_one_left (abs_nonneg _) hu.2.le

private def flux (r u : ℝ) := displacement 1 r u + scaleFlux 1 r u

private theorem flux_deriv {u : ℝ} (hu : u ∈ Ioo (0:ℝ) 1) :
    HasDerivAt (flux r) (anchoredScore r u) u :=
  (displacement_deriv hu).add (scaleFlux_deriv hu)

private theorem flux_left_zero (r : ℝ) : Tendsto (flux r) (𝓝[>] 0) (𝓝 0) := by
  have hc : ContinuousAt (displacement 1 r) 0 := by
    unfold displacement
    simp only [sub_self,rpow_zero]
    fun_prop (disch := norm_num)
  have h := (hc.continuousWithinAt (s := Ioi 0)).tendsto.add (contact_flux_left r)
  unfold flux displacement
  simpa [flux,displacement,one_add_one_eq_two] using h

include hr in
private theorem flux_integral {v L : ℝ} (hv : v ∈ Ioc (0:ℝ) 1)
    (hl : Tendsto (flux r) (𝓝[<] v) (𝓝 L)) : ∫ u in Ioo 0 v, anchoredScore r u = L := by
  have hi : IntervalIntegrable (anchoredScore r) volume 0 v := by
    rw [intervalIntegrable_iff_integrableOn_Ioo_of_le hv.1.le]
    exact (show IntegrableOn (anchoredScore r) (Ioo 0 1) volume from
      (anchored_memLp hr).integrable (by norm_num)).mono_set (Ioo_subset_Ioo le_rfl hv.2)
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto hv.1
    (fun _ hu ↦ flux_deriv ⟨hu.1,hu.2.trans_le hv.2⟩) hi (flux_left_zero r) hl
  rwa [intervalIntegral.integral_of_le hv.1.le, integral_Ioc_eq_integral_Ioo, sub_zero] at h

include hr in
theorem anchored_mean : ∫ u, anchoredScore r u ∂unitLaw = 0 := by
  have hf : Tendsto (fun x : ℝ ↦ 1-x) (𝓝[<] 1) (𝓝[>] 0) := by
    rw [tendsto_nhdsWithin_iff]; constructor
    · simpa using ((show Continuous (fun x : ℝ ↦ 1-x) by fun_prop).continuousAt
        (x := 1)).continuousWithinAt (s := Iio 1) |>.tendsto
    · filter_upwards [self_mem_nhdsWithin] with x hx using sub_pos.mpr hx
  have hd : Tendsto (displacement 1 r) (𝓝[<] 1) (𝓝 0) := by
    unfold displacement
    simpa [Function.comp_def,displacement,add_comm] using
      (left_limit (a := r) (b := 1) (by linarith [hr.2])).comp hf
  apply flux_integral hr ⟨zero_lt_one,le_rfl⟩
  unfold flux
  simpa only [zero_add] using hd.add (contact_flux_right ⟨hr.1,by linarith [hr.2]⟩)

include hr in
theorem anchoredInfo_pos : 0 < anchoredInfo r := by
  apply lt_of_le_of_ne' (integral_nonneg fun _ ↦ sq_nonneg _)
  intro hz
  have he := (integral_eq_zero_iff_of_nonneg_ae (ae_of_all _ fun _ ↦ sq_nonneg _)
    (anchored_memLp hr).integrable_sq).mp hz
  have hp : (1/2:ℝ) ∈ Ioo (0:ℝ) 1 := by constructor <;> norm_num
  have h : flux r (1/2) = 0 := by
    rw [← flux_integral hr ⟨hp.1,hp.2.le⟩ (flux_deriv hp).continuousAt.continuousWithinAt.tendsto]
    apply integral_eq_zero_of_ae
    filter_upwards [ae_mono (show volume.restrict (Ioo 0 (1/2:ℝ)) ≤ unitLaw from
      Measure.restrict_mono (Ioo_subset_Ioo le_rfl hp.2.le) le_rfl) he] with u hu
    exact sq_eq_zero_iff.mp hu
  have ht := (tail_mvt r (show 1-(1/2:ℝ) ∈ Ioo 0 1 by constructor <;> norm_num)
    (by linarith [hr.2])).1
  have hq : 0 < 1 + quantile 1 r (1/2) := by
    rw [quantile,show tail 1 (1/2) = 1/2 by norm_num [tail]]
    linarith
  rw [flux,scaleFlux,← one_add_mul] at h
  exact (mul_neg_of_pos_of_neg hq (neg_neg_of_pos (by positivity))).ne h

include hr in
theorem anchored_clt [IsProbabilityMeasure P] :
    let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*sampleMin (leftGaps s 1 r) n w,
      normalizedScore s (anchoredScore r) n w)) atTop id (fun _ ↦ P)
      ((expMeasure (1/2)).prod (gaussianReal 0 (anchoredInfo r).toNNReal)) :=
  gap_score s ⟨hr.1, by linarith [hr.2]⟩ (anchored_measurable r) (anchored_memLp hr)
    (centered_clt s (anchored_measurable r) (anchored_memLp hr) (anchored_mean hr))

end Asymptotics.FKMLContact
