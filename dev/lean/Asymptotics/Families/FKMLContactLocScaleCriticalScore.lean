module

public import Asymptotics.Families.FKMLContactRegularLocScaleScore
public import Asymptotics.Families.FKMLContactGapCritical
import all Asymptotics.Families.FKMLContactShapeNoise
import all Asymptotics.Families.FKMLContactRegularLocScaleScore
import all Asymptotics.Families.FKMLMixedResidual
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint critical scale score and contact minimum

Issue #142. The fixed-contact score differs from the centered critical
pole times 3/2 by a centered function of finite variance.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLMixed
open Asymptotics.Endpoint Asymptotics.Face
namespace Asymptotics.FKMLContact

local notation "c" => (1/2:ℝ)

private def correction (u : ℝ) := anchoredScore c u - (3/2)*basePole c 1 (1-u)

private theorem correction_meas : Measurable correction :=
  (anchored_measurable c).sub (measurable_const.mul
    ((basePole_measurable c 1).comp (measurable_const.sub measurable_id)))

private theorem correction_lp : MemLp correction 2 unitLaw := by
  have ht : c ∈ Ico (1/2:ℝ) 1 := ⟨le_rfl,by norm_num⟩
  have hR : MemLp (remainder c 1) 2 unitLaw := by
    apply (memLp_const (56 + |∫ x, x⁻¹ ∂gapLaw c 1|)).mono'
      (measurable_remainder _ _).aestronglyMeasurable
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
    simpa only [norm_eq_abs,show 1-2*c = 0 by norm_num,rpow_zero,mul_one] using rem_bound ht hu
  have hU : MemLp (fun u ↦ (u+u^c/c)*locationScore c 1 u) 2 unitLaw := by
    apply (memLp_const (3/2:ℝ)).mono'
      (by apply Measurable.aestronglyMeasurable; unfold locationScore contribution; fun_prop)
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
    have hp := hu.1
    have hl : u ≤ u^c := self_le_rpow_of_le_one hp.le hu.2.le ht.2.le
    rw [norm_eq_abs,abs_mul,abs_of_nonneg (by positivity : 0 ≤ u+u^c/c)]
    apply (mul_le_mul (show u+u^c/c ≤ 3*u^c by linarith)
      (loc_bound ht.2 hu) (abs_nonneg _) (by positivity)).trans
    rw [rpow_neg hp.le]
    have hx := rpow_pos_of_pos hp c
    field_simp
    norm_num
  apply ((((hR.const_mul (3/2:ℝ)).add hU).sub (memLp_const (1:ℝ))).comp_measurePreserving
    reflection).ae_eq
  filter_upwards with u
  simp only [Function.comp_apply,Pi.sub_apply,Pi.add_apply,correction,remainder,shift_eq]
  change 3/2*(-locationScore c 1 (1-u)/c-basePole c 1 (1-u)) +
    ((1-u)+(1-u)^c/c)*locationScore c 1 (1-u) - 1 = _
  simp [anchoredScore,scaleScore,quantile,locationScore,FKMLGlobal.tail]
  ring

private theorem correction_mean : ∫ u, correction u ∂unitLaw = 0 := by
  have ht : c ∈ Ioo (0:ℝ) 1 := by constructor <;> norm_num
  have hr : (1:ℝ) ∈ Icc (-1:ℝ) 1 := ⟨by norm_num,le_rfl⟩
  let f := fun u ↦ basePole c 1 (1-u)
  have hf : Integrable f unitLaw := FKMLDouble.reflected (basePole_integrable ht hr)
  have hz : ∫ u, f u ∂unitLaw = 0 :=
    ((HasLaw.mk reflection.measurable.aemeasurable reflection.map_eq).integral_comp
      (basePole_measurable c 1).aestronglyMeasurable).trans (basePole_mean_zero ht hr)
  have hi : Integrable (anchoredScore c) unitLaw := by
    simpa [Pi.add_def,correction,f] using (correction_lp.integrable one_le_two).add (hf.const_mul (3/2:ℝ))
  have hd : Tendsto (displacement 1 c) (𝓝[<] 1) (𝓝 0) := by
    have hu : Tendsto (fun x : ℝ ↦ 1-x) (𝓝[<] 1) (𝓝[>] 0) := by
      rw [tendsto_nhdsWithin_iff]
      constructor
      · simpa using ((show Continuous (fun x : ℝ ↦ 1-x) by fun_prop).continuousAt
          (x := 1)).continuousWithinAt (s := Iio 1) |>.tendsto
      filter_upwards [self_mem_nhdsWithin] with x hx using sub_pos.mpr hx
    unfold displacement
    simpa [Function.comp_def,displacement,add_comm] using
      (left_limit (a := c) (b := 1) ht.2).comp hu
  have hR : Tendsto (flux c) (𝓝[<] 1) (𝓝 0) := by
    unfold flux
    simpa only [zero_add] using hd.add (contact_flux_right ⟨by norm_num,ht.2⟩)
  have hI : IntervalIntegrable (anchoredScore c) volume 0 1 :=
    (intervalIntegrable_iff_integrableOn_Ioo_of_le zero_le_one).mpr hi
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto zero_lt_one
    (fun _ hu ↦ flux_deriv hu) hI (flux_left_zero c) hR
  rw [intervalIntegral.integral_of_le zero_le_one,integral_Ioc_eq_integral_Ioo,sub_zero] at h
  change ∫ u, anchoredScore c u ∂unitLaw = 0 at h
  change ∫ u, anchoredScore c u - (3/2)*f u ∂unitLaw = 0
  rw [integral_sub hi (hf.const_mul _),integral_const_mul,h,hz,mul_zero,sub_zero]

open Asymptotics.FKMLCritical

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw)

private theorem correction_small :
    TendstoInMeasure P (fun (n : ℕ) w ↦ ((0:ℝ),(√(log (n:ℝ)))⁻¹ * normalizedScore s correction n w))
      atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  simp only [sub_zero,← not_lt]
  change ∀ᶠ i in highProbability P, ‖((0:ℝ),(√(log (i.1:ℝ)))⁻¹ * normalizedScore s correction i.1 i.2)‖ < ε
  apply highProbability_of_bounded
    (boundedInProbability_of_limit (centered_clt s correction_meas correction_lp correction_mean))
  intro R hR
  have h := (tendsto_sqrt_atTop.comp (tendsto_log_atTop.comp
    (tendsto_natCast_atTop_atTop (R:=ℝ)))).inv_tendsto_atTop.mul_const R
  rw [zero_mul] at h
  filter_upwards [highProbability_atTop P (h.eventually (gt_mem_nhds hε))] with i hi hb
  rw [Prod.norm_def,norm_zero,max_eq_right (norm_nonneg _),norm_mul,
    Real.norm_of_nonneg (by positivity : 0 ≤ (√(log (i.1:ℝ)))⁻¹)]
  exact (mul_le_mul_of_nonneg_left hb (by positivity)).trans_lt hi

omit [IsProbabilityMeasure P] in
private theorem anchored_decomposition (n : ℕ) :
    ∀ᵐ w ∂P, (3/2:ℝ)*reference (rightGaps s 1 c) n w +
        (√(log (n:ℝ)))⁻¹ * normalizedScore s correction n w =
      (criticalRate n)⁻¹ * ∑ j ∈ Finset.range n, anchoredScore c (s.obs j w) := by
  filter_upwards [sample_interior s] with w hw
  have href : reference (rightGaps s 1 c) n w =
      (criticalRate n)⁻¹ * ∑ j ∈ Finset.range n, basePole c 1 (1-s.obs j w) := by
    simp only [reference,Edge.score,rightGaps,basePole,poleTerm,inside,hw,ite_true,add_zero,
      mul_inv,show 1/c-1 = 1 by norm_num,one_mul,← Finset.mul_sum,Finset.sum_sub_distrib,
      Finset.sum_const,Finset.card_range,nsmul_eq_mul]
    ring
  simp only [href,normalizedScore,smul_eq_mul,correction,Finset.sum_sub_distrib,← Finset.mul_sum]
  rw [criticalRate,Real.sqrt_mul (by positivity : 0 ≤ (n:ℝ)),mul_inv]
  ring

theorem critical_anchored_error :
    Tendsto (fun i ↦ (criticalRate i.1)⁻¹ *
      (∑ j ∈ Finset.range i.1, anchoredScore c (s.obs j i.2)) -
      (3/2:ℝ)*reference (rightGaps s 1 c) i.1 i.2) (highProbability P) (𝓝 0) := by
  refine (highProbability_tendsto (correction_small s)).snd_nhds.congr' ?_
  apply highProbability_of_ae
  filter_upwards with n
  filter_upwards [anchored_decomposition s n] with w hw
  rw [← hw,add_sub_cancel_left]

theorem critical_anchored_limit :
    TendstoInDistribution (fun n w ↦ (spacing s c n w,
      (criticalRate n)⁻¹ * ∑ j ∈ Finset.range n, anchoredScore c (s.obs j w))) atTop
      (fun z : ℝ × ℝ ↦ (z.1,(3/2:ℝ)*z.2)) (fun _ ↦ P) (contactLaw.prod (gaussianReal 0 1)) := by
  have hc := centered_clt s correction_meas correction_lp correction_mean
  have h := (critical_limit s).continuous_comp
    (show Continuous (fun z : ℝ × ℝ ↦ (z.1,(3/2:ℝ)*z.2)) by fun_prop)
  have h' := h.add_of_tendstoInMeasure_const (correction_small s)
    (fun n ↦ aemeasurable_const.prodMk (aemeasurable_const.mul (hc.forall_aemeasurable n)))
  refine h'.congr (fun n ↦ ?_) (ae_of_all _ fun z ↦ add_zero _)
  filter_upwards [anchored_decomposition s n] with w hw
  exact Prod.ext (add_zero _) hw

end Asymptotics.FKMLContact
