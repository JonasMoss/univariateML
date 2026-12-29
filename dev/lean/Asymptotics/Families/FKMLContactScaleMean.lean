module

public import Asymptotics.Families.FKMLRegularScale
import all Asymptotics.Families.FKMLRegularScale
import all Asymptotics.Families.FKMLGlobalRadial
import Mathlib.Tactic

set_option linter.style.header false

/-! # FKML scale score with one contact

Issue #142. The left flux is 1/2, giving a nonzero scale-score mean.
The integrable bound allows fitted probabilities with a lower bound on
their complementary probabilities and a compact range of opposite shapes.
-/

public section
noncomputable section
open Real MeasureTheory Set Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

variable {b c r u v : ℝ}

private theorem reflected_bound (hb : b < 1) (hr : r ∈ Icc (-1:ℝ) b)
    (hu : u ∈ Ioo (0:ℝ) 1) :
    |tail (-r) u| ≤ 4 * u ^ (-(1+b)/2) := by
  have h := tail_scaled (show -r ∈ Icc (-1:ℝ) 1 from
    ⟨by linarith [hr.2],by linarith [hr.1]⟩) hu
  rw [abs_mul, abs_of_pos (rpow_pos_of_pos hu.1 _)] at h
  calc
    _ ≤ 4 * u ^ (-((1- -r)/2)) := by
      rwa [rpow_neg hu.1.le, ← div_eq_mul_inv, le_div_iff₀ (rpow_pos_of_pos hu.1 _)]
    _ ≤ _ := mul_le_mul_of_nonneg_left (rpow_le_rpow_of_exponent_ge hu.1 hu.2.le
      (by linarith [hr.2])) (by norm_num)

theorem scale_envelope (hb : b < 1) (hc : 0 < c) :
    ∃ H : ℝ → ℝ, Integrable H unitLaw ∧ ∀ u ∈ Ioo (0:ℝ) 1, ∀ v ∈ Ioo (0:ℝ) 1,
      ∀ r ∈ Icc (-1:ℝ) b, c*(1-u) ≤ 1-v → |scaleScore 1 r v| ≤ H u := by
  by_cases h : b < -1
  · refine ⟨fun _ ↦ 0,integrable_zero _ _ _,?_⟩
    intro u hu v hv r hr
    exact (h.not_ge (hr.1.trans hr.2)).elim
  let a := -(1+b)/2
  have ha : -1 < a := by unfold a; linarith
  have ha' : a ≤ 0 := by unfold a; linarith
  have hi : Integrable (fun x : ℝ ↦ x ^ a) unitLaw :=
    (intervalIntegral.integrableOn_Ioo_rpow_iff zero_lt_one).mpr ha
  refine ⟨fun u ↦ 10 * c ^ a * (1-u) ^ a + 1,
    (((FKMLRegular.reflection.integrable_comp hi.aestronglyMeasurable).mpr hi).const_mul _).add (integrable_const _),?_⟩
  intro u hu v hv r hr hgap
  have hp : 1-v ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr hv.2,sub_lt_self _ hv.1⟩
  have he : (1-v) ^ a ≤ c ^ a * (1-u) ^ a := by
    rw [← mul_rpow hc.le (sub_pos.mpr hu.2).le]
    exact rpow_le_rpow_of_nonpos (mul_pos hc (sub_pos.mpr hu.2)) hgap ha'
  have ht := same_bound (b:=1) (hr.2.trans_lt hb) hp
  have hz := mul_le_mul (show 1-r ≤ 2 by linarith [hr.1]) (reflected_bound hb hr hp)
    (abs_nonneg _) (by norm_num)
  have hl : |tail 1 v * contribution r 1 (1-v)| ≤ 2 * (1-v) ^ a := by
    rw [abs_mul]
    have ht1 : |tail 1 v| ≤ 1 := by
      simp [tail,abs_of_pos hp.1,hv.1.le]
    refine (mul_le_mul ht1 (contribution_bound (hr.2.trans_lt hb) hp)
      (abs_nonneg _) one_pos.le).trans ?_
    rw [one_mul]
    exact mul_le_mul (by linarith [hr.1]) (rpow_le_rpow_of_exponent_ge hp.1 hp.2.le
      (by unfold a; linarith [hr.2])) (rpow_nonneg hp.1.le _) (by norm_num)
  rw [scaleScore,locationScore,show contribution 1 r v = 0 by simp [contribution],
    sub_zero,quantile,sub_mul]
  apply (abs_sub _ _).trans
  rw [abs_one]
  apply add_le_add_left
  apply (abs_sub _ _).trans
  apply (add_le_add (ht.trans hz) hl).trans
  change 2 * (4 * (1-v) ^ a) + 2 * (1-v) ^ a ≤ _
  linarith

theorem scale_integrable (hr : r ∈ Ico (-1:ℝ) 1) :
    Integrable (scaleScore 1 r) unitLaw := by
  obtain ⟨H,hH,h⟩ := scale_envelope hr.2 one_pos
  apply hH.mono' (by
    apply Measurable.aestronglyMeasurable
    unfold scaleScore quantile locationScore contribution tail
    fun_prop)
  unfold unitLaw
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
  exact h u hu u hu r ⟨hr.1,le_rfl⟩ (by simp)

theorem contact_flux_left (r : ℝ) : Tendsto (scaleFlux 1 r) (𝓝[>] 0) (𝓝 (1/2)) := by
  have ht : ContinuousAt (tail r) 1 := (tail_deriv r one_pos).continuousAt
  have hf : ContinuousAt (scaleFlux 1 r) 0 := by
    unfold scaleFlux quantile displacement
    simp only [sub_self,rpow_zero,show tail 1 = fun x : ℝ ↦ 1-x by ext; simp [tail]]
    have hg : ContinuousAt (fun x : ℝ ↦ tail r (1-x)) 0 :=
      (show ContinuousAt (tail r) (1-(0:ℝ)) from by simpa using ht).comp (by fun_prop)
    exact (hg.sub (by fun_prop)).mul (ContinuousAt.neg
      (ContinuousAt.inv₀ (by fun_prop (disch:=norm_num)) (by norm_num)))
  simpa [scaleFlux,quantile,displacement,tail,one_add_one_eq_two] using
    (hf.continuousWithinAt (s := Ioi 0)).tendsto

variable (hr : r ∈ Ico (-1:ℝ) 1)
include hr

private theorem opposite_left : Tendsto (scaleFlux r 1) (𝓝[>] 0) (𝓝 0) := by
  have hl := left_limit (a := r) (b := 1) (by linarith [hr.2])
  have hs : Tendsto (fun u ↦ scaleFlux r 1 u ^ 2) (𝓝[>] 0) (𝓝 0) := by
    apply squeeze_zero' (Eventually.of_forall fun u ↦ sq_nonneg _)
      (g := fun u ↦ -32 * displacement r 1 u) _ (by simpa using hl.const_mul (-32))
    filter_upwards [Ioo_mem_nhdsGT (zero_lt_one : (0 : ℝ) < 1)] with u hu
    have hx := hu.1
    have hy := sub_pos.mpr hu.2
    let D := u ^ (r - 1) + (1 - u) ^ ((1:ℝ) - 1)
    have hd : 0 < D := by unfold D; positivity
    have hq : quantile r 1 u ^ 2 ≤ 32 * D := by
      unfold quantile D
      nlinarith [tail_square (a := r) ⟨hr.1, by linarith [hr.2]⟩ hu,
        tail_square (a := 1) (by constructor <;> norm_num) ⟨hy, sub_lt_self _ hx⟩,
        sq_nonneg (tail 1 (1 - u) + tail r u)]
    change (quantile r 1 u * -D⁻¹) ^ 2 ≤ -32 * -D⁻¹
    field_simp
    linarith
  apply tendsto_zero_iff_norm_tendsto_zero.mpr
  simpa [Real.sqrt_sq_eq_abs, Real.norm_eq_abs] using hs.sqrt

theorem contact_flux_right : Tendsto (scaleFlux 1 r) (𝓝[<] 1) (𝓝 0) := by
  have hf : Tendsto (fun x : ℝ ↦ 1 - x) (𝓝[<] 1) (𝓝[>] 0) := by
    rw [tendsto_nhdsWithin_iff]; constructor
    · simpa using ((show Continuous (fun x : ℝ ↦ 1 - x) by fun_prop).continuousAt
        (x := 1)).continuousWithinAt (s := Iio 1) |>.tendsto
    · filter_upwards [self_mem_nhdsWithin] with x hx using sub_pos.mpr hx
  have h := ((opposite_left hr).comp hf).neg
  rw [neg_zero] at h
  refine h.congr' (Eventually.of_forall fun u ↦ ?_)
  simp only [Function.comp_apply, scaleFlux, quantile, displacement, sub_sub_cancel]
  rw [add_comm ((1 - u) ^ (r - 1))]
  ring

theorem scale_mean : ∫ u, scaleScore 1 r u ∂unitLaw = -(1/2) := by
  have hi : IntervalIntegrable (scaleScore 1 r) volume 0 1 := by
    rw [intervalIntegrable_iff_integrableOn_Ioo_of_le zero_le_one]
    exact scale_integrable hr
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto zero_lt_one
    (fun _ hu ↦ scaleFlux_deriv hu) hi (contact_flux_left r) (contact_flux_right hr)
  rwa [intervalIntegral.integral_of_le zero_le_one, integral_Ioc_eq_integral_Ioo, zero_sub] at h

end Asymptotics.FKMLContact
