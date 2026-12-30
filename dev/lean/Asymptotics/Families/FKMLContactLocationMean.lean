module

public import Asymptotics.Families.FKMLRegularTail
public import Asymptotics.Families.FKMLRegularLocation
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Mean location score along short translations of a single FKML contact

The power bound at the opposite endpoint only needs a first moment.
It controls arbitrary intermediate probabilities between each original
probability and the probability after shifting to the sample minimum.

## Deviations
Canonical contact at the left. The opposite shape is fixed strictly
below one. The conclusion is uniform over translations of order one
over the sample size for each fixed true parameter.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (s : IIDSample P unitLaw) {t R ε : ℝ}

private theorem location_bound (ht : t < 1) :
    ∃ S : ℝ → ℝ, Measurable S ∧ Integrable S unitLaw ∧
      ∀ p ∈ Ioo (0 : ℝ) 1, ∀ u ∈ Ico (0 : ℝ) 1, u ≤ p →
        |locationScore 1 t u| ≤ S p := by
  let a := -max t 0
  have ha : -1 < a := neg_lt_neg (max_lt ht zero_lt_one)
  have h0 : a ≤ 0 := neg_nonpos.mpr (le_max_right _ _)
  have hi : Integrable (fun x : ℝ ↦ x ^ a) unitLaw :=
    (intervalIntegral.integrableOn_Ioo_rpow_iff zero_lt_one).mpr ha
  refine ⟨fun p ↦ (1-t)*(1-p)^a,by fun_prop,
    ((reflection.integrable_comp hi.aestronglyMeasurable).mpr hi).const_mul (1-t),?_⟩
  intro p hp u hu hup
  have hpos := sub_pos.mpr hp.2
  have hpos' := sub_pos.mpr hu.2
  have h₁ : |locationScore 1 t u| ≤ (1-t)*(1-u)^(-t) := by
    rcases hu.1.eq_or_lt with he|hl
    · rw [← he]
      simp only [locationScore,contribution,sub_self,rpow_zero,zero_mul,zero_div,sub_zero,
        one_rpow,mul_one,abs_of_nonneg (by have := sub_pos.mpr ht; positivity :
          0 ≤ (1-t)/(1+1:ℝ)^2)]
      linarith
    rw [locationScore,show contribution 1 t u = 0 by simp [contribution],sub_zero]
    exact contribution_bound ht ⟨hpos',sub_lt_self _ hl⟩
  apply h₁.trans
  apply mul_le_mul_of_nonneg_left _ (sub_nonneg.mpr ht.le)
  exact (rpow_le_rpow_of_exponent_ge hpos' (sub_le_self _ hu.1)
    (neg_le_neg (le_max_left t 0))).trans
    (rpow_le_rpow_of_nonpos hpos (sub_le_sub_left hup 1) h0)

theorem location_mean (ht : t < 1) (hi : Integrable (locationScore 1 t) unitLaw) :
    ∫ u, locationScore 1 t u ∂unitLaw = 1/2 := by
  have hf : Tendsto (fun x : ℝ ↦ 1 - x) (𝓝[<] 1) (𝓝[>] 0) := by
    rw [tendsto_nhdsWithin_iff]
    constructor
    · simpa using ((show Continuous (fun x : ℝ ↦ 1 - x) by fun_prop).continuousAt
        (x := 1)).continuousWithinAt (s := Iio 1) |>.tendsto
    · filter_upwards [self_mem_nhdsWithin] with x hx using sub_pos.mpr hx
  have hr : Tendsto (displacement 1 t) (𝓝[<] 1) (𝓝 0) := by
    unfold displacement
    simpa [Function.comp_def,displacement,add_comm] using (left_limit (b:=1) ht).comp hf
  have hl : ContinuousAt (displacement 1 t) 0 := by
    unfold displacement
    simp only [sub_self,rpow_zero]
    fun_prop (disch := norm_num)
  have hi' : IntervalIntegrable (locationScore 1 t) volume 0 1 := by
    rw [intervalIntegrable_iff_integrableOn_Ioo_of_le zero_le_one]
    exact hi
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto zero_lt_one
    (fun _ hu ↦ displacement_deriv hu) hi' hl.continuousWithinAt.tendsto hr
  rw [intervalIntegral.integral_of_le zero_le_one, integral_Ioc_eq_integral_Ioo] at h
  convert h using 1
  · rfl
  norm_num [displacement]

-- The compact-core comparison and both tail estimates share one sample event.
set_option maxHeartbeats 900000 in
theorem location_mean_window (ht : t < 1) (_hR : 0 < R) (he : 0 < ε) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m ∈ Icc 0 (R/(n:ℝ)), ∀ u : ℕ → ℝ,
      (∀ i < n, s.obs i w ∈ Ioo (0 : ℝ) 1 ∧ u i ∈ Ico (0 : ℝ) 1 ∧
        u i ≤ s.obs i w ∧ s.obs i w - u i ≤ m) →
      |(∑ j ∈ Finset.range n, locationScore 1 t (u j)) - n/2| ≤ n*ε := by
  have he' : 0 < ε/3 := by positivity
  obtain ⟨S,hS,hi,hb⟩ := location_bound ht
  let B := fun p ↦ 2*|S p|
  obtain ⟨d,hd,_,hT⟩ := tail_mean s (B:=B) (by unfold B; fun_prop)
    (hi.abs.const_mul 2) (fun p ↦ by unfold B; positivity) he'
  have hc : ContinuousOn (locationScore 1 t) (core (d/2)) := by
    intro p hp
    have hp₀ : 0 < p := (half_pos hd).trans_le hp.1
    have hp₁ : 0 < 1-p := by linarith [hp.2]
    refine ContinuousAt.continuousWithinAt ?_
    unfold locationScore contribution
    simp only [sub_self,rpow_zero,zero_mul,zero_div,sub_zero]
    fun_prop (disch := first | left; positivity | positivity)
  obtain ⟨δ,hδ,hc'⟩ := Metric.uniformContinuousOn_iff.mp
    (isCompact_Icc.uniformContinuousOn_of_continuous hc) (ε/3) he'
  have hm : Measurable (locationScore 1 t) := by
    unfold locationScore contribution
    fun_prop
  have hi₀ : Integrable (locationScore 1 t) unitLaw := by
    apply hi.mono' hm.aestronglyMeasurable
    unfold unitLaw
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
    exact hb p hp p ⟨hp.1.le,hp.2⟩ le_rfl
  have hl := s.empiricalMean_tendsto_ae hm hi₀
  have hloc := location_mean ht hi₀
  have hsmall := (tendsto_const_nhds (x:=R)).div_atTop
    (tendsto_natCast_atTop_atTop (R:=ℝ))
  filter_upwards [hT,hl] with w hw hlim
  rw [hloc] at hlim
  filter_upwards [hw,Metric.tendsto_nhds.mp hlim (ε/3) he',
    hsmall.eventually_lt_const (lt_min hδ (half_pos hd)),eventually_gt_atTop 0]
    with n hT' hmean hsmall' hn m hm' u hu
  have hn' : 0 < (n:ℝ) := by positivity
  have htail := hT' d le_rfl
  rw [empiricalMean,smul_eq_mul,inv_mul_lt_iff₀ hn'] at htail
  rw [Real.dist_eq,empiricalMean,smul_eq_mul] at hmean
  have hbase := mul_le_mul_of_nonneg_left hmean.le hn'.le
  rw [← abs_of_pos hn',← abs_mul,abs_of_pos hn',mul_sub,mul_inv_cancel_left₀ hn'.ne'] at hbase
  let f := locationScore 1 t
  have hlocal (i : ℕ) (hi : i < n) :
      |f (u i) - f (s.obs i w)| ≤ ε/3 + outside d B (s.obs i w) := by
    obtain ⟨hp,hi,hup,hpm⟩ := hu i hi
    obtain ⟨hδ',hd'⟩ := lt_min_iff.mp (hpm.trans_lt (hm'.2.trans_lt hsmall'))
    by_cases hpi : s.obs i w ∈ core d
    · rw [outside,indicator_of_notMem (notMem_compl_iff.mpr hpi),add_zero]
      have hu' : u i ∈ core (d/2) := ⟨by linarith [hpi.1],by linarith [hpi.2]⟩
      have hp' : s.obs i w ∈ core (d/2) := ⟨by linarith [hpi.1],by linarith [hpi.2]⟩
      simpa [Real.dist_eq,f] using (hc' _ hu' _ hp' (by
        rw [Real.dist_eq,abs_sub_comm,abs_of_nonneg (sub_nonneg.mpr hup)]
        exact hδ')).le
    rw [outside,indicator_of_mem (mem_compl hpi)]
    have h₁ := (hb _ hp _ hi hup)
    have h₂ := (hb _ hp _ ⟨hp.1.le,hp.2⟩ le_rfl)
    apply (abs_sub _ _).trans
    unfold f B
    linarith only [le_abs_self (S (s.obs i w)),h₁,h₂,he]
  have hsum := (Finset.abs_sum_le_sum_abs _ (Finset.range n)).trans
    (Finset.sum_le_sum (fun i hi ↦ hlocal i (Finset.mem_range.mp hi)))
  rw [Finset.sum_sub_distrib,Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,
    nsmul_eq_mul] at hsum
  unfold f at hsum
  rw [abs_le] at hsum hbase ⊢
  constructor <;> linarith

end Asymptotics.FKMLContact
