module

public import Asymptotics.Families.FKMLTransitionCorrection
import all Asymptotics.Families.FKMLTransitionCriticalControl
import all Asymptotics.Families.FKMLJointGainSample
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Sample likelihood comparison on each side of the transition, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLCritical Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t r e : ℝ}

theorem critical_small (ht : t ∈ Ioo c 1) (he : 0 < e) :
    ∀ᶠ i in highProbability P,
      |∑ j ∈ Finset.range i.1, smoothTerm c t (s.obs j i.2)| ≤ e*criticalRate i.1 := by
  apply highProbability_of_bounded (critical_noise s ht)
  intro R hR
  filter_upwards [highProbability_atTop P (factor_limit.eventually (eventually_ge_atTop (R/e))),
    highProbability_atTop P (eventually_gt_atTop 0)] with i hi hn hb
  have hp : 0 < (i.1:ℝ)^c := by positivity
  rw [scaledSum,norm_eq_abs,abs_div,abs_of_pos hp,div_le_iff₀ hp] at hb
  rw [factor,rate,div_le_div_iff₀ he hp] at hi
  exact hb.trans (by rwa [mul_comm e])

theorem fractional_small (ht : t ∈ Ioo c 1) (he : 0 < e) :
    ∀ᶠ i in highProbability P,
      |∑ j ∈ Finset.range i.1, smoothTerm t c (s.obs j i.2)| ≤ e*(i.1:ℝ)^t := by
  have hs : Moment t (smoothTerm t c) := by
    apply smoothTerm_moment_wide ht FKMLDouble.half_closed
    simpa only [smoothTerm,basePole,poleTerm,add_zero] using
      remainder_moment_wide ht FKMLDouble.half_closed (∫ x, x⁻¹ ∂gapLaw t c)
  have h := (hs.small s).abs
  rw [abs_zero] at h
  filter_upwards [h.eventually (ge_mem_nhds he),highProbability_atTop P (eventually_gt_atTop 0)]
    with i hi hn
  have hp : 0 < (i.1:ℝ)^t := by positivity
  rwa [scaledSum,abs_div,abs_of_pos hp,div_le_iff₀ hp] at hi

theorem side_estimate (ht : t ∈ Range) (hr : r ∈ Range) (he : 0 < e) (he' : e ≤ 1) :
    ∃ K > (0:ℝ), ∀ᶠ i in highProbability P, ∀ h k : ℝ,
      |h|+|k| ≤ e/16 →
      (∀ j < i.1, 0 < gap t r (s.obs j i.2)+h) →
      (∀ j < i.1, 0 < gap r t (1-s.obs j i.2)+k) →
      |Gain.sideError s t r i.1 i.2 h k| ≤
        |h| * |∑ j ∈ Finset.range i.1, smoothTerm t r (s.obs j i.2)| +
        e*(h*(∑ j ∈ Finset.range i.1, basePole t r (s.obs j i.2)) -
          ∑ j ∈ Finset.range i.1, centeredGain t r (s.obs j i.2) h) +
        (|h|+|k|)^2*(K*i.1) := by
  obtain ⟨W,hm,hi,_,hW⟩ := correction_bound ht hr he he'
  let K := |∫ p, W p ∂unitLaw|+1
  refine ⟨K,by unfold K; positivity,?_⟩
  have hp : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 := by
    apply highProbability_of_ae
    filter_upwards with n using FKMLRegular.sample_interior s
  filter_upwards [hp,s.empiricalMean_highProbability hm hi one_pos,
    highProbability_atTop P (eventually_gt_atTop 0)] with i hp' hw hn h k hs hh hk
  let p := fun j ↦ s.obs j i.2
  have hsum : ∑ j ∈ Finset.range i.1, W (p j) ≤ K*i.1 := by
    have h := (abs_lt.mp hw).2
    change (i.1:ℝ)⁻¹ * (∑ j ∈ Finset.range i.1, W (p j)) - _ < 1 at h
    rw [mul_comm K,← inv_mul_le_iff₀ (Nat.cast_pos.mpr hn : (0:ℝ) < i.1)]
    unfold K
    linarith only [h,le_abs_self (∫ x, W x ∂unitLaw)]
  have hu := (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum
    (s := Finset.range i.1) (fun j hj ↦ hW (p j) (hp' j) h k (hh j (Finset.mem_range.mp hj))
      (hk j (Finset.mem_range.mp hj)) hs))
  simp only [Gain.correction,penalty,Finset.sum_sub_distrib,Finset.sum_add_distrib,
    ← Finset.mul_sum] at hu
  let u := h*(∑ j ∈ Finset.range i.1, smoothTerm t r (p j))
  have hx : |Gain.sideError s t r i.1 i.2 h k| ≤ |Gain.sideError s t r i.1 i.2 h k-u|+|u| := by
    simpa using abs_add_le (Gain.sideError s t r i.1 i.2 h k-u) u
  apply hx.trans
  unfold u Gain.sideError
  simp only [Finset.sum_sub_distrib,abs_mul]
  dsimp only [p] at *
  linarith only [hu,mul_le_mul_of_nonneg_left hsum (sq_nonneg (|h|+|k|))]

end Asymptotics.FKMLTransition
