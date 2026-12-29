module

public import Asymptotics.Families.FKMLTransitionLower
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Absorption of quadratic endpoint errors on the transition line, issue #142 -/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.FKMLGlobal Asymptotics.Endpoint
open Asymptotics.FKMLDouble (loss loss_lower half_closed)
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t r M : ℝ}

private theorem band (hM : 0 < M) :
    ∃ a > (0:ℝ), ∀ᶠ i in highProbability P, M*i.1 ≤ ∑ j ∈ Finset.range i.1,
      (Ioo a c).indicator (fun p : ℝ ↦ p⁻¹) (s.obs j i.2) := by
  obtain ⟨a,ha,H⟩ := FKMLMixed.inverse_band s hM
  refine ⟨a,ha,highProbability_of_ae_imp (eventually_true _) ?_ ?_⟩
  · intro n
    dsimp only
    apply nullMeasurableSet_le aemeasurable_const
    apply Finset.aemeasurable_fun_sum
    intro j _
    exact ((show Measurable (fun p : ℝ ↦ p⁻¹) by fun_prop).indicator measurableSet_Ioo).comp_aemeasurable
      (s.law j).aemeasurable
  filter_upwards [H] with w hw
  filter_upwards [hw] with n hn _ using hn

private theorem side_quadratic (ht : t ∈ Range) (hr : r ∈ Range) (hM : 0 < M) :
    ∃ δ > (0:ℝ), ∀ᶠ i in highProbability P, ∀ h : ℝ, |h| ≤ δ →
      (∀ j < i.1, 0 < gap t r (s.obs j i.2)+h) →
      M*i.1*h^2 ≤ ∑ j ∈ Finset.range i.1, loss (gap t r (s.obs j i.2)) h := by
  obtain ⟨a,ha,H⟩ := band s (show 0 < 100*M by positivity)
  refine ⟨√a,by positivity,?_⟩
  filter_upwards [H,FKMLDouble.sample_inside s] with i hn hp h hh hf
  apply le_of_mul_le_mul_left _ (by norm_num : (0:ℝ) < 100)
  rw [show 100*(M*i.1*h^2) = h^2*(100*M*i.1) by ring]
  apply (mul_le_mul_of_nonneg_left hn (sq_nonneg _)).trans
  rw [Finset.mul_sum,Finset.mul_sum]
  refine Finset.sum_le_sum fun j hj ↦ ?_
  let p := s.obs j i.2
  have hg : 0 < gap t r p := (gap_inside (pos ht) (pos hr) (hp j)).1
  have hl := loss_lower hg (hf j (Finset.mem_range.mp hj))
  have hb : 0 ≤ loss (gap t r p) h := nonneg_of_mul_nonneg_right ((sq_nonneg _).trans hl) (by norm_num)
  rw [indicator]
  split
  · rename_i hu
    have hp0 : 0 < p := (hp j).1
    have hx : gap t r p ≤ 4*√p := by
      rw [sqrt_eq_rpow]
      exact (gap_power_sandwich (wide ht) (wide hr) (hp j)).2.trans
        (mul_le_mul_of_nonneg_left (rpow_le_rpow_of_exponent_ge hp0 (hp j).2.le ht.1) (by norm_num))
    have hs : gap t r p + |h| ≤ 5*√p := by linarith [hh.trans (sqrt_le_sqrt hu.1.le)]
    have hd := pow_le_pow_left₀ (by positivity) hs 2
    rw [mul_pow,sq_sqrt hp0.le] at hd
    change h^2*p⁻¹ ≤ 100*loss (gap t r p) h
    rw [← div_eq_mul_inv,div_le_iff₀ hp0]
    rw [div_pow,div_le_iff₀ (by positivity)] at hl
    linarith only [hl,mul_le_mul_of_nonneg_left hd hb]
  rw [mul_zero]
  exact mul_nonneg (by norm_num) hb

theorem quadratic (ht : t ∈ Range) (hM : 0 < M) :
    ∃ δ > (0:ℝ), ∀ᶠ i in highProbability P, ∀ z : Chart, distanceSum z ≤ δ →
      (∀ j < i.1, 0 < (leftGaps s c t).obs j i.2 + z.1.1) →
      (∀ j < i.1, 0 < (rightGaps s c t).obs j i.2 + z.1.2) →
      M*i.1*(distanceSum z)^2 ≤ pairPenalty s t i.1 i.2 z := by
  obtain ⟨a,ha,hl⟩ := side_quadratic (orientedLeft s) half_closed ht (show 0 < 2*M by positivity)
  obtain ⟨b,hb,hr⟩ := side_quadratic (orientedRight s) ht half_closed (show 0 < 2*M by positivity)
  refine ⟨_,lt_min ha hb,?_⟩
  filter_upwards [hl,hr] with i h1 h2 z hz hx hy
  have h := h1 z.1.1 ((le_add_of_nonneg_right (abs_nonneg _)).trans (le_min_iff.mp hz).1) hx
  have k := h2 z.1.2 ((le_add_of_nonneg_left (abs_nonneg _)).trans (le_min_iff.mp hz).2) hy
  have hd : distanceSum z ^ 2 ≤ 2*(z.1.1^2+z.1.2^2) := by
    unfold distanceSum
    nlinarith only [sq_abs z.1.1,sq_abs z.1.2,sq_nonneg (|z.1.1|-|z.1.2|)]
  exact (mul_le_mul_of_nonneg_left hd (by positivity : 0 ≤ M*i.1)).trans
    ((show M*i.1*(2*(z.1.1^2+z.1.2^2)) = 2*M*i.1*z.1.1^2+2*M*i.1*z.1.2^2 by ring).le.trans
      (add_le_add h k))

end Asymptotics.FKMLTransition
