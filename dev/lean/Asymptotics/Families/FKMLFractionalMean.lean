module

public import Asymptotics.Families.FKMLFractionalDerivative
public import Asymptotics.Families.FKMLFractionalPair
import all Asymptotics.Families.FKMLWindows
import Mathlib.Analysis.SpecialFunctions.Integrability.Basic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Centering the full FKML endpoint score

Integrate in quantile coordinates. The primitive is the remaining inward
distance divided by the quantile derivative. Both boundary terms vanish
when the two shapes lie strictly between zero and one.

## Deviations
This identity holds at the true parameters. It makes no claim about the
expectation of a score evaluated at a random fit.
-/

@[expose] public section
noncomputable section

open MeasureTheory Filter Topology Real Set
namespace Asymptotics.FKMLFractional

variable {t r p : ℝ}

private theorem term_bound {D : ℝ} (ht : t ∈ Ioo (0 : ℝ) 1) (hp : 0 < p)
    (h : p ^ (t - 1) ≤ D) : (1-t)*p ^ (t-2) ≤ D^2 * p ^ (-t) := by
  calc
    _ ≤ p ^ (t-2) := mul_le_of_le_one_left (by positivity) (by linarith [ht.1])
    _ = (p ^ (t-1))^2 * p ^ (-t) := by
      rw [← Real.rpow_two, ← Real.rpow_mul hp.le, ← Real.rpow_add hp]
      ring_nf
    _ ≤ _ := mul_le_mul_of_nonneg_right (pow_le_pow_left₀ (by positivity) h _) (by positivity)

private theorem score_bound (ht : t ∈ Ioo (0 : ℝ) 1) (hr : r ∈ Ioo (0 : ℝ) 1)
    (hp : p ∈ Ioo (0 : ℝ) 1) :
    |endpointScore t r p| ≤ ((1+t/r)/t) * (p ^ (-t) + (1-p) ^ (-r)) + 1 := by
  have hp0 := hp.1
  have hv := sub_pos.mpr hp.2
  have ht0 := ht.1
  have hr0 := hr.1
  have h1 := sub_pos.mpr ht.2
  have h2 := sub_pos.mpr hr.2
  let D := p ^ (t-1) + (1-p) ^ (r-1)
  have hD : 0 < D := by unfold D; positivity
  have ha := term_bound (D := D) ht hp0 (le_add_of_nonneg_right (by positivity))
  have hb := term_bound (D := D) hr hv (le_add_of_nonneg_left (by positivity))
  have hs : |FKMLFractionalDensity.score t r p| ≤ (p ^ (-t) + (1-p) ^ (-r))/t := by
    unfold FKMLFractionalDensity.score
    rw [abs_div, abs_of_pos (show 0 < t*D^2 by positivity), div_le_div_iff₀
      (by positivity) ht0]
    have hab := abs_sub_le ((1-t)*p ^ (t-2)) 0 ((1-r)*(1-p) ^ (r-2))
    rw [sub_zero, zero_sub, abs_neg, abs_of_pos (by positivity : 0 < (1-t)*p ^ (t-2)),
      abs_of_pos (by positivity : 0 < (1-r)*(1-p) ^ (r-2))] at hab
    calc
      _ ≤ (D^2 * p ^ (-t) + D^2 * (1-p) ^ (-r)) * t :=
        mul_le_mul_of_nonneg_right (hab.trans (add_le_add ha hb)) ht0.le
      _ = _ := by ring
  have hg : 0 ≤ gap t r p :=
    (Real.rpow_nonneg hp0.le _).trans (power_le_gap ht0
      ⟨by linarith,hr.2.le⟩ ⟨hp0.le,hp.2⟩)
  have hgu : 0 ≤ 1+t/r-gap t r p := by
    simp only [gap, FKMLWindows.opposite, ite_eq_right hr0.ne']
    have h := Real.rpow_le_one hp0.le hp.2.le ht0.le
    field_simp
    nlinarith [Real.rpow_pos_of_pos hv r]
  unfold endpointScore
  refine (abs_sub _ _).trans ?_
  rw [abs_one, abs_mul, abs_of_nonneg hgu]
  apply add_le_add_left
  convert mul_le_mul (sub_le_self (1+t/r) hg) hs (abs_nonneg _) (by positivity) using 1
  ring

theorem endpointScore_integrable (ht : t ∈ Ioo (0 : ℝ) 1) (hr : r ∈ Ioo (0 : ℝ) 1) :
    Integrable (endpointScore t r) unitLaw := by
  have hi (a : ℝ) (ha : a < 1) : Integrable (fun x : ℝ ↦ x ^ (-a)) unitLaw :=
    (intervalIntegral.integrableOn_Ioo_rpow_iff zero_lt_one).mpr (by linarith)
  have hm := (volume.measurePreserving_sub_left (1 : ℝ)).restrict_preimage
    (measurableSet_Ioo (a := (0 : ℝ)) (b := 1))
  have he : (fun x : ℝ ↦ 1 - x) ⁻¹' Ioo (0 : ℝ) 1 = Ioo 0 1 := by
    ext x
    change (0 < 1 - x ∧ 1 - x < 1) ↔ (0 < x ∧ x < 1)
    constructor <;> intro h <;> constructor <;> linarith [h.1,h.2]
  rw [he] at hm
  have hr' := (hm.integrable_comp (hi r hr.2).aestronglyMeasurable).mpr (hi r hr.2)
  refine ((((hi t ht.2).add hr').const_mul ((1+t/r)/t)).add
    (integrable_const (1 : ℝ))).mono' ?_ ?_
  · have hg := measurable_gap t r
    unfold endpointScore FKMLFractionalDensity.score
    fun_prop
  · filter_upwards [ae_restrict_mem measurableSet_Ioo] with x hx
    simpa only [Real.norm_eq_abs, Pi.add_apply, Function.comp_apply] using score_bound ht hr hx

private def primitive (t r p : ℝ) :=
  (1+t/r-gap t r p) * exp (FKMLFractionalDensity.logDensity t r p) / t

private theorem primitive_deriv (ht : 0 < t) (r : ℝ) (hp : p ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (primitive t r) (endpointScore t r p) p := by
  have hp0 := hp.1
  have hv := sub_pos.mpr hp.2
  have hd := (FKMLFractionalDensity.score_derivative (r := r) ht hp).2.2
  convert (((gap_deriv (r := r) ht hp).const_sub (1+t/r)).mul hd.exp).div_const t using 1
  · rfl
  unfold endpointScore FKMLFractionalDensity.logDensity jac
  rw [exp_neg, exp_log (by positivity)]
  field_simp
  ring

private theorem primitive_limit (ht : t ∈ Ioo (0 : ℝ) 1) (hr : r ∈ Ioo (0 : ℝ) 1)
    (a : ℝ) {F : Filter ℝ} (hF : F ≤ 𝓝 a) (hf : Ioo (0 : ℝ) 1 ∈ F)
    (ha : a = 0 ∨ a = 1) :
    Tendsto (primitive t r) F (𝓝 0) := by
  have ht0 := ht.1
  have hr0 := hr.1
  have ht1 := sub_pos.mpr ht.2
  have hr1 := sub_pos.mpr hr.2
  let f := fun x : ℝ ↦ x ^ (1-t)
  let g := fun x : ℝ ↦ (1-x) ^ (1-r)
  have h1 : ContinuousAt f a := Real.continuousAt_rpow_const _ _ (.inr ht1.le)
  have h2 : ContinuousAt g a :=
    (continuousAt_const.sub continuousAt_id).rpow_const (.inr hr1.le)
  have h3 : ContinuousAt (gap t r) a := by
    unfold gap FKMLWindows.opposite
    simp only [ite_eq_right hr0.ne']
    exact (Real.continuousAt_rpow_const a t (.inr ht0.le)).add
      (continuousAt_const.mul ((continuousAt_const.sub
        ((continuousAt_const.sub continuousAt_id).rpow_const (.inr hr0.le))).div_const _))
  have hx : f a + g a ≠ 0 := by
    rcases ha with rfl | rfl <;> simp [f,g, Real.zero_rpow ht1.ne', Real.zero_rpow hr1.ne']
  have hc := (((continuousAt_const (y := 1+t/r)).sub h3).mul
    ((h1.mul h2).div (h1.add h2) hx)).div_const t
  have he : (1+t/r-gap t r a) * (f a * g a / (f a + g a)) / t = 0 := by
    rcases ha with rfl | rfl <;> simp [f,g, Real.zero_rpow ht1.ne', Real.zero_rpow hr1.ne']
  rw [← he]
  refine (hc.tendsto.mono_left hF).congr' ?_
  filter_upwards [hf] with x hx
  have hx0 := hx.1
  have hx1 := sub_pos.mpr hx.2
  simp only [primitive, FKMLFractionalDensity.logDensity, f, g, Pi.mul_apply, Pi.add_apply,
    Pi.div_apply, Pi.sub_apply, exp_neg,
    show t-1 = -(1-t) by ring, show r-1 = -(1-r) by ring,
    Real.rpow_neg hx0.le, Real.rpow_neg hx1.le]
  rw [exp_log (by positivity)]
  field_simp
  ring

theorem endpointScore_mean_zero (ht : t ∈ Ioo (0 : ℝ) 1) (hr : r ∈ Ioo (0 : ℝ) 1) :
    ∫ p, endpointScore t r p ∂unitLaw = 0 := by
  have hi : IntervalIntegrable (endpointScore t r) volume 0 1 :=
    (intervalIntegrable_iff_integrableOn_Ioo_of_le zero_le_one).mpr
      (endpointScore_integrable ht hr)
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto zero_lt_one
    (fun _ hp ↦ primitive_deriv ht.1 r hp) hi
    (primitive_limit ht hr 0 nhdsWithin_le_nhds (Ioo_mem_nhdsGT zero_lt_one) (.inl rfl))
    (primitive_limit ht hr 1 nhdsWithin_le_nhds (Ioo_mem_nhdsLT zero_lt_one) (.inr rfl))
  rw [intervalIntegral.integral_of_le zero_le_one, sub_zero, integral_Ioc_eq_integral_Ioo] at h
  exact h

end Asymptotics.FKMLFractional
