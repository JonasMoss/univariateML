module

public import Asymptotics.Families.GenBetaFixedSlope
public import Asymptotics.Families.GenBetaSuperunitShape
import all Asymptotics.Families.GenBetaFixedSlope
import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false

/-! # Finite generalized beta trials approaching a shifted exponential

On the observed side of the shift the log slopes converge to a constant.
The nonconstant component more than halves in magnitude when the argument
doubles. Comparing two slopes therefore recovers the product rate. Bounded
power would then bound the upper shape and force positive mass below the
shift, so the power must diverge.

## Deviations

The shift is strictly positive. Trial parameters are finite and positive,
without any boundedness assumption. Log convergence above the shift and
vanishing mass below it are separate hypotheses.
-/

public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaSoft
noncomputable section

open GenBetaPowerLocal (V positiveDomain)
open GenBetaMoving (logKernel kernel_deriv)
open GenBetaFixed (slopeValue)
open GenBetaSuperunitShape (physicalLog physicalLog_eq physical_integrable)

variable {c r y z : ℝ} {v : ℕ → V} {p : V}

private def remainder (p : V) (y : ℝ) :=
  (p 2 - 1) * p 0 / (exp (p 0 * y) - 1)

private theorem rem_abs (hp : p ∈ positiveDomain) (hy : 0 < y) :
    |remainder p y| = |p 2 - 1| * p 0 / (exp (p 0 * y) - 1) := by
  have h : 0 < exp (p 0 * y) - 1 := sub_pos.mpr (one_lt_exp_iff.mpr (mul_pos hp.1 hy))
  rw [remainder, abs_div, abs_mul, abs_of_pos hp.1, abs_of_pos h]

private theorem slope_compare (hp : p ∈ positiveDomain) (hy : 0 < y) (hz : y + y ≤ z) :
    |remainder p y| ≤ 2 * |slopeValue p y - slopeValue p z| := by
  have h1 : 0 < exp (p 0 * y) - 1 := sub_pos.mpr (one_lt_exp_iff.mpr (mul_pos hp.1 hy))
  have h2 : 2 * (exp (p 0 * y) - 1) ≤ exp (p 0 * z) - 1 := by
    have he := exp_le_exp.mpr (mul_le_mul_of_nonneg_left hz hp.1.le)
    rw [mul_add, exp_add] at he
    nlinarith only [he, sq_nonneg (exp (p 0 * y) - 1)]
  have h3 : 2 * |remainder p z| ≤ |remainder p y| := by
    rw [rem_abs hp ((add_pos hy hy).trans_le hz), rem_abs hp hy, ← mul_div_assoc,
      div_le_div_iff₀ ((mul_pos zero_lt_two h1).trans_le h2) h1]
    have hv := mul_le_mul_of_nonneg_left h2 (mul_nonneg (abs_nonneg (p 2 - 1)) hp.1.le)
    linarith only [hv]
  have he : slopeValue p y - slopeValue p z = remainder p y - remainder p z := by
    rw [slopeValue, slopeValue, add_sub_add_left_eq_sub]
    rfl
  rw [he]
  linarith only [h3, abs_sub_abs_le_abs_sub (remainder p y) (remainder p z)]

private theorem physical_deriv (hp : p ∈ positiveDomain) (hy : 0 < y) :
    HasDerivAt (physicalLog p) (slopeValue p y) y := by
  apply (kernel_deriv hp hy).congr_of_eventuallyEq
  filter_upwards [lt_mem_nhds hy] with x hx
  exact physicalLog_eq p hx

private theorem slope_limit (hc : 0 < c) (hv : ∀ n, v n ∈ positiveDomain)
    (h : ∀ᵐ x : ℝ ∂volume, 0 < x → Tendsto (fun n ↦ physicalLog (v n) (c + x)) atTop
      (𝓝 (log r - r * x))) :
    ∀ᵐ x : ℝ ∂volume, 0 < x → Tendsto (fun n ↦ slopeValue (v n) (c + x)) atTop (𝓝 (-r)) := by
  refine GenBetaFixed.monotone_derivative_ae
    (f := fun n x ↦ physicalLog (v n) (c + x)) (g := fun x ↦ log r - r * x)
    (d := fun n x ↦ slopeValue (v n) (c + x)) (r := fun _ ↦ -r) ?_ ?_ ?_ h
  · intro n x hx
    simpa only [mul_one] using! (physical_deriv (hv n) (add_pos hc hx)).comp x
      ((hasDerivAt_id' x).const_add c)
  · intro x _
    simpa using ((hasDerivAt_id' x).const_mul r).const_sub (log r)
  intro n
  rcases GenBetaFixed.monotone_slope (hv n) with hm | hm
  · exact Or.inl fun _ hx _ hy hxy ↦ hm (add_pos hc hx) (add_pos hc hy) (by gcongr)
  · exact Or.inr fun _ hx _ hy hxy ↦ hm (add_pos hc hx) (add_pos hc hy) (by gcongr)

private theorem shape_control {M : ℝ} (hp : p ∈ positiveDomain) (hy : 0 < y)
    (ha : p 0 ≤ M) (hs : |remainder p y| ≤ 1) :
    |p 2 - 1| ≤ y * exp (M * y) := by
  rw [rem_abs hp hy, div_le_iff₀ (sub_pos.mpr (one_lt_exp_iff.mpr (mul_pos hp.1 hy)))] at hs
  have he : exp (p 0 * y) - 1 ≤ p 0 * y * exp (p 0 * y) := by
    have h' := mul_le_mul_of_nonneg_right (add_one_le_exp (-(p 0 * y))) (exp_pos (p 0 * y)).le
    rw [← exp_add, neg_add_cancel, exp_zero] at h'
    linarith only [h']
  have hf := mul_le_mul_of_nonneg_left (exp_le_exp.mpr
    (mul_le_mul_of_nonneg_right ha hy.le)) (mul_pos hp.1 hy).le
  apply le_of_mul_le_mul_right _ hp.1
  linarith only [hs, he, hf]

private theorem slope_bound {K x : ℝ} (hc : 0 < c) (hp : p ∈ positiveDomain)
    (hq : |p 2 - 1| ≤ K) (hx : c / 2 < x) :
    slopeValue p x ≤ K / (c / 2) := by
  have hx' := (half_pos hc).trans hx
  have hb : slopeValue p x ≤ |remainder p x| := by
    change -(p 0 * p 1) + remainder p x ≤ _
    linarith only [mul_pos hp.1 hp.2.1, le_abs_self (remainder p x)]
  refine hb.trans ?_
  rw [rem_abs hp hx', div_le_div_iff₀ (sub_pos.mpr (one_lt_exp_iff.mpr (mul_pos hp.1 hx')))
    (half_pos hc), mul_assoc]
  exact mul_le_mul hq (by linarith only [mul_lt_mul_of_pos_left hx hp.1, add_one_le_exp (p 0 * x)])
    (mul_pos hp.1 (half_pos hc)).le ((abs_nonneg _).trans hq)

private theorem mass_floor {K L : ℝ} (hc : 0 < c) (hy : c < y) (hp : p ∈ positiveDomain)
    (hq : |p 2 - 1| ≤ K) (hl : L ≤ physicalLog p y) :
    (c - c / 2) * exp (L - K / (c / 2) * y) ≤ ∫ x in Ioc 0 c, exp (physicalLog p x) := by
  have hi : IntegrableOn (fun x ↦ exp (physicalLog p x)) (Ioc 0 c) volume :=
    (physical_integrable hp).1.mono_set (fun _ hx ↦ hx.1)
  have hi' : Ioc (c / 2) c ⊆ Ioc 0 c := fun _ hx ↦ ⟨(half_pos hc).trans hx.1, hx.2⟩
  refine le_trans ?_ (setIntegral_mono_set hi (ae_of_all _ fun _ ↦ (exp_pos _).le)
    (ae_of_all _ fun _ hx ↦ hi' hx))
  have he : (c - c / 2) * exp (L - K / (c / 2) * y) =
      ∫ _x in Ioc (c / 2) c, exp (L - K / (c / 2) * y) := by
    rw [setIntegral_const, Real.volume_real_Ioc, max_eq_left
      (sub_nonneg.mpr (half_lt_self hc).le), smul_eq_mul]
  rw [he]
  refine setIntegral_mono_on (integrableOn_const (by simp)) (hi.mono_set hi') measurableSet_Ioc ?_
  intro x hx
  have hx' := (half_pos hc).trans hx.1
  have hxy := hx.2.trans_lt hy
  obtain ⟨u, hu, hu'⟩ := exists_hasDerivAt_eq_slope (physicalLog p) (slopeValue p) hxy
    ((GenBetaSuperunitShape.physicalLog_continuousOn p).mono fun _ hw ↦ hx'.trans_le hw.1)
    (fun _ hw ↦ physical_deriv hp (hx'.trans hw.1))
  have hd := slope_bound hc hp hq (hx.1.trans hu.1)
  rw [hu', div_le_iff₀ (sub_pos.mpr hxy)] at hd
  apply exp_le_exp.mpr
  linarith only [hl, hd, mul_nonneg (div_nonneg ((abs_nonneg _).trans hq) (half_pos hc).le) hx'.le]

/-- Log convergence above a positive shift and vanishing candidate mass
below the shift force divergence of the power and recovery of the rate. -/
theorem recover_ae (hc : 0 < c) (hr : 0 < r) {v : ℕ → V}
    (hv : ∀ n, v n ∈ positiveDomain)
    (h : ∀ᵐ x : ℝ ∂volume, 0 < x → Tendsto (fun n ↦ physicalLog (v n) (c + x)) atTop
      (𝓝 (log r - r * x)))
    (hm : Tendsto (fun n ↦ ∫ x in Ioc 0 c, exp (physicalLog (v n) x)) atTop (𝓝 0)) :
    Tendsto (fun n ↦ v n 0) atTop atTop ∧ Tendsto (fun n ↦ v n 0 * v n 1) atTop (𝓝 r) := by
  have hd := slope_limit hc hv h
  obtain ⟨x, hx, hl, hdx⟩ := Measure.exists_mem_of_measure_ne_zero_of_ae
    (isOpen_Ioo.measure_pos volume (nonempty_Ioo.mpr hr)).ne' (ae_restrict_of_ae (h.and hd))
  let y := c + x
  have hy : 0 < y := add_pos hc hx.1
  obtain ⟨z, hz, hdz⟩ := Measure.exists_mem_of_measure_ne_zero_of_ae
    (isOpen_Ioi.measure_pos volume (show (Ioi (y + y)).Nonempty from nonempty_Ioi)).ne'
    (ae_restrict_of_ae hd)
  have hs := hdx hx.1
  have hz' : y + y ≤ c + z := (show y + y < z from hz).le.trans (by linarith)
  have hdif := hs.sub (hdz ((add_pos hy hy).trans hz))
  rw [sub_self] at hdif
  have hrem : Tendsto (fun n ↦ remainder (v n) y) atTop (𝓝 0) := by
    rw [tendsto_zero_iff_abs_tendsto_zero]
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds ?_
      (fun _ ↦ abs_nonneg _) (fun n ↦ slope_compare (hv n) hy hz')
    simpa using hdif.abs.const_mul 2
  constructor
  · refine tendsto_atTop.mpr fun M ↦ ?_
    let K := y * exp (M * y)
    let L := log r - r * x - 1
    have hpos : 0 < (c - c / 2) * exp (L - K / (c / 2) * y) :=
      mul_pos (sub_pos.mpr (half_lt_self hc)) (exp_pos _)
    filter_upwards [hm.eventually (gt_mem_nhds hpos),
      (hl hx.1).eventually (lt_mem_nhds (sub_one_lt (log r - r * x))),
      hrem.abs.eventually (gt_mem_nhds (show |(0 : ℝ)| < 1 by norm_num))] with n hn hl' hs'
    refine le_of_not_gt fun hn' ↦ ?_
    have hq : |v n 2 - 1| ≤ K := shape_control (hv n) hy hn'.le hs'.le
    exact (not_le.mpr hn) (mass_floor hc (show c < y by unfold y; linarith [hx.1])
      (hv n) hq (show L ≤ physicalLog (v n) y from hl'.le))
  have ht := hrem.sub hs
  rw [sub_neg_eq_add, zero_add] at ht
  apply ht.congr'
  filter_upwards with n
  change remainder (v n) y - (-(v n 0 * v n 1) + remainder (v n) y) = v n 0 * v n 1
  ring

end
end Asymptotics.GenBetaSoft
end
