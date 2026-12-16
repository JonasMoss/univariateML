module

public import Asymptotics.Families.EdgeLoss
public import Mathlib.MeasureTheory.Integral.IntervalIntegral.Basic

set_option linter.style.header false

/-!
# A strict linear lower bound for the integrated edge loss

The exponential tangent inequality gives a slope of one and an intercept
controlled by the density mass used so far. The unused mass beyond a fixed
cutoff permits a strictly larger slope up to that cutoff. Beyond it, the
loss itself is uniformly large.

## Deviations

The density on the positive half line is normalized to unit mass. The
argument neither needs monotonicity nor differentiability of the loss.
-/

public section

open Real Set Filter MeasureTheory

namespace Asymptotics.ThinEdge

theorem integral_gain {L : ℝ → ℝ} (hc : ContinuousOn L (Ici 0)) (ht : Tendsto L atTop atTop)
    (hm : (∫ x in Ioi (0 : ℝ), Real.exp (-L x)) = 1) :
    ∃ b : ℝ, 1 < b ∧ ∀ x : ℝ, 0 ≤ x → b * x - 1 ≤ ∫ t in (0 : ℝ)..x, L t := by
  let f (x : ℝ) := exp (-L x)
  have hi : IntegrableOn f (Ioi 0) := Integrable.of_integral_ne_zero (hm.trans_ne one_ne_zero)
  obtain ⟨T, hT⟩ := eventually_atTop.mp ((eventually_gt_atTop (0 : ℝ)).and
    (ht.eventually (eventually_ge_atTop 2)))
  have hT0 := (hT T le_rfl).1
  have hiT := hi.mono_set (Ioi_subset_Ioi hT0.le)
  have htail : 0 < ∫ t in Ioi T, f t := by
    apply (setIntegral_pos_iff_support_of_nonneg_ae
      (ae_of_all _ fun _ ↦ (exp_pos _).le) hiT).mpr
    have hs : Function.support f = univ := eq_univ_of_forall fun _ ↦ (exp_pos _).ne'
    rw [hs, univ_inter, Real.volume_Ioi]
    exact ENNReal.zero_lt_top
  let a := ∫ t in (0 : ℝ)..T, f t
  have ha : a < 1 := by
    have hsum := (intervalIntegral.integral_interval_add_Ioi hi hiT).trans hm
    exact (lt_add_of_pos_right a htail).trans_eq hsum
  obtain ⟨b, hb, hb'⟩ := exists_between
    (lt_min (show (1 : ℝ) < 2 by norm_num) (lt_add_of_pos_right 1
      (div_pos (sub_pos.mpr ha) hT0)))
  have hb2 := (lt_min_iff.mp hb').1
  have hbT : (b - 1) * T < 1 - a :=
    (lt_div_iff₀ hT0).mp (by linarith only [(lt_min_iff.mp hb').2])
  have hL {x y : ℝ} (hx : 0 ≤ x) (hxy : x ≤ y) : IntervalIntegrable L volume x y :=
    (hc.mono (Icc_subset_Ici_self.trans (Ici_subset_Ici.mpr hx))).intervalIntegrable_of_Icc hxy
  have hf {x : ℝ} (hx : 0 ≤ x) : IntervalIntegrable f volume 0 x :=
    (intervalIntegrable_iff_integrableOn_Ioc_of_le hx).mpr (hi.mono_set Ioc_subset_Ioi_self)
  have hsmall (x : ℝ) (hx : 0 ≤ x) (hxT : x ≤ T) :
      b * x - 1 ≤ ∫ t in (0 : ℝ)..x, L t := by
    have hfx : (∫ t in (0 : ℝ)..x, f t) ≤ a :=
      intervalIntegral.integral_mono_interval le_rfl hx hxT
        (ae_of_all _ fun _ ↦ (exp_pos _).le) (hf hT0.le)
    have hcmp := intervalIntegral.integral_mono_on hx
      (intervalIntegrable_const (c := (1 : ℝ))) ((hL le_rfl hx).add (hf hx))
      (fun t _ ↦ by change 1 ≤ L t + exp (-L t); linarith only [add_one_le_exp (-L t)])
    rw [intervalIntegral.integral_const, intervalIntegral.integral_add (hL le_rfl hx) (hf hx),
      sub_zero, smul_eq_mul, mul_one] at hcmp
    linarith only [hcmp, hfx, hbT, mul_le_mul_of_nonneg_left hxT (sub_nonneg.mpr hb.le)]
  refine ⟨b, hb, fun x hx ↦ ?_⟩
  rcases le_total x T with hxT | hTx
  · exact hsmall x hx hxT
  have hcmp := intervalIntegral.integral_mono_on hTx
    (intervalIntegrable_const (c := b)) (hL hT0.le hTx)
    (fun t ht' ↦ hb2.le.trans (hT t ht'.1).2)
  rw [intervalIntegral.integral_const, smul_eq_mul] at hcmp
  rw [← intervalIntegral.integral_add_adjacent_intervals (hL le_rfl hT0.le) (hL hT0.le hTx)]
  linarith only [hsmall T hT0.le le_rfl, hcmp]

end Asymptotics.ThinEdge

end
