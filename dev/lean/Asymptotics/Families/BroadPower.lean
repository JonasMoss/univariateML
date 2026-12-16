module

public import Asymptotics.Families.BroadBasic

set_option linter.style.header false

/-! # Power losses and their clipped secants

Below exponent one the derivative can diverge at zero. Comparing the
smaller endpoint to the larger by homogeneity bounds the entire secant,
including a translation that crosses the join. For larger exponents the
mean value theorem bounds the derivative on the translated interval.

## Deviations

The envelope assumes a positive observation, a positive exponent and
a displacement of magnitude at most two.
-/

public section

open Set Real

namespace Asymptotics.ThinEdge

theorem power_smooth : SmoothLoss powPhi powGrad where
  cont := continuous_snd.continuousOn.rpow continuous_fst.continuousOn (fun _ h ↦ Or.inr h.1)
  grad := continuous_fst.continuousOn.mul (continuous_snd.continuousOn.rpow
    (continuous_fst.sub continuous_const).continuousOn (fun _ h ↦ Or.inl h.2.ne'))
  deriv := fun _ _ _ hx ↦ Real.hasDerivAt_rpow_const (Or.inl hx.ne')

private theorem small_power_diff {a b u : ℝ} (ha : 0 ≤ a) (hab : a < b)
    (hu' : u ≤ 1) :
    b ^ u - a ^ u ≤ b ^ (u - 1) * (b - a) := by
  have hb := ha.trans_lt hab
  have h := Real.self_le_rpow_of_le_one (div_nonneg ha hb.le) ((div_le_one hb).mpr hab.le) hu'
  rw [Real.div_rpow ha hb.le] at h
  have hh := (div_le_div_iff₀ hb (rpow_pos_of_pos hb u)).mp h
  rw [Real.rpow_sub_one hb.ne']
  field_simp
  linarith

private theorem power_diff {x a b u : ℝ} (hx : 0 < x) (ha : 0 ≤ a) (hab : a < b)
    (hxb : x ≤ b) (hb : b ≤ x + 2) (hu : 0 < u) :
    b ^ u - a ^ u ≤ (1 + u) * (x ^ (u - 1) + (x + 2) ^ u) * (b - a) := by
  rcases le_total u 1 with h | h
  · apply (small_power_diff ha hab h).trans
    apply mul_le_mul_of_nonneg_right _ (sub_nonneg.mpr hab.le)
    apply (Real.rpow_le_rpow_of_nonpos hx hxb (sub_nonpos.mpr h)).trans
    exact (le_add_of_nonneg_right (by positivity)).trans
      (le_mul_of_one_le_left (by positivity) (by linarith))
  · obtain ⟨c, hc, he⟩ := exists_hasDerivAt_eq_slope (powPhi u) (powGrad u) hab
      (continuous_id.rpow_const (fun _ ↦ Or.inr hu.le)).continuousOn
      (fun c hc ↦ power_smooth.deriv u hu c (ha.trans_lt hc.1))
    apply (div_le_iff₀ (sub_pos.mpr hab)).mp
    rw [← show powGrad u c = (b ^ u - a ^ u) / (b - a) from he, powGrad]
    have hpow := (Real.rpow_le_rpow (ha.trans hc.1.le) (hc.2.le.trans hb)
      (sub_nonneg.mpr h)).trans (Real.rpow_le_rpow_of_exponent_le
        (show 1 ≤ x + 2 by linarith) (by linarith : u - 1 ≤ u))
    exact mul_le_mul (by linarith) (hpow.trans (le_add_of_nonneg_left (by positivity)))
      (rpow_nonneg (ha.trans hc.1.le) _) (by positivity)

theorem power_secant {x d u : ℝ} (hx : 0 < x) (hd : |d| ≤ 2) (hu : 0 < u) :
    |secant powPhi powGrad x d u| ≤ (1 + u) * (x ^ (u - 1) + (x + 2) ^ u) := by
  let C := (1 + u) * (x ^ (u - 1) + (x + 2) ^ u)
  have hC : 0 ≤ C := by unfold C; positivity
  rcases lt_trichotomy d 0 with h | rfl | h
  · have hlt : x < x - d := by linarith
    have hxd := hx.trans hlt
    have hb : x - d ≤ x + 2 := by linarith [(abs_le.mp hd).1]
    rw [secant, ite_eq_right h.ne, powPhi, powPhi, max_eq_left hxd.le, abs_div,
      abs_of_neg h, abs_of_nonpos (sub_nonpos.mpr (Real.rpow_le_rpow hx.le hlt.le hu.le)),
      neg_sub, div_le_iff₀ (neg_pos.mpr h)]
    simpa only [sub_sub_cancel_left] using power_diff hx hx.le hlt hlt.le hb hu
  · rw [secant, ite_eq_left rfl, powGrad, abs_of_pos (by positivity)]
    exact mul_le_mul (by linarith) (le_add_of_nonneg_right (by positivity))
      (by positivity) (by positivity)
  · let a := max (x - d) 0
    have ha : 0 ≤ a := le_max_right _ _
    have hlt : a < x := max_lt (by linarith) hx
    rw [secant, ite_eq_right h.ne', powPhi, powPhi, abs_div, abs_of_pos h,
      abs_of_nonneg (sub_nonneg.mpr (Real.rpow_le_rpow ha hlt.le hu.le)), div_le_iff₀ h]
    apply (power_diff hx ha hlt le_rfl (by linarith) hu).trans
    exact mul_le_mul_of_nonneg_left (by linarith [show x - d ≤ a from le_max_left _ _]) hC

end Asymptotics.ThinEdge
end
