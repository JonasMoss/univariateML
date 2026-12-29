module

public import Asymptotics.Families.FKMLDoubleFixed
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Concavity of the standardized double-critical log density

## Deviations
Issue #142. The coordinate is the left gap in units of twice the scale.
-/

@[expose] public section
noncomputable section
open Real Set Asymptotics.FKMLFractional
namespace Asymptotics.FKMLDouble

local notation "c" => (1/2 : ℝ)

def profile (d : ℝ) := FKMLFractionalDensity.logDensity c c (cdfGap c c d)
private def slope (d : ℝ) := -2*((d-1)/(1-(d-1)^2)) + (d-1)/(2-(d-1)^2)
private def curve (d : ℝ) :=
  -2*((1+(d-1)^2)/(1-(d-1)^2)^2) + (2+(d-1)^2)/(2-(d-1)^2)^2

private theorem profile_deriv {d : ℝ} (hd : d ∈ Ioo (0:ℝ) 2) :
    HasDerivAt profile (slope d) d := by
  have hc : 0 < c := by norm_num
  obtain ⟨p,hp,he⟩ := solve_gap hc hc (show d ∈ Ioo 0 (1+c/c) by norm_num; exact hd)
  have h : HasDerivAt (cdfGap c c) (jac c c p)⁻¹ d := he ▸ cdfGap_deriv hc c hp
  have hi : cdfGap c c d = p := he ▸ gap_cdf_eq hc c hp
  have hf : HasDerivAt (FKMLFractionalDensity.logDensity c c)
      (FKMLFractionalDensity.score c c p * jac c c p) (cdfGap c c d) := by
    rw [hi]
    exact (FKMLFractionalDensity.score_derivative hc hp).2.2
  have ht := hf.comp d h
  rw [mul_inv_cancel_right₀ (jac_pos hc hp).ne'] at ht
  have hx := score_formula hp
  unfold FKMLFractional.endpointScore residual at hx
  rw [he,show 1+c/c = 2 by norm_num] at hx
  have ha := hd.1
  have hb := sub_pos.mpr hd.2
  have hu : 0 < 1-(d-1)^2 := by nlinarith [mul_pos ha hb]
  have hv : 0 < 2-(d-1)^2 := by linarith
  have hs : FKMLFractionalDensity.score c c p = slope d := by
    apply (mul_left_cancel₀ hb.ne')
    rw [show (2-d)*FKMLFractionalDensity.score c c p =
      2/d + (-3+(1-(d-1))*(d-1)/(2-(d-1)^2))+1 by linarith only [hx]]
    unfold slope
    field_simp
    ring
  rw [← hs]
  exact ht

private theorem slope_deriv {d : ℝ} (hd : d ∈ Ioo (0:ℝ) 2) :
    HasDerivAt slope (curve d) d ∧ curve d ≤ 0 := by
  have hu : 0 < 1-(d-1)^2 := by nlinarith [mul_pos hd.1 (sub_pos.mpr hd.2)]
  have hv : 0 < 2-(d-1)^2 := by linarith
  have term (a : ℝ) (ha : 0 < a-(d-1)^2) :
      HasDerivAt (fun x ↦ (x-1)/(a-(x-1)^2)) ((a+(d-1)^2)/(a-(d-1)^2)^2) d := by
    have hi := (hasDerivAt_id' d).sub_const 1
    convert hi.div ((hi.pow 2).const_sub a) ha.ne' using 1
    simp only [Pi.pow_apply]
    ring
  refine ⟨((term 1 hu).const_mul (-2)).add (term 2 hv),?_⟩
  have h : (2+(d-1)^2)/(2-(d-1)^2)^2 ≤ (2*(1+(d-1)^2))/(1-(d-1)^2)^2 := by
    gcongr <;> nlinarith [sq_nonneg (d-1)]
  rw [mul_div_assoc] at h
  unfold curve
  linarith

theorem profile_concave : ConcaveOn ℝ (Ioo (0:ℝ) 2) profile := by
  apply concaveOn_of_hasDerivWithinAt2_nonpos (convex_Ioo _ _) (f':=slope) (f'':=curve)
  · exact fun _ h ↦ (profile_deriv h).continuousAt.continuousWithinAt
  · exact fun _ h ↦ (profile_deriv (interior_subset h)).hasDerivWithinAt
  · exact fun _ h ↦ (slope_deriv (interior_subset h)).1.hasDerivWithinAt
  · exact fun _ h ↦ (slope_deriv (interior_subset h)).2

end Asymptotics.FKMLDouble
