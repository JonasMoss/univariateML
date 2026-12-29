module

public import Asymptotics.Families.FKMLContactLeftProfileParts
public import Asymptotics.Families.FKMLContactFractionalSlope
import Mathlib.Tactic

set_option linter.style.header false

/-! # Change of an FKML shape score as the opposite shape approaches contact, issue #142

The velocity vanishes at the opposite endpoint, absorbing the logarithm
from the derivative of the denominator there.
-/

public section
noncomputable section
open Real Set Asymptotics.FKMLFractional Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

variable {a b u : ℝ}

private theorem opposite_velocity (hb : b ∈ Ico (1/3:ℝ) 1) (hu : u ∈ Ioo (0:ℝ) 1) :
    |velocity b u| ≤ 9*(1-u) := by
  have hb₀ : 0 < b := by linarith [hb.1]
  have hu₀ := hu.1
  have hv := sub_pos.mpr hu.2
  have h : 0 ≤ velocity b u := by
    obtain ⟨z,hz,he⟩ := exists_hasDerivAt_eq_slope (velocity b)
      (fun z ↦ z^(b-1)*log z) hu.2
      (fun p hp ↦ (velocity_deriv ⟨hu.1.trans_le hp.1,hp.2⟩ b).continuousAt.continuousWithinAt)
      (fun p hp ↦ velocity_deriv ⟨hu.1.trans hp.1,hp.2.le⟩ b)
    rw [show velocity b 1 = 0 by simp [velocity],eq_div_iff hv.ne'] at he
    have hz₀ := hu.1.trans hz.1
    have hh := mul_neg_of_neg_of_pos
      (mul_neg_of_pos_of_neg (rpow_pos_of_pos hz₀ (b-1)) (log_neg hz₀ hz.2)) hv
    linarith
  rw [abs_of_nonneg h,FKMLMixed.fast_velocity hb₀ hu,add_sub_right_comm,← sub_div]
  apply (add_le_of_nonpos_right (div_nonpos_of_nonpos_of_nonneg
    (mul_nonpos_of_nonneg_of_nonpos (by positivity) (log_nonpos hu₀.le hu.2.le)) hb₀.le)).trans
  rw [div_le_iff₀ (by positivity)]
  linarith only [self_le_rpow_of_le_one hu₀.le hu.2.le hb.2.le,
    mul_le_mul_of_nonneg_right (show 1 ≤ 9*b^2 by nlinarith [hb.1]) hv.le]

private theorem log_times (hu : u ∈ Ioo (0:ℝ) 1) : u*|log u| ≤ 1-u := by
  have h := log_le_sub_one_of_pos (inv_pos.mpr hu.1)
  rw [log_inv,← one_div,div_sub_one hu.1.ne',le_div_iff₀ hu.1] at h
  rw [abs_of_nonpos (log_nonpos hu.1.le hu.2.le),mul_comm]
  exact h

private def fraction (b a u : ℝ) := u^(b-1)*displacement b a u

private theorem fraction_bound (hu : u ∈ Ioo (0:ℝ) 1) (b a : ℝ) :
    |fraction b a u| ≤ 1 := by
  have := hu.1
  have := sub_pos.mpr hu.2
  rw [fraction,displacement,mul_neg,abs_neg,← div_eq_mul_inv,abs_of_pos (by positivity),
    div_le_one (by positivity)]
  exact le_add_of_nonneg_right (by positivity)

private theorem fraction_change (ha : a ∈ Icc (1/2:ℝ) 1) (hu : u ∈ Ioo (0:ℝ) 1) (b : ℝ) :
    |fraction b a u - fraction b 1 u| ≤ (1-a)*|log (1-u)| := by
  have hv : 1-u ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr hu.2,sub_lt_self _ hu.1⟩
  have hf (t : ℝ) : fraction b t u = -1-(1-u)^(t-1)*displacement t b (1-u) := by
    have := hu.1
    have := hv.1
    rw [fraction,displacement,displacement,sub_sub_cancel,add_comm ((1-u)^(t-1))]
    field_simp
    ring
  rw [hf,hf,sub_sub_sub_cancel_left,sub_self,rpow_zero,one_mul,abs_sub_comm]
  exact (Profile.displacement_bound ha hv b).2

private theorem fraction_contribution (hu : u ∈ Ioo (0:ℝ) 1) (b a : ℝ) :
    contribution b a u = (1-b)*u^(-b)*(fraction b a u)^2 := by
  have he : u^(b-2) = u^(-b)*(u^(b-1))^2 := by
    rw [← Real.rpow_mul_natCast hu.1.le,← rpow_add hu.1]
    congr 1
    push_cast
    ring
  rw [contribution,he,fraction,displacement]
  simp only [div_eq_mul_inv,← inv_pow]
  ring

private theorem fraction_diff (ha : a ∈ Icc (1/2:ℝ) 1) (hb : b ∈ Ico (1/3:ℝ) 1)
    (hu : u ∈ Ioo (0:ℝ) 1) :
    |contribution b a u - contribution b 1 u| ≤ u^(-b)*((1-a)*|log (1-u)| * 2) := by
  have := hu.1
  have := sub_pos.mpr hb.2
  rw [fraction_contribution hu,fraction_contribution hu,← mul_sub,sq_sub_sq,
    abs_mul,abs_of_pos (by positivity),abs_mul]
  have h : |fraction b a u + fraction b 1 u| ≤ 2 :=
    (abs_add_le _ _).trans (by linarith [fraction_bound hu b a,fraction_bound hu b 1])
  have := sub_nonneg.mpr ha.2
  apply mul_le_mul (mul_le_of_le_one_left (by positivity) (by linarith [hb.1])) _ (by positivity)
    (by positivity)
  rw [mul_comm |fraction b a u + fraction b 1 u|]
  exact mul_le_mul (fraction_change ha hu b) h (abs_nonneg _) (by positivity)

private theorem location_diff (ha : a ∈ Icc (1/2:ℝ) 1) (hb : b ∈ Ico (1/3:ℝ) 1)
    (hu : u ∈ Ioo (0:ℝ) 1) :
    (1-u)*|locationScore b a u - locationScore b 1 u| ≤ 3*(1-a)*u^(-b) := by
  have hv : 1-u ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr hu.2,sub_lt_self _ hu.1⟩
  have hx := hu.1
  have hy := hv.1
  have hh := sub_nonneg.mpr ha.2
  have hb₀ : 0 < b := by linarith [hb.1]
  have h₁ : (1-u)*|contribution a b (1-u)| ≤ 1-a := by
    rcases ha.2.eq_or_lt with he|he
    · simp [he,contribution]
    apply (mul_le_mul_of_nonneg_left (contribution_bound he hv) hy.le).trans
    rw [rpow_neg hy.le,mul_left_comm]
    exact mul_le_of_le_one_right hh (by
      rw [← div_eq_mul_inv,div_le_one (by positivity)]
      exact self_le_rpow_of_le_one hy.le hv.2.le ha.2)
  have h₂ := mul_le_mul_of_nonneg_left (fraction_diff ha hb hu) hy.le
  have h₃ := mul_le_mul_of_nonneg_left ((log_times hv).trans (sub_le_self _ hy.le))
    (show 0 ≤ (1-a)*u^(-b) by positivity)
  have h₄ := mul_le_mul_of_nonneg_left
    (one_le_rpow_of_pos_of_le_one_of_nonpos hx hu.2.le (neg_nonpos.mpr hb₀.le)) hh
  rw [locationScore,locationScore,show contribution 1 b (1-u) = 0 by simp [contribution],
    zero_sub,sub_neg_eq_add,sub_add_eq_add_sub,← sub_sub_eq_add_sub]
  apply (mul_le_mul_of_nonneg_left (abs_sub _ _) hy.le).trans
  linarith only [h₁,h₂,h₃,h₄]

theorem left_opposite_change (hb : b ∈ Ico (1/3:ℝ) 1) (ha : a ∈ Icc (1/2:ℝ) 1)
    (hu : u ∈ Ioo (0:ℝ) 1) :
    |leftScore b a u - leftScore b 1 u| ≤ 56*(1-a)*(gap b 1 u)⁻¹ := by
  have hv : 1-u ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr hu.2,sub_lt_self _ hu.1⟩
  have hx := hu.1
  have hy := hv.1
  have hh := sub_nonneg.mpr ha.2
  have hb₀ : 0 < b := by linarith [hb.1]
  have hlog : |log u| * |log (1-u)| ≤ 1 := by
    have h := mul_le_mul (log_times hu) (log_times hv) (by positivity) hy.le
    rw [sub_sub_cancel] at h
    apply le_of_mul_le_mul_left _ (mul_pos hx hy)
    linarith only [h]
  have hle : (1-a) ≤ (1-a)*u^(-b) :=
    le_mul_of_one_le_right hh (one_le_rpow_of_pos_of_le_one_of_nonpos hx hu.2.le
      (neg_nonpos.mpr hb₀.le))
  have hg : gap b 1 u ≤ 2*u^b := by
    rw [opposite_contact_gap]
    linarith [self_le_rpow_of_le_one hx.le hu.2.le hb.2.le,
      mul_le_of_le_one_left hx.le hb.2.le]
  have hg₀ : 0 < gap b 1 u := by rw [opposite_contact_gap]; positivity
  have hg' : u^(-b) ≤ 2*(gap b 1 u)⁻¹ := by
    rw [rpow_neg hx.le,← div_eq_mul_inv,le_div_iff₀ hg₀,inv_mul_le_iff₀ (by positivity)]
    linarith
  rw [show leftScore b a u - leftScore b 1 u =
    log u*(fraction b a u - fraction b 1 u) +
    velocity b u*(locationScore b a u - locationScore b 1 u) by
      unfold leftScore fraction; ring]
  apply (abs_add_le _ _).trans
  rw [abs_mul,abs_mul]
  apply (add_le_add (mul_le_mul_of_nonneg_left (fraction_change ha hu b) (abs_nonneg _))
    (mul_le_mul_of_nonneg_right (opposite_velocity hb hu) (abs_nonneg _))).trans
  linarith only [mul_le_mul_of_nonneg_left hlog hh,hle,location_diff ha hb hu,
    mul_le_mul_of_nonneg_left hg' hh]

end Asymptotics.FKMLContact
