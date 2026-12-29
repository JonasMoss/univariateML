module

public import Asymptotics.Families.FKMLContactRegularVector
public import Asymptotics.Families.FKMLContactTripleScore
public import Asymptotics.Families.FKMLMixedResidual
public import Asymptotics.Families.FKMLContactLeftScore
import all Asymptotics.Families.FKMLContactLeftScore
import Mathlib.Tactic

set_option linter.style.header false

/-! # A slope envelope for the moving FKML contact shape score, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Vector

variable {t p x u m : ℝ}

def poleWeight (t p : ℝ) := ((1-p)^(-max t 0))^2

theorem pole_integrable (ht : t ∈ Ico (-1:ℝ) (1/2)) :
    Integrable (poleWeight t) unitLaw :=
  ((power_memLp (max_lt ht.2 (by norm_num))).comp_measurePreserving reflection).integrable_sq

private theorem location_bound (ht : t ∈ Ico (-1:ℝ) (1/2)) (hp : p ∈ Ioo (0:ℝ) 1)
    (hx : x ∈ Ioo (0:ℝ) 1) (hxp : x ≤ p) :
    |locationScore 1 t x| ≤ 2*poleWeight t p ∧
    |FKMLFractionalDensity.curvature 1 t x| ≤ 14*poleWeight t p := by
  have ht₁ : t < 1 := by linarith [ht.2]
  have ht₀ := sub_pos.mpr ht₁
  have hy : 1-x ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr hx.2,sub_lt_self _ hx.1⟩
  have hy₀ := hy.1
  have hp₀ := sub_pos.mpr hp.2
  let T := (1-p)^(-max t 0)
  have hT : 1 ≤ T := one_le_rpow_of_pos_of_le_one_of_nonpos hp₀
    (sub_le_self _ hp.1.le) (neg_nonpos.mpr (le_max_right _ _))
  have hle : (1-x)^(-t) ≤ T :=
    (rpow_le_rpow_of_exponent_ge hy₀ hy.2.le (neg_le_neg (le_max_left t 0))).trans
      (rpow_le_rpow_of_nonpos hp₀ (sub_le_sub_left hxp 1) (neg_nonpos.mpr (le_max_right _ _)))
  have hl : |locationScore 1 t x| ≤ 2*T := by
    rw [locationScore,show contribution 1 t x = 0 by simp [contribution],sub_zero]
    exact (contribution_bound ht₁ hy).trans
      (mul_le_mul (by linarith [ht.1]) hle (by positivity) (by norm_num))
  change _ ≤ 2*T^2 ∧ _ ≤ 14*T^2
  refine ⟨hl.trans (by nlinarith),?_⟩
  have h₂ : (1-x)^(t-3)/(1+(1-x)^(t-1))^3 ≤ T^2 := by
    apply (div_le_div_of_nonneg_left (by positivity : 0 ≤ (1-x)^(t-3))
      (by positivity : 0 < ((1-x)^(t-1))^3)
      (pow_le_pow_left₀ (by positivity) (le_add_of_nonneg_left zero_le_one) 3)).trans
    apply le_trans _ (pow_le_pow_left₀ (by positivity) hle 2)
    rw [← Real.rpow_mul_natCast hy₀.le,← Real.rpow_mul_natCast hy₀.le,← Real.rpow_sub hy₀]
    push_cast
    ring_nf
    exact le_rfl
  simp only [FKMLFractionalDensity.curvature,FKMLMixed.shift_eq,sub_self,rpow_zero,
    zero_mul,zero_add,one_pow,one_mul,div_one]
  have ht₂ : 0 < 2-t := by linarith
  apply (abs_sub _ _).trans
  rw [abs_of_nonneg (by positivity : 0 ≤ 2*(-locationScore 1 t x)^2),neg_sq,
    abs_of_nonneg (by positivity : 0 ≤
      (1-t)*(2-t)*(1-x)^(t-3)/(1+(1-x)^(t-1))^3),mul_div_assoc]
  have h₃ : (1-t)*(2-t) ≤ 6 := by nlinarith [ht.1]
  have hs := pow_le_pow_left₀ (abs_nonneg _) hl 2
  rw [sq_abs] at hs
  linarith only [hs,mul_le_mul h₃ h₂ (by positivity) (by norm_num)]

private theorem contact_deriv (t : ℝ) (hx : x ∈ Ioo (0:ℝ) 1) :
    HasDerivAt (contactScore t) (x⁻¹*displacement 1 t x + 2*log x*locationScore 1 t x +
      (velocity 1 x-1)*(-FKMLFractionalDensity.curvature 1 t x*jac 1 t x)) x := by
  have hl : HasDerivAt (locationScore 1 t)
      (-FKMLFractionalDensity.curvature 1 t x*jac 1 t x) x := by
    have h := (FKMLFractionalDensity.curvature_derivative (r:=t) one_pos hx).neg
    simpa [show FKMLFractionalDensity.score 1 t = -(locationScore 1 t) from
      funext (fun p ↦ by simp [FKMLMixed.shift_eq]),jac,Function.comp_def,neg_mul] using h
  have hv : HasDerivAt (velocity 1) (log x) x := by
    simpa using velocity_deriv ⟨hx.1,hx.2.le⟩ 1
  have h := ((hasDerivAt_log hx.1.ne').mul (displacement_deriv (a:=1) (b:=t) hx)).fun_add
    ((hv.sub_const 1).mul hl)
  rw [show contactScore t = (fun p ↦ log p*displacement 1 t p+
    (velocity 1 p-1)*locationScore 1 t p) by
      ext p
      simp [contactScore,leftScore]
      ring]
  convert h using 1
  ring

theorem contact_move (ht : t ∈ Ico (-1:ℝ) (1/2)) (hp : p ∈ Ioo (0:ℝ) 1)
    (hu : 0 < u) (hup : u ≤ p) (hg : gap 1 t u = gap 1 t p-m) :
    |contactScore t u-contactScore t p| ≤ log p-log u + (4*|log u|+42)*poleWeight t p*m := by
  let K := (4*|log u|+42)*poleWeight t p
  have hw : 0 ≤ poleWeight t p := sq_nonneg _
  have hk : 0 ≤ K := by unfold K; positivity
  rcases hup.eq_or_lt with h|h
  · subst u
    have hm : m = 0 := by linarith
    simp [hm]
  have hm {z : ℝ} (hz : z ∈ Icc u p) : z ∈ Ioo (0:ℝ) 1 :=
    ⟨hu.trans_le hz.1,hz.2.trans_lt hp.2⟩
  let D := fun x : ℝ ↦ x⁻¹*displacement 1 t x + 2*log x*locationScore 1 t x +
    (velocity 1 x-1)*(-FKMLFractionalDensity.curvature 1 t x*jac 1 t x)
  have hd (z : ℝ) (hz : z ∈ Icc u p) :
      HasDerivAt (fun y ↦ log y + K*gap 1 t y) (z⁻¹+K*jac 1 t z) z :=
    (hasDerivAt_log (hm hz).1.ne').fun_add ((gap_deriv one_pos (hm hz)).const_mul K)
  obtain ⟨x,hx,he⟩ := exists_ratio_hasDerivAt_eq_ratio_slope (contactScore t) D h
    (fun z hz ↦ (contact_deriv t (hm hz)).continuousAt.continuousWithinAt)
    (fun z hz ↦ contact_deriv t (hm (Ioo_subset_Icc_self hz)))
    (fun y ↦ log y + K*gap 1 t y) (fun y ↦ y⁻¹+K*jac 1 t y)
    (fun z hz ↦ (hd z hz).continuousAt.continuousWithinAt)
    (fun z hz ↦ hd z (Ioo_subset_Icc_self hz))
  have hx' := hm (Ioo_subset_Icc_self hx)
  obtain ⟨hl,hc⟩ := location_bound ht hp hx' hx.2.le
  have hx₀ := hx'.1
  have hy := sub_pos.mpr hx'.2
  have hj : 1 ≤ jac 1 t x := by simp [jac]; positivity
  have hj₀ := zero_lt_one.trans_le hj
  have hvel : |velocity 1 x-1| ≤ 3 := by
    obtain ⟨ha,hb⟩ := left_velocity (by norm_num : (1/2:ℝ) ≤ 1) hx'
    rw [abs_le]
    constructor <;> linarith
  have hdis : |displacement 1 t x| ≤ 1 := by
    simp only [displacement,sub_self,rpow_zero,abs_neg,abs_of_pos (by positivity :
      0 < (1+(1-x)^(t-1))⁻¹)]
    exact inv_le_one_of_one_le₀ (le_add_of_nonneg_right (by positivity))
  have hlog : |log x| ≤ |log u| := by
    rw [abs_of_nonpos (log_nonpos hx₀.le hx'.2.le)]
    exact (neg_le_neg (log_le_log hu hx.1.le)).trans (neg_le_abs _)
  have hD : |D x| ≤ x⁻¹+K*jac 1 t x := by
    unfold D
    apply (abs_add_le _ _).trans
    apply (add_le_add (abs_add_le _ _) le_rfl).trans
    simp only [abs_mul,abs_neg,abs_of_pos hx₀,abs_inv,abs_of_pos hj₀,abs_of_pos (two_pos : (0:ℝ)<2)]
    have h₁ := mul_le_of_le_one_right (inv_pos.mpr hx₀).le hdis
    have h₂ := mul_le_mul (mul_le_mul_of_nonneg_left hlog (by norm_num : (0:ℝ) ≤ 2)) hl
      (abs_nonneg _) (by positivity)
    have h₃ := mul_le_mul hvel (mul_le_mul_of_nonneg_right hc hj₀.le) (by positivity) (by norm_num)
    have h₄ := le_mul_of_one_le_right (mul_nonneg (abs_nonneg (log u)) hw) hj
    unfold K
    linarith only [h₁,h₂,h₃,h₄]
  have hgr : log p + K*gap 1 t p - (log u+K*gap 1 t u) = log p-log u+K*m := by rw [hg]; ring
  have hpos : 0 ≤ log p-log u+K*m := by
    have hgm := gap_strictMonoOn one_pos t (show u ∈ Ioo (0:ℝ) 1 from ⟨hu,h.trans hp.2⟩) hp h
    exact add_nonneg (sub_nonneg.mpr (log_le_log hu hup)) (mul_nonneg hk (by linarith))
  rw [hgr] at he
  rw [abs_sub_comm]
  apply le_of_mul_le_mul_right _ (by positivity : 0 < x⁻¹+K*jac 1 t x)
  rw [← abs_of_pos (by positivity : 0 < x⁻¹+K*jac 1 t x),← abs_mul,← he,
    abs_mul,abs_of_nonneg hpos,abs_of_pos (by positivity : 0 < x⁻¹+K*jac 1 t x)]
  exact mul_le_mul_of_nonneg_left hD hpos

end Asymptotics.FKMLContact.Vector
