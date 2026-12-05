module

public import Asymptotics.Families.HuberClosure
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic

set_option linter.style.header false

public section

open Real Set MeasureTheory
open UnivariateML.Huber
namespace Asymptotics.HuberLaplaceWindow

/-- In effective Laplace scale the contrast is a constant minus a
quadratic bump supported on a window of radius the squared cutoff. -/
@[expose] noncomputable def bump (a z : ℝ) : ℝ :=
  if |z| ≤ a then (a-|z|)^2/(2*a) else 0

theorem loss_window_identity {ε : ℝ} (hε : 0 < ε) (z : ℝ) :
    rho ε (z/ε) = |z|-ε^2/2+bump (ε^2) z := by
  rw [rho_eq_piecewise hε.le,abs_div,abs_of_pos hε]
  unfold bump
  have he : |z|/ε ≤ ε ↔ |z| ≤ ε^2 := by rw [div_le_iff₀ hε,pow_two]
  by_cases hz : |z|≤ε^2
  · rw [ite_eq_left (he.mpr hz),ite_eq_left hz]
    rw [div_pow,← sq_abs z]
    field_simp
    ring
  · rw [ite_eq_right (fun h ↦ hz (he.mp h)),ite_eq_right hz]
    field_simp <;> ring

theorem bump_nonneg {a : ℝ} (ha : 0 < a) (z : ℝ) : 0 ≤ bump a z := by
  unfold bump
  split_ifs <;> positivity

theorem bump_le_half {a : ℝ} (ha : 0 < a) (z : ℝ) : bump a z ≤ a/2 := by
  unfold bump
  split_ifs with h
  · apply (div_le_iff₀ (show 0 < 2*a by positivity)).mpr
    have hi : 0 ≤ a-|z| := sub_nonneg.mpr h
    have hj : a-|z| ≤ a := sub_le_self _ (abs_nonneg z)
    nlinarith [pow_le_pow_left₀ hi hj 2]
  · positivity

theorem bump_scaled {a : ℝ} (ha : 0 < a) (u : ℝ) :
    bump a (a*u) = a*bump 1 u := by
  unfold bump
  rw [abs_mul,abs_of_pos ha]
  have he : a*|u| ≤ a ↔ |u| ≤ 1 := by
    exact ⟨fun h ↦ (mul_le_mul_iff_right₀ ha).mp (show a*|u| ≤ a*1 by simpa using h),
      fun h ↦ by simpa using mul_le_mul_of_nonneg_left h ha.le⟩
  by_cases h : |u|≤1
  · rw [ite_eq_left (he.mpr h),ite_eq_left h]
    field_simp
  · rw [ite_eq_right (fun h' ↦ h (he.mp h')),ite_eq_right h,mul_zero]

/-- The squared bump on the positive half of its window has an exact
cubic Lebesgue mass. This verifies the source of the sixth power of
the original cutoff in the local metric calculation. -/
theorem bump_square_integral {a : ℝ} (ha : 0 < a) :
    (∫ z in (0:ℝ)..a, (bump a z)^2) = a^3/20 := by
  have he : ∀ z ∈ Icc (0:ℝ) a, (bump a z)^2 = (a-z)^4/(4*a^2) := by
    intro z hz
    rw [bump,abs_of_nonneg hz.1,ite_eq_left hz.2]
    field_simp
    ring
  rw [intervalIntegral.integral_congr (by
    intro z hz
    exact he z (by simpa [uIcc_of_le ha.le] using hz))]
  let F := fun z : ℝ ↦ -(a-z)^5/(20*a^2)
  have hF (z : ℝ) : HasDerivAt F ((a-z)^4/(4*a^2)) z := by
    have hh := ((((hasDerivAt_const z a).sub (hasDerivAt_id z)).pow 5).neg).div_const (20*a^2)
    convert hh using 1
    · rfl
    · simp only [Pi.sub_apply,id_eq]; field_simp; ring
  rw [intervalIntegral.integral_eq_sub_of_hasDerivAt (f:=F) (fun z _ ↦ hF z)]
  · unfold F
    field_simp
    ring
  · exact (continuous_const.sub continuous_id |>.pow 4 |>.div_const _).intervalIntegrable _ _

theorem weighted_window_bounds {a : ℝ} (ha : 0 < a) :
    exp (-a)*a^3/40 ≤ (∫ z in (0:ℝ)..a, (bump a z)^2*exp (-z)/2) ∧
      (∫ z in (0:ℝ)..a, (bump a z)^2*exp (-z)/2) ≤ a^3/40 := by
  have he : ∀ z ∈ uIcc (0:ℝ) a, (bump a z)^2 = (a-z)^4/(4*a^2) := by
    rw [uIcc_of_le ha.le]
    intro z hz
    rw [bump,abs_of_nonneg hz.1,ite_eq_left hz.2]
    field_simp
    ring
  have hi : IntervalIntegrable (fun z ↦ (bump a z)^2) volume 0 a := by
    have hc : Continuous (fun z : ℝ ↦ (a-z)^4/(4*a^2)) := by fun_prop
    apply (hc.intervalIntegrable (μ:=volume) 0 a).congr
    intro z hz
    exact (he z (uIoc_subset_uIcc hz)).symm
  have hiW : IntervalIntegrable (fun z ↦ (bump a z)^2*exp (-z)/2) volume 0 a := by
    have hc : Continuous (fun z : ℝ ↦ (a-z)^4/(4*a^2)*exp (-z)/2) := by fun_prop
    apply (hc.intervalIntegrable (μ:=volume) 0 a).congr
    intro z hz
    change (a-z)^4/(4*a^2)*exp (-z)/2=(bump a z)^2*exp (-z)/2
    rw [he z (uIoc_subset_uIcc hz)]
  have hlow : (∫ z in (0:ℝ)..a, exp (-a)*(bump a z)^2/2) ≤
      (∫ z in (0:ℝ)..a, (bump a z)^2*exp (-z)/2) := by
    apply intervalIntegral.integral_mono_on ha.le ((hi.const_mul _).div_const _) hiW
    intro z hz
    have h := exp_le_exp.mpr (show -a ≤ -z by linarith [hz.2])
    have hh := mul_le_mul_of_nonneg_left h (sq_nonneg (bump a z))
    linarith
  have hhi : (∫ z in (0:ℝ)..a, (bump a z)^2*exp (-z)/2) ≤
      (∫ z in (0:ℝ)..a, (bump a z)^2/2) := by
    apply intervalIntegral.integral_mono_on ha.le hiW (hi.div_const _)
    intro z hz
    have h := exp_le_one_iff.mpr (neg_nonpos.mpr hz.1)
    have hh := mul_le_mul_of_nonneg_left h (sq_nonneg (bump a z))
    linarith
  rw [intervalIntegral.integral_div,intervalIntegral.integral_const_mul,bump_square_integral ha] at hlow
  constructor
  · linarith
  · exact hhi.trans_eq (by rw [intervalIntegral.integral_div,bump_square_integral ha]; ring)

end Asymptotics.HuberLaplaceWindow
end
