module

public import Asymptotics.Families.FKMLContactVectorCorrection
public import Asymptotics.Families.FKMLContactGapVectorSample
import Mathlib.Tactic

set_option linter.style.header false

/-! # Logarithms in the FKML regular contact window, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact.Vector

theorem window_log :
    Tendsto (fun n : ℕ ↦ logWindow n*(1+2*log (n:ℝ))) atTop (𝓝 0) := by
  have h : Tendsto (fun n : ℕ ↦ logWindow n*log (n:ℝ)) atTop (𝓝 0) := by
    apply ((isLittleO_log_rpow_rpow_atTop (1/2+1) (by norm_num : (0:ℝ)<1/2)
      ).tendsto_div_nhds_zero.comp tendsto_natCast_atTop_atTop).congr'
    filter_upwards [(tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).eventually
      (eventually_gt_atTop 0)] with n hn
    change 0 < log (n:ℝ) at hn
    rw [Function.comp_apply,logWindow,Real.sqrt_div hn.le,sqrt_eq_rpow,sqrt_eq_rpow,
      rpow_add_one hn.ne',div_mul_eq_mul_div]
  simpa [mul_add,mul_left_comm] using logWindow_tendsto.add (h.const_mul 2)

theorem shifted_log {R p u : ℝ} {n : ℕ} (hR : 0 < R) (hn : 0 < n) (hp : p ∈ Ioo (0:ℝ) 1)
    (hu : u ∈ Ico (0:ℝ) 1) (hmin : (n:ℝ)^(-2:ℝ) ≤ u) (hm : p-u ≤ R/n) :
    0 < u ∧ |log u| ≤ 2*log (n:ℝ) ∧
    |log u| ≤ 2*|log p|+2*|log (1+R)| := by
  have hn0 : 0 < (n:ℝ) := by positivity
  have hu0 := (rpow_pos_of_pos hn0 _).trans_le hmin
  have h₀ := Real.log_le_log (rpow_pos_of_pos hn0 _) hmin
  rw [log_rpow hn0] at h₀
  rw [abs_of_neg (log_neg hu0 hu.2),abs_of_neg (log_neg hp.1 hp.2)]
  refine ⟨hu0,by linarith,?_⟩
  have h₁ : (n:ℝ)⁻¹ ≤ √u := by
    rw [← rpow_neg_one, sqrt_eq_rpow]
    apply le_trans _ (rpow_le_rpow (by positivity) hmin (by norm_num : (0:ℝ) ≤ 1/2))
    rw [← rpow_mul hn0.le]
    norm_num
  have h₂ : u ≤ √u := by
    simpa using (Real.rpow_le_rpow_of_exponent_ge hu0 hu.2.le
      (by norm_num : (1:ℝ)/2 ≤ 1)) |>.trans_eq (sqrt_eq_rpow u).symm
  have hx : p ≤ (1+R)*√u := by
    rw [div_eq_mul_inv] at hm
    linarith [mul_le_mul_of_nonneg_left h₁ hR.le]
  have hh := Real.log_le_log hp.1 hx
  rw [log_mul (by positivity) (by positivity),log_sqrt hu0.le] at hh
  linarith [le_abs_self (log (1+R))]

end Asymptotics.FKMLContact.Vector
