module

public import Asymptotics.Basic.LogWindow
public import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics
import Mathlib.Tactic

set_option linter.style.header false

/-! # Logarithmic window and shifted regular score rates, issue #142 -/

public section
open Filter Topology Real
namespace Asymptotics.FKMLContact.Vector

theorem shift_rate {R B ε : ℝ} (hR : 0 < R) (hB : 0 < B) (he : 0 < ε) :
    ∀ᶠ n : ℕ in atTop, R*logWindow n*((1+log (n:ℝ))*(R/(n:ℝ))^((3:ℝ)/4)*((n:ℝ)*B)) ≤ ε := by
  have hs (a : ℝ) := (isLittleO_log_rpow_rpow_atTop a (by norm_num : (0:ℝ)<1/4)
    ).tendsto_div_nhds_zero.comp tendsto_natCast_atTop_atTop
  have h := ((hs (1/2)).add (hs (3/2))).const_mul (R*R^((3:ℝ)/4)*B)
  rw [add_zero,mul_zero] at h
  filter_upwards [h.eventually (ge_mem_nhds he),eventually_gt_atTop 1] with n hn hn'
  have hn₁ : (1:ℝ) < n := by exact_mod_cast hn'
  have hn₀ := zero_lt_one.trans hn₁
  have hl := log_pos hn₁
  refine le_trans (le_of_eq ?_) hn
  simp only [Function.comp_apply,logWindow,sqrt_div hl.le,sqrt_eq_rpow,
    div_rpow hR.le hn₀.le]
  rw [show (3:ℝ)/2 = 1/2+1 by norm_num,rpow_add hl,rpow_one]
  have hx : (n:ℝ)^((1:ℝ)/2)*(n:ℝ)^((3:ℝ)/4) = (n:ℝ)^((1:ℝ)/4)*n := by
    rw [← rpow_add hn₀,show (1:ℝ)/2+3/4 = 1/4+1 by norm_num,rpow_add hn₀,rpow_one]
  field_simp
  linarith only [hx]

end Asymptotics.FKMLContact.Vector
