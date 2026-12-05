module
public import Asymptotics.Families.SgedUnitCriterion
import Mathlib.Analysis.Calculus.MeanValue
set_option linter.style.header false
@[expose] public section
open Set Filter Topology Real
namespace Asymptotics.SgedSubunit

theorem rpow_lip_base {a b A v : ℝ} (ha : a∈Icc 0 A) (hb : b∈Icc 0 A)
    (hv : v∈Icc 1 2) : |a^v-b^v|≤2*(1+A)*|a-b| := by
  have hd (t : ℝ) : HasDerivAt (fun x : ℝ ↦ x^v) (v*t^(v-1)) t :=
    hasDerivAt_rpow_const (Or.inr hv.1)
  have hbound (t : ℝ) (ht : t∈Icc 0 A) : ‖v*t^(v-1)‖≤2*(1+A) := by
    have hnon : 0≤t^(v-1) := rpow_nonneg ht.1 _
    rw [Real.norm_of_nonneg (mul_nonneg (by linarith [hv.1]) hnon)]
    have h : t^(v-1)≤1+A := by
      by_cases ht1 : t≤1
      · exact (rpow_le_one ht.1 ht1 (sub_nonneg.mpr hv.1)).trans (by linarith [ht.1,ht.2])
      · have ht1' : 1≤t := le_of_not_ge ht1
        have h := rpow_le_rpow_of_exponent_le ht1' (show v-1≤1 by linarith [hv.2])
        rw [rpow_one] at h
        linarith [ht.2]
    exact mul_le_mul hv.2 h hnon (by norm_num)
  have h := (convex_Icc (0:ℝ) A).norm_image_sub_le_of_norm_hasDerivWithin_le
    (fun t _ ↦ (hd t).hasDerivWithinAt) hbound hb ha
  simpa [Real.norm_eq_abs] using h

theorem rpow_lip_exponent {a A v w : ℝ} (ha : a∈Icc 0 A) (hv : v∈Icc 1 2) (hw : w∈Icc 1 2) :
    |a^v-a^w|≤(1+A^3)*|v-w| := by
  have hA : 0≤A := ha.1.trans ha.2
  rcases eq_or_lt_of_le ha.1 with h|h
  · rw [← h,zero_rpow (by linarith [hv.1] : v≠0),zero_rpow (by linarith [hw.1] : w≠0),sub_self,abs_zero]
    positivity
  have hd (t : ℝ) : HasDerivAt (fun x : ℝ ↦ a^x) (a^t*log a) t := by
    simpa [mul_comm] using (hasDerivAt_const (x := t) a).rpow (hasDerivAt_id t) h
  have hbound (t : ℝ) (ht : t∈Icc 1 2) : ‖a^t*log a‖≤1+A^3 := by
    rw [Real.norm_eq_abs,abs_mul,abs_of_nonneg (rpow_nonneg h.le _)]
    by_cases ha1 : a≤1
    · rw [abs_of_nonpos (log_nonpos h.le ha1)]
      have hp : a^t≤a := by
        have hh := rpow_le_rpow_of_exponent_ge h ha1 ht.1
        rwa [rpow_one] at hh
      have hlog : a*(-log a)≤1 := by
        have hh := mul_le_mul_of_nonneg_left (log_le_sub_one_of_pos (inv_pos.mpr h)) h.le
        rw [log_inv,mul_sub,mul_inv_cancel₀ h.ne'] at hh
        linarith
      exact (mul_le_mul_of_nonneg_right hp (neg_nonneg.mpr (log_nonpos h.le ha1))).trans (hlog.trans (by linarith [pow_nonneg hA 3]))
    · have ha1' : 1≤a := (lt_of_not_ge ha1).le
      rw [abs_of_nonneg (log_nonneg ha1')]
      have hp := rpow_le_rpow_of_exponent_le ha1' ht.2
      rw [show (2:ℝ)=(2:ℕ) by norm_num,rpow_natCast] at hp
      have hl : log a≤a := by linarith [log_le_sub_one_of_pos h]
      calc
        _ ≤ a^2*a := mul_le_mul hp hl (log_nonneg ha1') (sq_nonneg a)
        _ = a^3 := by ring
        _ ≤ _ := by linarith [pow_le_pow_left₀ h.le ha.2 3]
  simpa [Real.norm_eq_abs] using (convex_Icc (1:ℝ) 2).norm_image_sub_le_of_norm_hasDerivWithin_le
    (fun t _ ↦ (hd t).hasDerivWithinAt) hbound hw hv

theorem rpow_lip_pair {a b A v w : ℝ} (ha : a∈Icc 0 A) (hb : b∈Icc 0 A)
    (hv : v∈Icc 1 2) (hw : w∈Icc 1 2) :
    |a^v-b^w|≤2*(1+A)*|a-b|+(1+A^3)*|v-w| := by
  rw [show a^v-b^w=(a^v-b^v)+(b^v-b^w) by ring]
  exact (abs_add_le _ _).trans (add_le_add (rpow_lip_base ha hb hv) (rpow_lip_exponent hb hv hw))
end Asymptotics.SgedSubunit
end
