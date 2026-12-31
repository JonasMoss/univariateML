module

public import Asymptotics.Families.PowbendThreePartition
public import Asymptotics.Families.PowbendThreeScore
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform critical rank drift for held and fitted exponent

On bounded normalized sets, replace the mean-rank change by the
critical information times the normalized cutoff. The exponent
term is negligible because the rank drift is measured in units of
the square root of n log n rather than the square root of n.

## Deviations

This step is deterministic. The bounds later use tightness of
both estimation errors at their respective scales.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Three

noncomputable section

open Boundary Heavy

variable {n : ℕ}

variable {s t R : ℝ}

def gap (n : ℕ) (s t : ℝ) :=
  (n : ℝ) * (mean 3 0 - mean s t) / criticalScale n

def rem (n : ℕ) (R : ℝ) :=
  ((R ^ 2 + 2 + L₂ * R + (R*J + mean 3 0)*(R * Z (2, 0) + L₃ * R)) / sqrt (log (n : ℝ)) +
    R * |harmonicSum (cut n) / log (n : ℝ) - 1 / 2|) / exp (-1)

theorem remainder_limit (R : ℝ) : Tendsto (fun n ↦ rem n R) atTop (𝓝 0) := by
  unfold rem
  have hh := ((harmonic_limit.sub_const (1/2)).abs).const_mul R
  rw [sub_self,abs_zero,mul_zero] at hh
  have ht := ((tendsto_const_nhds (x := R ^ 2 + 2 + L₂ * R +
    (R*J + mean 3 0)*(R * Z (2, 0) + L₃ * R))).div_atTop rootLog_top).add hh
  simpa only [zero_add,zero_div] using ht.div_const (exp (-1))

private theorem root_num (hs : 5 / 2 ≤ s) (ht : 0 ≤ t)
    (hr : sqrt (n : ℝ) * |s - 3| ≤ R) (hu : sqrt (n : ℝ) * t ≤ R) :
    sqrt (n : ℝ) * |Z (2, 0) - Z (s-1,t) - t * harmonicSum (cut n)| ≤
      R ^ 2 + 2 + L₂ * R := by
  apply (mul_le_mul_of_nonneg_left (numerator (cut n) hs ht) (sqrt_nonneg _)).trans
  rw [mul_add,mul_add]
  apply add_le_add
  · apply add_le_add
    · have hh := mul_le_mul_of_nonneg_right (cut_le n) (sq_nonneg t)
      exact (mul_le_mul_of_nonneg_left hh (sqrt_nonneg _)).trans
        (by nlinarith [pow_le_pow_left₀ (mul_nonneg (sqrt_nonneg _) ht) hu 2])
    rw [← mul_div_assoc,div_le_iff₀ (rank_pos _)]
    linarith [cut_ge n]
  rw [mul_left_comm]
  exact mul_le_mul_of_nonneg_left hr (Singular.B_nonneg _ _)

private theorem root_den (hs : 5 / 2 ≤ s) (ht : 0 ≤ t)
    (hr : sqrt (n : ℝ) * |s - 3| ≤ R) (hu : sqrt (n : ℝ) * t ≤ R) :
    sqrt (n : ℝ) * |Z (3,0) - Z (s,t)| ≤ R * Z (2, 0) + L₃ * R := by
  apply (mul_le_mul_of_nonneg_left (denominator hs ht) (sqrt_nonneg _)).trans
  rw [mul_add,← mul_assoc,mul_left_comm _ L₃]
  exact add_le_add (mul_le_mul_of_nonneg_right hu z2.le)
    (mul_le_mul_of_nonneg_left hr (Singular.B_nonneg _ _))

private theorem identity (hn : 1 < n) (hs : 5 / 2 ≤ s) (ht : 0 ≤ t) :
    Z (s,t) * (gap n s t - criticalScale n * t * J) =
      sqrt (n : ℝ) * (Z (2, 0) - Z (s-1,t) - t * harmonicSum (cut n)) / sqrt (log (n : ℝ)) +
      criticalScale n * t * (harmonicSum (cut n) / log (n : ℝ) - 1/2) +
      (criticalScale n * t * J - sqrt (n : ℝ) / sqrt (log (n : ℝ)) * mean 3 0) *
        (Z (3,0) - Z (s,t)) := by
  have hn' : (1:ℝ) < n := by exact_mod_cast hn
  have hl := log_pos hn'
  have hA : 0 < sqrt (n : ℝ) := by positivity
  have hL := sqrt_pos.mpr hl
  have hz := z3
  have hz' := Z_pos (valid (show 1 < s by linarith) ht)
  have hr : (n : ℝ) / criticalScale n = sqrt (n : ℝ) / sqrt (log (n : ℝ)) := by
    rw [scale_eq,div_eq_div_iff (by positivity) hL.ne']
    nlinarith [congrArg (fun r ↦ r * sqrt (log (n : ℝ))) (sq_sqrt (Nat.cast_nonneg n))]
  have hh : criticalScale n / log (n : ℝ) = sqrt (n : ℝ) / sqrt (log (n : ℝ)) := by
    rw [scale_eq,div_eq_div_iff hl.ne' hL.ne',mul_assoc,← sq,sq_sqrt hl.le]
  have ho : criticalScale n * t * (harmonicSum (cut n) / log (n : ℝ) - 1/2) =
      (sqrt (n : ℝ) / sqrt (log (n : ℝ))) * t * harmonicSum (cut n) - criticalScale n * t * (1/2) := by
    rw [← hh]
    ring
  rw [ho,gap,mul_div_right_comm (n : ℝ),hr]
  unfold mean J
  rw [show (3:ℝ)-1 = 2 by norm_num]
  field_simp
  ring

private theorem error_norm {A L K X H E G : ℝ} (ha : 0 < A) (hl : 0 < L)
    (hal : L ≤ A) (hk : 0 < K) (hr : 0 ≤ R) (hx : 0 ≤ X) (hx' : X ≤ R)
    (hE : A * |E| ≤ R ^ 2 + 2 + L₂ * R) (hG : A * |G| ≤ R * Z (2, 0) + L₃ * R) :
    |A * E / L + X * H + (X * J - A / L * K)*G| ≤
      (R ^ 2 + 2 + L₂ * R + (R*J+K)*(R * Z (2, 0) + L₃ * R)) / L + R * |H| := by
  have hJ := J_pos
  have h1 : |A * E / L| ≤ (R ^ 2 + 2 + L₂ * R) / L := by
    rw [abs_div,abs_mul,abs_of_pos ha,abs_of_pos hl]
    exact div_le_div_of_nonneg_right hE hl.le
  have h2 : |X * H| ≤ R * |H| := by
    rw [abs_mul,abs_of_nonneg hx]
    exact mul_le_mul_of_nonneg_right hx' (abs_nonneg _)
  have h3 : |X * J - A / L * K| ≤ (R*J+K) * (A/L) := by
    refine (abs_sub _ _).trans ?_
    rw [abs_of_nonneg (by positivity : 0 ≤ X * J),abs_of_nonneg (by positivity)]
    nlinarith [mul_le_mul_of_nonneg_right hx' hJ.le,
      mul_le_mul_of_nonneg_left ((one_le_div hl).mpr hal) (mul_nonneg hr hJ.le)]
  have h4 : |(X * J - A / L * K)*G| ≤ (R*J+K)*(R * Z (2, 0)+L₃ * R) / L := by
    rw [abs_mul]
    refine (mul_le_mul_of_nonneg_right h3 (abs_nonneg _)).trans ?_
    rw [le_div_iff₀ hl]
    convert mul_le_mul_of_nonneg_left hG (show 0 ≤ R*J+K by positivity) using 1
    field_simp
  rw [add_div]
  exact (abs_add_le _ _).trans ((add_le_add ((abs_add_le _ _).trans
    (add_le_add h1 h2)) h4).trans_eq (by ring))

theorem uniform (hR : 0 ≤ R) :
    ∀ᶠ n : ℕ in atTop, ∀ s t : ℝ, sqrt (n : ℝ) * |s - 3| ≤ R →
      0 ≤ t → criticalScale n * t ≤ R →
      2 < s ∧ |gap n s t - criticalScale n * t * J| ≤ rem n R := by
  have hA : Tendsto (fun n : ℕ ↦ sqrt (n : ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [eventually_gt_atTop (1:ℕ),log_top.eventually (eventually_ge_atTop 1),
    hA.eventually (eventually_gt_atTop (2*R))] with n hn hl hr
  intro s t hs ht hu
  have hn' : (1:ℝ) < n := by exact_mod_cast hn
  have ha : 0 < sqrt (n : ℝ) := by positivity
  have hL : 1 ≤ sqrt (log (n : ℝ)) := le_sqrt_of_sq_le (by linarith)
  have hle : sqrt (log (n : ℝ)) ≤ sqrt (n : ℝ) :=
    sqrt_le_sqrt ((log_le_sub_one_of_pos (by positivity)).trans (by linarith))
  have hsmall : |s - 3| < 1/2 := by
    apply lt_of_mul_lt_mul_left _ ha.le
    linarith
  have hq : 5/2 ≤ s := by linarith [(abs_lt.mp hsmall).1]
  have hu' : sqrt (n : ℝ) * t ≤ R := by
    rw [scale_eq] at hu
    nlinarith [mul_le_mul_of_nonneg_left hL (mul_nonneg ha.le ht)]
  have ht' : t ≤ 1 := by
    apply le_of_mul_le_mul_left _ ha
    linarith
  have hmean : 0 < mean 3 0 := by
    rw [mean,show (3:ℝ)-1 = 2 by norm_num]
    exact div_pos z2 z3
  have hz := (exp_le_exp.mpr (neg_le_neg ht')).trans (Singular.Z_ge (by linarith : 1 < s) ht)
  refine ⟨by linarith,?_⟩
  unfold rem
  rw [le_div_iff₀' (exp_pos _)]
  apply (mul_le_mul_of_nonneg_right hz (abs_nonneg _)).trans
  rw [← abs_of_pos (Z_pos (valid (by linarith : 1 < s) ht)),← abs_mul,identity hn hq ht]
  exact error_norm ha (by linarith) hle hmean hR
    (mul_nonneg (scale_pos hn).le ht) hu (root_num hq ht hs hu') (root_den hq ht hs hu')

end
end Asymptotics.Powbend.Three
end
