module

public import Asymptotics.Families.TukeyCurvature
public import Asymptotics.Families.TukeySeamBounds

set_option linter.style.header false

/-!
# Relative second derivatives of the Tukey quantile slope

Each shape derivative costs a logarithm. Each probability derivative
costs at most the reciprocal of the shorter tail probability. Dividing
by the slope cancels the original powers in the two tails.

## Deviations

The bounds hold pointwise for all real shapes on the open probability interval.
-/

public section

open Real Set

namespace Asymptotics.TukeyLambdaRegular.Seam

variable {u : ℝ}

theorem slope_ll_bound (hu : u ∈ Ioo (0 : ℝ) 1) (l : ℝ) :
    |jacLL l u / jac l u| ≤ (|log u| + |log (1 - u)|) ^ 2 := by
  have h₁ := rpow_pos_of_pos hu.1 (l - 1)
  have h₂ := rpow_pos_of_pos (sub_pos.mpr hu.2) (l - 1)
  rw [abs_div, abs_of_pos (jac_pos hu), div_le_iff₀ (jac_pos hu), jacLL, jac,
    abs_of_nonneg (by positivity), mul_comm _ (_ + _), add_mul]
  apply add_le_add
  · rw [← sq_abs]
    gcongr
    exact le_add_of_nonneg_right (abs_nonneg _)
  · rw [← sq_abs]
    gcongr
    exact le_add_of_nonneg_left (abs_nonneg _)

theorem slope_lu_bound (hu : u ∈ Ioo (0 : ℝ) 1) (l : ℝ) :
    |jacLU l u / jac l u| ≤
      (1 + |l - 1| * (|log u| + |log (1 - u)|)) / min u (1 - u) := by
  let m := min u (1 - u)
  let L := |log u| + |log (1 - u)|
  have hm : 0 < m := lt_min hu.1 (sub_pos.mpr hu.2)
  have h (t : ℝ) (ht : m ≤ t) (hlog : |log t| ≤ L) :
      |t ^ (l - 2) * (1 + (l - 1) * log t)| * m ≤ (1 + |l - 1| * L) * t ^ (l - 1) := by
    have ht' := hm.trans_le ht
    have hpow := rpow_pos_of_pos ht' (l - 2)
    have hterm : |1 + (l - 1) * log t| ≤ 1 + |l - 1| * L := by
      apply (abs_add_le _ _).trans
      rw [abs_one, abs_mul]
      exact add_le_add_right (mul_le_mul_of_nonneg_left hlog (abs_nonneg _)) _
    rw [abs_mul, abs_of_pos hpow, mul_comm (t ^ (l - 2)), mul_assoc]
    apply mul_le_mul hterm _ (by positivity) (by positivity)
    calc
      _ ≤ t ^ (l - 2) * t := mul_le_mul_of_nonneg_left ht hpow.le
      _ = t ^ (l - 1) := by rw [← rpow_add_one ht'.ne', show l - 2 + 1 = l - 1 by ring]
  have he : jacLU l u = u ^ (l - 2) * (1 + (l - 1) * log u) -
      (1 - u) ^ (l - 2) * (1 + (l - 1) * log (1 - u)) := by
    unfold jacLU
    ring
  rw [abs_div, abs_of_pos (jac_pos hu), div_le_div_iff₀ (jac_pos hu) hm, he, jac,
    mul_add _ (u ^ (l - 1))]
  apply (mul_le_mul_of_nonneg_right (abs_sub _ _) hm.le).trans
  rw [add_mul]
  exact add_le_add (h _ (min_le_left _ _) (le_add_of_nonneg_right (abs_nonneg _)))
    (h _ (min_le_right _ _) (le_add_of_nonneg_left (abs_nonneg _)))

theorem slope_uu_bound (hu : u ∈ Ioo (0 : ℝ) 1) (l : ℝ) :
    |jacUU l u / jac l u| ≤ |l - 1| * |l - 2| / (min u (1 - u)) ^ 2 := by
  let m := min u (1 - u)
  have hm : 0 < m := lt_min hu.1 (sub_pos.mpr hu.2)
  have h (t : ℝ) (ht : m ≤ t) : t ^ (l - 3) * m ^ 2 ≤ t ^ (l - 1) := by
    have ht' := hm.trans_le ht
    calc
      _ ≤ t ^ (l - 3) * t ^ 2 := by gcongr
      _ = t ^ (l - 1) := by
        rw [← Real.rpow_two, ← Real.rpow_add ht', show l - 3 + 2 = l - 1 by ring]
  have h₁ := rpow_pos_of_pos hu.1 (l - 3)
  have h₂ := rpow_pos_of_pos (sub_pos.mpr hu.2) (l - 3)
  rw [abs_div, abs_of_pos (jac_pos hu), div_le_div_iff₀ (jac_pos hu) (pow_pos hm 2),
    jacUU, abs_mul, abs_mul, abs_of_pos (add_pos h₁ h₂), mul_assoc, add_mul]
  exact mul_le_mul_of_nonneg_left
    (add_le_add (h _ (min_le_left _ _)) (h _ (min_le_right _ _))) (by positivity)

end Asymptotics.TukeyLambdaRegular.Seam

end
