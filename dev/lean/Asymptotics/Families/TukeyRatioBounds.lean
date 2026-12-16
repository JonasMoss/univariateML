module

public import Asymptotics.Families.TukeySlopeBounds

set_option linter.style.header false

/-! # Component bounds for Tukey log likelihood curvature

Normalize the probability derivatives by the shorter tail. Each remaining
coefficient is continuous in a neighborhood of every positive scale.

## Deviations

The directions are fixed. The common bound is local in the true parameter.
-/

@[expose] public section

open Real Set Filter Topology
namespace Asymptotics.TukeyLambdaRegular.Seam

variable {p : V} {u E : ℝ}

theorem ratio_ac_bound (p v : V) (hu : u ∈ Ioo (0 : ℝ) 1)
    (he : 1 ≤ E) (hl : |log u| + |log (1 - u)| ≤ E) :
    |ratioA p v u| ≤ (|v 1 / p 1| + |v 2|) * E ∧
    |ratioC p v u| ≤ (|v 1 / p 1| * |p 2 - 1| + |v 2| * (1 + |p 2 - 1|)) *
      E / min u (1 - u) := by
  have hm : 0 < min u (1 - u) := lt_min hu.1 (sub_pos.mpr hu.2)
  have hE : 0 < E := zero_lt_one.trans_le he
  constructor
  · apply (abs_add_le _ _).trans
    rw [abs_mul, add_mul]
    exact add_le_add (le_mul_of_one_le_right (abs_nonneg _) he)
      (mul_le_mul_of_nonneg_left ((slope_log_bound hu _).trans hl) (abs_nonneg _))
  · unfold ratioC ratioB
    apply (abs_add_le _ _).trans
    rw [abs_mul, abs_mul]
    calc
      _ ≤ |v 1 / p 1| * (|p 2 - 1| / min u (1 - u)) +
          |v 2| * ((1 + |p 2-1| * (|log u| + |log (1 - u)|)) / min u (1 - u)) :=
        add_le_add (mul_le_mul_of_nonneg_left (slope_prob_bound hu _) (abs_nonneg _))
          (mul_le_mul_of_nonneg_left (slope_lu_bound hu _) (abs_nonneg _))
      _ ≤ |v 1 / p 1| * (|p 2 - 1| * E / min u (1 - u)) +
          |v 2| * ((E + |p 2-1| * E) / min u (1 - u)) := by
        have h := le_mul_of_one_le_right (abs_nonneg (p 2 - 1)) he
        gcongr
      _ = _ := by ring

theorem ratio_aa_bound (p v w : V) (hu : u ∈ Ioo (0 : ℝ) 1)
    (he : 1 ≤ E) (hl : |log u| + |log (1 - u)| ≤ E) :
    |ratioAA p v w u| ≤ (|(v 1 * w 2 + w 1 * v 2) / p 1| + |v 2 * w 2|) * E^2 := by
  unfold ratioAA
  apply (abs_add_le _ _).trans
  rw [abs_mul, abs_mul (v 2 * w 2), add_mul]
  have hE := le_self_pow₀ he (by decide : (2 : ℕ) ≠ 0)
  exact add_le_add
    (mul_le_mul_of_nonneg_left (((slope_log_bound hu _).trans hl).trans hE) (abs_nonneg _))
    (mul_le_mul_of_nonneg_left ((slope_ll_bound hu _).trans
      (pow_le_pow_left₀ (by positivity) hl 2)) (abs_nonneg _))

end Asymptotics.TukeyLambdaRegular.Seam
