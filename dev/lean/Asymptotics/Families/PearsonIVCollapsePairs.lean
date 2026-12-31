module

public import Asymptotics.Families.PearsonIVCollapseSigns
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Pair comparisons for a Pearson IV half tie

At power one pair each observation away from the tie with one copy
of the tied value. The cotangent of the angular difference converts
the paired likelihood to a one-point tilt and a signed correction.

## Deviations

The strict skew test assumes the tied value is an extreme in the
direction of the skew parameter. At zero skew the paired identity
also detects exact equality.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

namespace Collapse

variable {n : ℕ} {x : Fin n → ℝ} {ν t μ σ y a b : ℝ}

private theorem angular_difference (hb : b < a) :
    arctan ((1 + a * b) / (a - b)) = π / 2 - (arctan a - arctan b) := by
  apply arctan_eq_of_tan_eq
  · rw [tan_pi_div_two_sub, tan_sub' ⟨cos_ne_zero_iff.mp (cos_arctan_pos _).ne',
      cos_ne_zero_iff.mp (cos_arctan_pos _).ne'⟩, tan_arctan, tan_arctan, inv_div]
  exact ⟨by linarith [(arctan_mem_Ioo a).2, (arctan_mem_Ioo b).1],
    by linarith [arctan_strictMono hb]⟩

def cotDifference (t y μ σ : ℝ) := (σ ^ 2 + (t - μ) * (y - μ)) / (σ * (t - y))

private theorem angle_identity (hy : y ≠ t) (hs : 0 < σ) :
    arctan (cotDifference t y μ σ) =
      -angle (y - t) - arctan ((t - μ) / σ) + arctan ((y - μ) / σ) := by
  let a := (t - μ) / σ
  let b := (y - μ) / σ
  have hne := sub_ne_zero.mpr hy.symm
  have he : cotDifference t y μ σ = (1 + a * b) / (a - b) := by
    unfold cotDifference a b
    rw [← sub_div, sub_sub_sub_cancel_right]
    field_simp
  rw [he]
  change _ = -angle (y - t) - arctan a + arctan b
  rcases lt_or_gt_of_ne hy with h|h
  · have hab : b < a := div_lt_div_of_pos_right (sub_lt_sub_right h _) hs
    rw [angular_difference hab, angle, ite_eq_right (sub_neg.mpr h).not_gt]
    ring
  have hab : a < b := div_lt_div_of_pos_right (sub_lt_sub_right h _) hs
  rw [show (1 + a * b) / (a - b) = -((1 + b * a) / (b - a)) by rw [← div_neg, neg_sub, mul_comm b],
    arctan_neg, angular_difference hab, angle, ite_eq_left (sub_pos.mpr h)]
  ring

private theorem quadratic_identity (hy : y ≠ t) (hs : 0 < σ) :
    log (1 + ((t - μ) / σ) ^ 2) + log (1 + ((y - μ) / σ) ^ 2) + 2 * log σ =
      log ((y - t) ^ 2) + log (1 + (cotDifference t y μ σ) ^ 2) := by
  have hne := sub_ne_zero.mpr hy
  have hne' := sub_ne_zero.mpr hy.symm
  rw [show 2 * log σ = log (σ ^ 2) by rw [log_pow, Nat.cast_ofNat],
    ← log_mul (by positivity) (by positivity),
    ← log_mul (by positivity) (by positivity), ← log_mul (by positivity) (by positivity)]
  congr 1
  unfold cotDifference
  rw [show t - y = -(y - t) by ring]
  field_simp
  ring

theorem pair_identity (hy : y ≠ t) (hs : 0 < σ) (μ ν : ℝ) :
    logDensity μ σ 1 ν t + logDensity μ σ 1 ν y +
      2 * ν * (arctan ((y - μ) / σ) - angle (y - t)) =
    central 1 ν (cotDifference t y μ σ) + remainder t (ν / 2) 1 ν y t 0 := by
  have he := quadratic_identity (μ := μ) hy hs
  unfold logDensity central remainder tilt
  rw [ite_eq_left hy, neg_sq, arctan_neg, angle_identity hy hs, zero_div, arctan_zero]
  rw [log_pow (y - t), Nat.cast_ofNat] at he
  norm_num
  linarith

theorem pair_strict (hn : ν * (y - t) < 0) (hs : 0 < σ) (μ : ℝ) :
    logDensity μ σ 1 ν t + logDensity μ σ 1 ν y <
    central 1 ν (ν / 2) + remainder t (ν / 2) 1 ν y t 0 := by
  have hy : y ≠ t := fun h ↦ by simp [h] at hn
  have hv : 0 < ν * (arctan ((y - μ) / σ) - angle (y - t)) := by
    rcases mul_neg_iff.mp hn with ⟨h1, h2⟩|⟨h1, h2⟩
    · rw [angle, ite_eq_right h2.not_gt]
      exact mul_pos h1 (sub_pos.mpr (arctan_mem_Ioo _).1)
    rw [angle, ite_eq_left h2]
    exact mul_pos_of_neg_of_neg h1 (sub_neg.mpr (arctan_mem_Ioo _).2)
  have hc := central_max (m := 1) (by norm_num) ν (cotDifference t y μ σ)
  rw [mul_one] at hc
  linarith [pair_identity hy hs μ ν]

theorem pair_symmetric (hy : y ≠ t) (hs : 0 < σ) (μ : ℝ) :
    logDensity μ σ 1 0 t + logDensity μ σ 1 0 y ≤
      central 1 0 0 + remainder t 0 1 0 y t 0 ∧
    (logDensity μ σ 1 0 t + logDensity μ σ 1 0 y =
      central 1 0 0 + remainder t 0 1 0 y t 0 ↔ σ ^ 2 + (t - μ) * (y - μ) = 0) := by
  have he := pair_identity hy hs μ 0
  simp only [zero_div, mul_zero, zero_mul, add_zero] at he
  have hc := central_max (m := 1) (by norm_num) 0 (cotDifference t y μ σ)
  rw [zero_div] at hc
  rw [he]
  refine ⟨add_le_add_left hc _, ?_⟩
  rw [add_left_inj]
  constructor
  · intro hh
    have hz : cotDifference t y μ σ = 0 := by
      by_contra h
      have hl := log_pos (lt_add_of_pos_right (1: ℝ) (sq_pos_of_ne_zero h))
      simp only [central, tilt, neg_sq, neg_zero, zero_pow, ne_eq, OfNat.ofNat_ne_zero,
        not_false_eq_true, add_zero, log_one, mul_zero, mul_one] at hh
      linarith
    exact (div_eq_zero_iff.mp hz).resolve_right (mul_ne_zero hs.ne' (sub_ne_zero.mpr hy.symm))
  intro hh
  simp [cotDifference, hh]

def off (x : Fin n → ℝ) (t : ℝ) := Finset.univ.filter fun i ↦ x i ≠ t

theorem sum_pairs (he : margin x t 1 = 0) (f : ℝ → ℝ) :
    (∑ i, f (x i)) = ∑ i ∈ off x t, (f t + f (x i)) := by
  have h0 : (n: ℝ) = 2 * (off x t).card := by
    unfold margin at he
    unfold off
    linarith
  have hs : (∑ i, (f (x i) - f t)) = ∑ i ∈ off x t, (f (x i) - f t) := by
    unfold off
    rw [Finset.sum_filter]
    refine Finset.sum_congr rfl fun i _ ↦ ?_
    by_cases hi : x i = t <;> simp [hi]
  rw [Finset.sum_sub_distrib, Finset.sum_sub_distrib, Finset.sum_const, Finset.sum_const,
    Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, nsmul_eq_mul, h0] at hs
  rw [Finset.sum_add_distrib, Finset.sum_const, nsmul_eq_mul]
  linarith

theorem pair_face (he : margin x t 1 = 0) (ν h : ℝ) :
    face x t h 1 ν = ∑ i ∈ off x t, (central 1 ν h + remainder t h 1 ν (x i) t 0) := by
  have h' := sum_pairs he (fun y ↦ remainder t h 1 ν y t 0)
  simpa only [face, smoothPart, show remainder t h 1 ν t t 0 = central 1 ν h by
    simp [remainder]] using h'

theorem extreme_strict (hn : 0 < n) (he : margin x t 1 = 0) (hv : ν ≠ 0)
    (hsign : ∀ i, ν * (x i - t) ≤ 0) (μ : ℝ) (hs : 0 < σ) :
    logLik x μ σ 1 ν < face x t (ν / 2) 1 ν := by
  obtain ⟨j, hj⟩ := off_center hn he
  rw [logLik, sum_pairs he (logDensity μ σ 1 ν), pair_face he]
  apply Finset.sum_lt_sum_of_nonempty ⟨j, Finset.mem_filter.mpr ⟨Finset.mem_univ _, hj⟩⟩
  intro i hi
  exact pair_strict ((hsign i).lt_of_ne
    (mul_ne_zero hv (sub_ne_zero.mpr (Finset.mem_filter.mp hi).2))) hs μ

theorem extreme_no_max (hn : 0 < n) (he : margin x t 1 = 0) (hv : ν ≠ 0)
    (hsign : ∀ i, ν * (x i - t) ≤ 0) :
    ¬ ∃ μ σ : ℝ, 0 < σ ∧ ∀ b u : ℝ, 0 < u → logLik x b u 1 ν ≤ logLik x μ σ 1 ν := by
  intro h
  obtain ⟨_, μ, σ, hs, hh⟩ := (location_scale_iff hn x ν (by norm_num : (1: ℝ) / 2 < 1)).mp h
  have hle := hh t he
  rw [mul_one] at hle
  exact (extreme_strict hn he hv hsign μ hs).not_ge hle

end Collapse

end
end Asymptotics.PearsonIV.Mixed
end
