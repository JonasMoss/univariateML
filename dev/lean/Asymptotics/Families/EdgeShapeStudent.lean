module

public import Asymptotics.Families.EdgeShapeKernel
import Asymptotics.Families.BroadCenter
import Mathlib.Analysis.Calculus.DSlope
import Mathlib.Analysis.Convex.SpecificFunctions.Basic

set_option linter.style.header false

/-! # The Student kernel up to the Gaussian endpoint

The divided difference of the logarithm at one removes the singularity
of the reciprocal shape coordinate at zero. Bernoulli's inequality gives
one integrable envelope throughout the closed parameter interval.

## Deviations

The fitted shapes here are at least two. The peak identity at finite
shape holds for every positive degree of freedom.
-/

public section

open Real Set Filter Topology MeasureTheory

namespace Asymptotics.ThinEdge

private theorem studentK_eq (t y : ℝ) :
    studentK t y = exp (-((1 + t) * y ^ 2 / 2 * dslope log 1 (1 + y ^ 2 * t))) := by
  by_cases ht : t = 0
  · simp [studentK, ht, dslope_same, Real.deriv_log]
  have he := sub_smul_dslope log 1 (1 + y ^ 2 * t)
  rw [add_sub_cancel_left, smul_eq_mul, log_one, sub_zero] at he
  rw [studentK, ite_eq_right ht, stuPhi, div_inv_eq_mul, ← he]
  congr 2
  field_simp

theorem studentK_cont : ContinuousOn (Function.uncurry studentK) (Ici 0 ×ˢ univ) := by
  have hlog : ContinuousOn (dslope log 1) (Ioi 0) :=
    (continuousOn_dslope (Ioi_mem_nhds one_pos)).mpr
      ⟨continuousOn_log.mono (fun _ hx ↦ ne_of_gt hx), differentiableAt_log one_ne_zero⟩
  have hd : ContinuousOn (fun z : ℝ × ℝ ↦ dslope log 1 (1 + z.2 ^ 2 * z.1))
      (Ici 0 ×ˢ univ) := by
    refine hlog.comp (by fun_prop) ?_
    intro z hz
    exact add_pos_of_pos_of_nonneg one_pos (mul_nonneg (sq_nonneg _) hz.1)
  rw [show Function.uncurry studentK = fun z : ℝ × ℝ ↦
    exp (-((1 + z.1) * z.2 ^ 2 / 2 * dslope log 1 (1 + z.2 ^ 2 * z.1))) from
    funext fun z ↦ studentK_eq z.1 z.2]
  exact continuous_exp.comp_continuousOn
    ((((continuousOn_const.add continuousOn_fst).mul
      (continuousOn_snd.pow 2)).div_const 2).mul hd).neg

private theorem studentK_tail {t : ℝ} (ht : t ∈ Icc 0 (2 : ℝ)⁻¹) (y : ℝ) :
    studentK t y ≤ 1 / (1 + y ^ 2 / 2) := by
  rw [studentK]
  split_ifs with hz
  · rw [exp_neg, one_div]
    exact inv_anti₀ (by positivity) (by rw [add_comm]; exact add_one_le_exp _)
  have hp := lt_of_le_of_ne ht.1 (Ne.symm hz)
  have hν : 2 ≤ t⁻¹ := (le_inv_comm₀ two_pos hp).mpr ht.2
  have hb := one_add_mul_self_le_rpow_one_add
    (show -1 ≤ y ^ 2 / t⁻¹ by exact le_trans (neg_nonpos.mpr zero_le_one) (by positivity))
    (show 1 ≤ (t⁻¹ + 1) / 2 by linarith)
  rw [stuPhi, exp_neg, one_div, mul_comm ((t⁻¹ + 1) / 2), ← rpow_def_of_pos (by positivity)]
  apply inv_anti₀ (by positivity)
  refine le_trans ?_ hb
  rw [div_inv_eq_mul, show (t⁻¹ + 1) / 2 * (y ^ 2 * t) = y ^ 2 / 2 + y ^ 2 * t / 2 by
    field_simp]
  gcongr
  exact le_add_of_nonneg_right (by positivity)

theorem student_shape_kernel : ShapeKernel studentK 2 := by
  have hc : ContinuousOn (Function.uncurry studentK) (Icc 0 (2 : ℝ)⁻¹ ×ˢ Ici 0) :=
    studentK_cont.mono fun _ hz ↦ ⟨hz.1.1, mem_univ _⟩
  refine ⟨two_pos, ?_, ?_, ?_, hc.upperSemicontinuousOn, fun _ ht _ hy _ ↦ hc _ ⟨ht, hy⟩,
    1, one_pos, fun _ ht y _ ↦ studentK_tail ht y⟩
  · intro t _
    simp [studentK_eq]
  · intro t _ y _
    rw [studentK_eq]
    exact (exp_pos _).le
  · intro t ht x hx y hy hxy
    rcases ht.1.eq_or_lt with he | hp
    · subst t
      simp only [studentK, ite_true, exp_le_exp, neg_le_neg_iff]
      exact div_le_div_of_nonneg_right (pow_le_pow_left₀ hx hxy 2) two_pos.le
    · simp only [studentK, ite_eq_right hp.ne', exp_le_exp, neg_le_neg_iff]
      simpa only [div_one, stuPhi] using student_mono (inv_pos.mpr hp) one_pos hx hy hxy

theorem student_shape_peak {u : ℝ} (hu : 0 < u) :
    shapePeak studentK u⁻¹ = studentScale u := by
  simp only [shapePeak, studentK, ite_eq_right (inv_pos.mpr hu).ne', inv_inv, student_inv_mass hu]

end Asymptotics.ThinEdge
