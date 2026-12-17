module

public import Asymptotics.Families.LeftEMGEdgeKernel
public import Asymptotics.Families.SkewStudentClosure
import all UnivariateML.Family.StudentSkew

set_option linter.style.header false

/-! # Identifying a Student smoothing trial from the scores of distant marks

With selection degrees of freedom ν, subtracting the common term
−(ν + 1) log x from the log score leaves a constant plus ν log a.
This identifies the width a. On positive arguments the density decreases
and the CDF strictly increases, so one remaining score identifies the
displacement. At zero inverse degrees of freedom the Gaussian proof applies.

## Deviations

Identification compares trials at the same fixed limiting degrees of freedom.
-/

@[expose] public section

open Real Filter Topology

namespace Asymptotics.SkewTHalfKernel
open UnivariateML.StudentSkew UnivariateML.TDist
open SkewStudentCDF (cdfInv density_mass)

noncomputable def score (ν z : ℝ) := density 0 ν 1 z / studentCDF ν z

variable {ν : ℝ}

theorem score_pos (hν : 0 < ν) (z : ℝ) : 0 < score ν z :=
  div_pos (exp_pos _) (cdf_pos hν _)

theorem score_strictAnti (hν : 0 < ν) {x y : ℝ} (hx : 0 ≤ x) (hxy : x < y) :
    score ν y < score ν x := by
  have hd : density 0 ν 1 y ≤ density 0 ν 1 x := by
    simp only [density, sub_zero, log_one, one_pow, mul_one, exp_le_exp]
    apply sub_le_sub_left
    apply mul_le_mul_of_nonneg_left _ (by positivity)
    apply log_le_log (by positivity)
    exact add_le_add le_rfl (div_le_div_of_nonneg_right
      (pow_le_pow_left₀ hx hxy.le 2) hν.le)
  exact (div_le_div_of_nonneg_right hd (cdf_pos hν y).le).trans_lt
    (div_lt_div_of_pos_left (exp_pos _) (cdf_pos hν x) (cdf_strictMono hν hxy))

theorem log_score_limit (hν : 0 < ν) (d : ℝ) {a : ℝ} (ha : 0 < a) :
    Tendsto (fun x : ℝ ↦ log (score ν ((x - d) / a) / a) + (ν + 1) * log x) atTop
      (𝓝 (logNormalizer ν + (ν + 1) / 2 * log ν + ν * log a)) := by
  have harg : Tendsto (fun x : ℝ ↦ (x - d) / a) atTop atTop := by
    refine tendsto_atTop.2 fun b ↦ ?_
    filter_upwards [eventually_ge_atTop (b * a + d)] with x hx
    exact (le_div_iff₀ ha).mpr (by linarith)
  have hlog := (continuousAt_log one_ne_zero).tendsto.comp ((cdf_atTop hν).comp harg)
  have hinv : Tendsto (fun x : ℝ ↦ x⁻¹) atTop (𝓝 0) := tendsto_inv_atTop_zero
  have hscale : Tendsto (fun x : ℝ ↦ log ((1 + ((x - d) / a)^2 / ν) / x^2)) atTop
      (𝓝 (log ((1 / a)^2 / ν))) := by
    apply Tendsto.log _ (by positivity)
    have h := (hinv.pow 2).add ((((hinv.const_mul d).const_sub 1).div_const a).pow 2 |>.div_const ν)
    simp only [zero_pow (by decide : 2 ≠ 0), mul_zero, sub_zero, zero_add] at h
    apply h.congr'
    filter_upwards [eventually_gt_atTop (0 : ℝ)] with x hx
    field_simp
  have h := (((hscale.const_mul ((ν + 1) / 2)).const_sub (logNormalizer ν)).sub hlog).sub_const
    (log a)
  rw [log_div (by positivity) hν.ne', log_pow, log_div one_ne_zero ha.ne', log_one] at h
  push_cast at h
  convert h.congr' ?_ using 2
  · ring
  filter_upwards [eventually_gt_atTop (0 : ℝ)] with x hx
  simp only [Function.comp_apply]
  rw [log_div (score_pos hν _).ne' ha.ne', score,
    log_div (student_positive ν _).ne' (cdf_pos hν _).ne',
    log_div (by positivity) (by positivity : x^2 ≠ 0), log_pow]
  simp only [density, sub_zero, log_one, one_pow, mul_one, log_exp]
  push_cast
  ring

theorem identifies (hν : 0 < ν) {d e a b : ℝ} (ha : 0 < a) (hb : 0 < b)
    (u : ℕ → ℝ) (hu : Tendsto u atTop atTop)
    (he : ∀ᶠ n in atTop, score ν ((u n - d) / a) / a = score ν ((u n - e) / b) / b) :
    d = e ∧ a = b := by
  have h := tendsto_nhds_unique_of_eventuallyEq ((log_score_limit hν d ha).comp hu)
    ((log_score_limit hν e hb).comp hu)
    (he.mono fun n hn ↦ congrArg (fun z ↦ log z + (ν + 1) * log (u n)) hn)
  have hab := log_injOn_pos ha hb (mul_left_cancel₀ hν.ne' (add_left_cancel h))
  subst b
  obtain ⟨n, hn, hd, he'⟩ := (he.and ((hu.eventually (eventually_ge_atTop d)).and
    (hu.eventually (eventually_ge_atTop e)))).exists
  have hs := (div_left_inj₀ ha.ne').mp hn
  have hxy : (u n - d) / a = (u n - e) / a := by
    rcases lt_trichotomy ((u n - d) / a) ((u n - e) / a) with hlt | heq | hgt
    · exact False.elim ((score_strictAnti hν (div_nonneg (sub_nonneg.mpr hd) ha.le) hlt).ne hs.symm)
    · exact heq
    · exact False.elim ((score_strictAnti hν (div_nonneg (sub_nonneg.mpr he') ha.le) hgt).ne hs)
  exact ⟨sub_right_injective ((div_left_inj₀ ha.ne').mp hxy), rfl⟩

noncomputable def student (hν : 0 < ν) : SmoothingUnique.Penalty where
  loss z := -log (studentCDF ν z)
  score := score ν
  derivative z := by
    have h := cdf_hasDerivAt hν z
    rw [density_mass hν, div_one] at h
    exact (h.log (cdf_pos hν z).ne').neg
  positive := score_pos hν
  decreasing := by exact fun x y hxy ↦ neg_le_neg (log_le_log (cdf_pos hν x)
      ((cdf_strictMono hν).monotone hxy))
  identifies := identifies hν

noncomputable def kernel {t : ℝ} (ht : 0 ≤ t) : SmoothingUnique.Penalty :=
  if t = 0 then LeftEMGEdgeKernel.gaussian
  else student (show 0 < t⁻¹ + 1 from add_pos_of_nonneg_of_pos (inv_nonneg.mpr ht) one_pos)

theorem kernel_loss {t : ℝ} (ht : 0 ≤ t) (z : ℝ) : (kernel ht).loss z = -log (cdfInv t z) := by
  by_cases h : t = 0 <;> simp only [kernel, cdfInv, h, ↓reduceIte] <;> rfl

end Asymptotics.SkewTHalfKernel
