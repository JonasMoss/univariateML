module

public import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
public import Mathlib.Analysis.SpecialFunctions.JapaneseBracket
public import Mathlib.MeasureTheory.Measure.Haar.NormedSpace
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Pearson type IV

The shape kernel uses the sign convention exp(-ν arctan z). Normalization
is proved on the full proper shape domain. The fit with both location and
scale free restricts a free m to m ≥ 1. The submodel m = 1 is admissible
in that fit.

## Deviations

The normalizing constant is the real integral of the kernel. No numerical
complex-gamma evaluation is used or certified. Collapse results give
sufficient conditions for nonattainment, with no claim about equality faces.
-/

@[expose] public section

open MeasureTheory Real Set

namespace UnivariateML.PearsonIV

noncomputable section

def tilt (m ν z : ℝ) := -log (1 + z ^ 2) * m - arctan z * ν

def kernel (m ν z : ℝ) := exp (tilt m ν z)

def normalizer (m ν : ℝ) := ∫ z : ℝ, kernel m ν z

def logDensity (μ σ m ν x : ℝ) :=
  tilt m ν ((x - μ) / σ) - (log σ + log (normalizer m ν))

def logLik {n : ℕ} (x : Fin n → ℝ) (μ σ m ν : ℝ) :=
  ∑ i, logDensity μ σ m ν (x i)

theorem tilt_eq (m ν z : ℝ) :
    kernel m ν z = (1 + z ^ 2) ^ (-m) * exp (-(arctan z * ν)) := by
  rw [kernel, tilt, sub_eq_add_neg, exp_add, Real.rpow_def_of_pos (by positivity),
    mul_neg, neg_mul]

theorem arctan_mul_bound (z ν : ℝ) : |arctan z * ν| ≤ π / 2 * |ν| := by
  rw [abs_mul]
  exact mul_le_mul_of_nonneg_right (abs_lt.mpr (arctan_mem_Ioo z)).le (abs_nonneg _)

theorem kernel_continuous (m ν : ℝ) : Continuous (kernel m ν) := by
  unfold kernel tilt
  fun_prop (disch := intro x; positivity)

theorem kernel_integrable {m : ℝ} (hm : 1 / 2 < m) (ν : ℝ) :
    Integrable (kernel m ν) := by
  have hi : Integrable (fun z : ℝ ↦ (1 + z ^ 2) ^ (-m)) := by
    have h := integrable_rpow_neg_one_add_norm_sq (μ := (volume : Measure ℝ))
      (r := 2 * m) (by simp; linarith)
    simpa only [Real.norm_eq_abs, sq_abs, show -(2 * m) / 2 = -m by ring] using h
  refine (hi.mul_const (exp (π / 2 * |ν|))).mono'
    (kernel_continuous m ν).aestronglyMeasurable (ae_of_all _ fun z ↦ ?_)
  rw [Real.norm_eq_abs, abs_of_pos (show 0 < kernel m ν z from exp_pos _), tilt_eq]
  exact mul_le_mul_of_nonneg_left
    (Real.exp_le_exp.mpr ((neg_le_abs _).trans (arctan_mul_bound z ν))) (by positivity)

theorem normalizer_pos {m : ℝ} (hm : 1 / 2 < m) (ν : ℝ) : 0 < normalizer m ν :=
  integral_pos_of_integrable_nonneg_ne_zero (kernel_continuous m ν) (kernel_integrable hm ν)
    (fun _ ↦ (exp_pos _).le) (x := 0) (exp_pos _).ne'

theorem density_eq {μ σ m ν : ℝ} (hs : 0 < σ) (hm : 1 / 2 < m) (x : ℝ) :
    exp (logDensity μ σ m ν x) =
      kernel m ν ((x - μ) / σ) / (σ * normalizer m ν) := by
  rw [logDensity, exp_sub, exp_add, exp_log hs, exp_log (normalizer_pos hm ν)]
  rfl

theorem normalized (μ : ℝ) {σ m : ℝ} (hs : 0 < σ) (hm : 1 / 2 < m) (ν : ℝ) :
    (∫⁻ x : ℝ, ENNReal.ofReal (exp (logDensity μ σ m ν x))) = 1 := by
  have hi : Integrable (fun x ↦ exp (logDensity μ σ m ν x)) := by
    simp_rw [density_eq hs hm]
    exact (((kernel_integrable hm ν).comp_div hs.ne').comp_sub_right μ).div_const _
  rw [← ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ fun _ ↦ (exp_pos _).le)]
  simp_rw [density_eq hs hm]
  rw [integral_div, integral_sub_right_eq_self (μ := volume)
      (fun x : ℝ ↦ kernel m ν (x / σ)) μ, Measure.integral_comp_div (kernel m ν),
    abs_of_pos hs, smul_eq_mul]
  exact (congrArg ENNReal.ofReal (div_self (mul_pos hs (normalizer_pos hm ν)).ne')).trans
    ENNReal.ofReal_one

theorem cauchy_normalizer : normalizer 1 0 = π := by
  unfold normalizer
  simp_rw [tilt_eq, mul_zero, neg_zero, exp_zero, mul_one, Real.rpow_neg_one]
  exact integral_univ_inv_one_add_sq

theorem cauchy_logDensity (μ : ℝ) {σ : ℝ} (hs : 0 < σ) (x : ℝ) :
    logDensity μ σ 1 0 x = log σ - log π - log ((x - μ)^2 + σ^2) := by
  have h : 1 + ((x - μ) / σ) ^ 2 = ((x - μ)^2 + σ^2) / σ^2 := by
    field_simp
    ring
  rw [logDensity, cauchy_normalizer, tilt, h, log_div (by positivity) (by positivity), log_pow]
  push_cast
  ring

private theorem log_collapse (x μ : ℝ) {t : ℝ} (ht : 0 ≤ t) :
    log (1 + ((x - μ) / exp (-t)) ^ 2) ≤
      log (1 + (x - μ) ^ 2) + (if x = μ then 0 else 1) * (2 * t) := by
  by_cases hx : x = μ
  · simp [hx]
  rw [ite_eq_right hx, one_mul, ← log_exp (2 * t), ← log_mul (by positivity) (by positivity)]
  apply Real.log_le_log (by positivity)
  rw [exp_neg, div_inv_eq_mul, mul_pow, two_mul, Real.exp_add, ← sq]
  nlinarith [Real.one_le_exp ht]

/-- Each observation away from the collapsing center costs at most 2mt
in log likelihood, up to a constant independent of t. -/
theorem collapse_bound {n : ℕ} (x : Fin n → ℝ) (μ ν : ℝ) {m : ℝ} (hm : 1 / 2 < m) :
    ∃ C : ℝ, ∀ t : ℝ, 0 ≤ t →
      (n - 2 * m * (Finset.univ.filter fun i ↦ x i ≠ μ).card) * t - C ≤
        logLik x μ (exp (-t)) m ν := by
  let cost (i : Fin n) := log (1 + (x i - μ) ^ 2) * m + π / 2 * |ν| + log (normalizer m ν)
  refine ⟨∑ i, cost i, fun t ht ↦ ?_⟩
  have h (i : Fin n) :
      t - (if x i ≠ μ then (1 : ℝ) else 0) * (2 * m * t) - cost i ≤
        logDensity μ (exp (-t)) m ν (x i) := by
    have h₁ := mul_le_mul_of_nonneg_right (log_collapse (x i) μ ht) (show 0 ≤ m by linarith)
    have h₂ := (le_abs_self _).trans (arctan_mul_bound ((x i - μ) / exp (-t)) ν)
    rw [logDensity, tilt, log_exp]
    dsimp [cost]
    by_cases hx : x i = μ <;> simp only [hx, not_true_eq_false, ite_false,
      ite_true, not_false_eq_true] at h₁ h₂ ⊢ <;> linarith
  have hh := Finset.sum_le_sum (s := Finset.univ) (fun i _ ↦ h i)
  rw [Finset.sum_sub_distrib, Finset.sum_sub_distrib, ← Finset.sum_mul,
    Finset.sum_boole, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] at hh
  unfold logLik
  convert hh using 1
  ring

theorem scale_unbounded {n : ℕ} (x : Fin n → ℝ) (μ ν : ℝ) {m : ℝ} (hm : 1 / 2 < m)
    (htie : 2 * m * (Finset.univ.filter fun i ↦ x i ≠ μ).card < n) (B : ℝ) :
    ∃ σ : ℝ, 0 < σ ∧ B < logLik x μ σ m ν := by
  obtain ⟨C, hC⟩ := collapse_bound x μ ν hm
  let d := n - 2 * m * (Finset.univ.filter fun i ↦ x i ≠ μ).card
  have hd : 0 < d := sub_pos.mpr htie
  obtain ⟨t, ht⟩ := exists_gt (max 0 ((B + C) / d))
  refine ⟨exp (-t), exp_pos _, lt_of_lt_of_le ?_ (hC t ((le_max_left _ _).trans ht.le))⟩
  have h := (div_lt_iff₀ hd).mp ((le_max_right _ _).trans_lt ht)
  change B < d * t - C
  linarith

/-- A strict majority at one point rules out every global fit, even
with the implemented m ≥ 1 restriction. This works with any fixed skew. -/
theorem majority_no_max {n : ℕ} (x : Fin n → ℝ) {a : ℝ}
    (htie : 2 * (Finset.univ.filter fun i ↦ x i ≠ a).card < n) (ν : ℝ) :
    ¬ ∃ B : ℝ, ∀ μ σ m : ℝ, 0 < σ → 1 ≤ m → logLik x μ σ m ν ≤ B := by
  rintro ⟨B, hB⟩
  obtain ⟨σ, hs, h⟩ := scale_unbounded x a ν (m := 1) (by norm_num)
    (by rw [mul_one]; exact_mod_cast htie) B
  exact h.not_ge (hB a σ 1 hs le_rfl)

open Filter Topology

/-- With both shapes and the positive scale held, the location likelihood
vanishes at both ends of the real line. -/
theorem location_escape {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {σ m : ℝ}
    (hs : 0 < σ) (hm : 1 / 2 < m) (ν : ℝ) :
    Tendsto (fun μ ↦ logLik x μ σ m ν) (cocompact ℝ) atBot := by
  let i : Fin n := ⟨0, hn⟩
  let c := π / 2 * |ν| - (log σ + log (normalizer m ν))
  let g (j : Fin n) (μ : ℝ) := m * log (1 + ((x j - μ) / σ) ^ 2)
  have hpos : 0 < m := by linarith
  have hb (μ : ℝ) : logLik x μ σ m ν ≤ n * c + -(g i μ) := by
    have h (j : Fin n) : logDensity μ σ m ν (x j) ≤ c - g j μ := by
      have hu := (neg_le_abs _).trans (arctan_mul_bound ((x j - μ) / σ) ν)
      unfold logDensity tilt c g
      linarith
    apply (Finset.sum_le_sum (s := Finset.univ) (fun j _ ↦ h j)).trans
    rw [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
      nsmul_eq_mul, sub_eq_add_neg]
    apply add_le_add le_rfl
    exact neg_le_neg (Finset.single_le_sum (f := fun j ↦ g j μ) (fun j _ ↦
      mul_nonneg hpos.le (log_nonneg (le_add_of_nonneg_right (sq_nonneg _))))
      (Finset.mem_univ i))
  have hd : Tendsto (fun μ : ℝ ↦ x i - μ) atTop atBot :=
    tendsto_atBot_add_const_left _ _ tendsto_neg_atTop_atBot
  have hu : Tendsto (fun μ : ℝ ↦ x i - μ) atBot atTop :=
    tendsto_atTop_add_const_left _ _ tendsto_neg_atBot_atTop
  have ha : Tendsto (fun μ : ℝ ↦ |x i - μ|) (cocompact ℝ) atTop := by
    rw [cocompact_eq_atBot_atTop]
    exact (tendsto_abs_atTop_atTop.comp hu).sup (tendsto_abs_atBot_atTop.comp hd)
  have hq : Tendsto (fun μ : ℝ ↦ ((x i - μ) / σ) ^ 2) (cocompact ℝ) atTop := by
    simpa only [Function.comp_def, div_pow, sq_abs] using
      (tendsto_pow_atTop (by decide : 2 ≠ 0)).comp (ha.atTop_div_const hs)
  have hg : Tendsto (g i) (cocompact ℝ) atTop :=
    (tendsto_log_atTop.comp (tendsto_atTop_add_const_left _ _ hq)).const_mul_atTop hpos
  exact tendsto_atBot_mono hb (tendsto_atBot_add_const_left _ _ (tendsto_neg_atTop_atBot.comp hg))

theorem location_attained {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {σ m : ℝ}
    (hs : 0 < σ) (hm : 1 / 2 < m) (ν : ℝ) :
    ∃ μ, IsMaxOn (fun a ↦ logLik x a σ m ν) univ μ := by
  have hc : Continuous (fun a ↦ logLik x a σ m ν) := by
    apply continuous_finsetSum
    intro i _
    unfold logDensity tilt
    fun_prop (disch := intro a; positivity)
  obtain ⟨a, ha⟩ := hc.exists_forall_ge (location_escape hn x hs hm ν)
  exact ⟨a, fun b _ ↦ ha b⟩

end

end UnivariateML.PearsonIV
