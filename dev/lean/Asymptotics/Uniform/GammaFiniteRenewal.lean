module

public import Asymptotics.Uniform.GammaFiniteLaw
public import Asymptotics.Uniform.GammaFiniteKernel
import Asymptotics.Basic.LaplaceDetermination
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.MeasureTheory.Integral.ExpDecay
import Mathlib.MeasureTheory.Integral.IntervalIntegral.FundThmCalculus
import Mathlib.MeasureTheory.Measure.Lebesgue.EqHaar
import Mathlib.Tactic

set_option linter.style.header false

/-! # The renewal equation for the log ratio volume

Let `K = refVolume n` be the volume of `{W ≤ w}` modulo translation, for `n ≥ 2`. With
`r = kernelDeriv n`, put `G w = (n - 1) / 2 K w + ∫ r x K (w - x) dx` over `x > 0`.

* `hasDerivAt_refVolume`: `K` is differentiable on `(0, ∞)` and `w K' w = G w`.
* `refVolume_pos`, `continuous_refVolume`, `continuous_renewal`: regularity.

This is equation (1) of Step 4 of `dev/research/uniform-wilks/gamma-finite.md`, multiplied by `K`.

## Deviations

* The chapter starts from the density and its convolution equation. Here the integrated equation is
  proved directly: the measures `w K (dw)` and `G w dw` have the same Laplace transform. That `K`
  has a density is a consequence.
-/

public section

open Filter Set MeasureTheory ProbabilityTheory Topology UnivariateML.Gamma
open scoped ENNReal

namespace Asymptotics.Uniform.GammaCorner

variable {n : ℕ}

private noncomputable def ex (s w : ℝ) : ℝ≥0∞ := ENNReal.ofReal (Real.exp (-(s * w)))

private theorem measurable_ex (s : ℝ) : Measurable (ex s) := by
  unfold ex
  fun_prop

private theorem ex_add (s x y : ℝ) : ex s (x + y) = ex s x * ex s y := by
  rw [ex, ex, ex, ← ENNReal.ofReal_mul (Real.exp_pos _).le, ← Real.exp_add]
  congr 2
  ring

private noncomputable def lp (n : ℕ) (s : ℝ) : ℝ≥0∞ := ∫⁻ w, ex s w ∂refMeasure n

/-- The transform of the law of `W` and its first moment. -/
private theorem transform (hn : 2 ≤ n) {s : ℝ} (hs : 0 < s) : lp n s ≠ 0 ∧ lp n s ≠ ∞ ∧
    ∫⁻ w, ENNReal.ofReal w * ex s w ∂refMeasure n =
      lp n s * ENNReal.ofReal (scoreGap (s / n) - scoreGap s) := by
  have hn0 : 0 < n := by omega
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn0
  let p : Truth := ⟨(s / n, 1), div_pos hs hn', one_pos⟩
  have e : (n : ℝ) * p.1.1 = s := by
    change (n : ℝ) * (s / n) = s
    field_simp
  obtain ⟨C, h0, ht, hC⟩ := lintegral_logRatio hn0 p
  simp only [e] at hC
  have h1 := hC (fun _ ↦ 1) measurable_const
  have h2 := hC ENNReal.ofReal ENNReal.measurable_ofReal
  simp only [one_mul, lintegral_const, measure_univ, mul_one] at h1
  change 1 = C * lp n s at h1
  change _ = C * ∫⁻ w, ENNReal.ofReal w * ex s w ∂refMeasure n at h2
  have hL : lp n s = C⁻¹ := ENNReal.eq_inv_of_mul_eq_one_left ((mul_comm _ _).trans h1.symm)
  have h3 : ∫⁻ x, ENNReal.ofReal (logRatio x) ∂sampleLaw n p =
      ENNReal.ofReal (scoreGap (s / n) - scoreGap s) := by
    have h4 := integral_logRatio p hn0
    rw [e] at h4
    rw [← h4]
    refine (ofReal_integral_eq_lintegral_ofReal
      ((memLp_logRatio p hn0).integrable (by norm_num)) ?_).symm
    filter_upwards [ae_sample p hn] with x hx using hx.2.le
  rw [h3] at h2
  refine ⟨?_, ?_, ?_⟩
  · rw [hL]
    exact ENNReal.inv_ne_zero.mpr ht
  · rw [hL]
    exact ENNReal.inv_ne_top.mpr h0
  · rw [hL, h2, ← mul_assoc, ENNReal.inv_mul_cancel h0 ht, one_mul]

private noncomputable def renewalE (n : ℕ) (w : ℝ) : ℝ≥0∞ :=
  ENNReal.ofReal ((n - 1) / 2) * refMeasure n (Iic w) +
    ∫⁻ x in Ioi 0, ENNReal.ofReal (kernelDeriv n x) * refMeasure n (Iic (w - x))

private theorem measurable_Iic (n : ℕ) : Measurable fun w ↦ refMeasure n (Iic w) :=
  Monotone.measurable fun _ _ h ↦ measure_mono (Iic_subset_Iic.mpr h)

private theorem measurable_renewalE (n : ℕ) : Measurable (renewalE n) := by
  have h1 := measurable_Iic n
  have h2 := measurable_kernelDeriv n
  refine (h1.const_mul _).add (Measurable.lintegral_prod_right'
    (f := fun z : ℝ × ℝ ↦ ENNReal.ofReal (kernelDeriv n z.2) * refMeasure n (Iic (z.1 - z.2))) ?_)
  exact (ENNReal.measurable_ofReal.comp (h2.comp measurable_snd)).mul
    (h1.comp (measurable_fst.sub measurable_snd))

private theorem lintegral_ex {s : ℝ} (hs : 0 < s) (z : ℝ) :
    ∫⁻ w in Ici z, ex s w = ex s z * ENNReal.ofReal s⁻¹ := by
  have h1 : IntegrableOn (fun w ↦ Real.exp (-s * w)) (Ioi z) :=
    integrableOn_exp_mul_Ioi (neg_neg_of_pos hs) z
  rw [← restrict_Ioi_eq_restrict_Ici]
  simp only [ex, ← neg_mul]
  rw [← ofReal_integral_eq_lintegral_ofReal h1 (ae_of_all _ fun _ ↦ (Real.exp_pos _).le),
    integral_exp_mul_Ioi (neg_neg_of_pos hs), ← ENNReal.ofReal_mul (Real.exp_pos _).le]
  congr 1
  field_simp

private theorem transform_Iic {s : ℝ} (hs : 0 < s) :
    ∫⁻ w, ex s w * refMeasure n (Iic w) = lp n s * ENNReal.ofReal s⁻¹ := by
  have h1 (w : ℝ) : ex s w * refMeasure n (Iic w) =
      ∫⁻ z, {y : ℝ × ℝ | y.2 ≤ y.1}.indicator (fun y ↦ ex s y.1) (w, z) ∂refMeasure n := by
    have h2 (z : ℝ) : {y : ℝ × ℝ | y.2 ≤ y.1}.indicator (fun y ↦ ex s y.1) (w, z) =
        (Iic w).indicator (fun _ ↦ ex s w) z := rfl
    simp only [h2]
    rw [lintegral_indicator_const measurableSet_Iic]
  have hm : Measurable ({y : ℝ × ℝ | y.2 ≤ y.1}.indicator fun y ↦ ex s y.1) :=
    ((measurable_ex s).comp measurable_fst).indicator
      (measurableSet_le measurable_snd measurable_fst)
  simp only [h1]
  rw [lintegral_lintegral_swap (f := fun w z ↦
    {y : ℝ × ℝ | y.2 ≤ y.1}.indicator (fun y ↦ ex s y.1) (w, z)) hm.aemeasurable, lp,
    ← lintegral_mul_const _ (measurable_ex s)]
  refine lintegral_congr fun z ↦ ?_
  have h2 (w : ℝ) : {y : ℝ × ℝ | y.2 ≤ y.1}.indicator (fun y ↦ ex s y.1) (w, z) =
      (Ici z).indicator (ex s) w := rfl
  simp only [h2]
  rw [lintegral_indicator measurableSet_Ici, lintegral_ex hs]

theorem integrableOn_kernelDeriv (hn : 1 ≤ n) : IntegrableOn (kernelDeriv n) (Ioi 0) := by
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have h1 : IntegrableOn (fun x ↦ binetDeriv (n * x)) (Ioi 0) := by
    have := (integrableOn_Ioi_comp_mul_left_iff binetDeriv 0 hn').mpr
      (by simpa using integrableOn_binetDeriv)
    simpa using this
  exact (h1.const_mul _).sub integrableOn_binetDeriv

private theorem transform_kernel (hn : 1 ≤ n) {s : ℝ} (hs : 0 < s) :
    (n - 1) / 2 + ∫ x in Ioi 0, kernelDeriv n x * Real.exp (-(s * x)) =
      s * (scoreGap (s / n) - scoreGap s) := by
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have h1 := mul_scoreGap_eq hs
  have h2 := mul_scoreGap_eq (div_pos hs hn')
  have h3 := integral_comp_mul_left_Ioi
    (fun t ↦ binetDeriv t * Real.exp (-(s / n * t))) 0 hn'
  rw [mul_zero, smul_eq_mul] at h3
  have h4 : IntegrableOn (fun x ↦ binetDeriv (n * x) * Real.exp (-(s / n * (n * x)))) (Ioi 0) := by
    have := (integrableOn_Ioi_comp_mul_left_iff
      (fun t ↦ binetDeriv t * Real.exp (-(s / n * t))) 0 hn').mpr
      (by simpa using integrableOn_binetDeriv_exp (div_pos hs hn').le)
    simpa using this
  have h5 : ∫ x in Ioi 0, kernelDeriv n x * Real.exp (-(s * x)) =
      n ^ 2 * (∫ x in Ioi 0, binetDeriv (n * x) * Real.exp (-(s / n * (n * x)))) -
        ∫ x in Ioi 0, binetDeriv x * Real.exp (-(s * x)) := by
    rw [← integral_const_mul, ← integral_sub (h4.const_mul _) (integrableOn_binetDeriv_exp hs.le)]
    refine integral_congr_ae (ae_of_all _ fun x ↦ ?_)
    have e : s / n * (n * x) = s * x := by field_simp
    simp only [kernelDeriv, e]
    ring
  rw [h5, h3]
  have e : s * (scoreGap (s / n) - scoreGap s) =
      n * (s / n * scoreGap (s / n)) - s * scoreGap s := by field_simp
  rw [e, h1, h2]
  field_simp
  ring

private theorem transform_renewalE (hn : 2 ≤ n) {s : ℝ} (hs : 0 < s) :
    ∫⁻ w, ex s w * renewalE n w =
      lp n s * ENNReal.ofReal (scoreGap (s / n) - scoreGap s) := by
  have hn1 : (1 : ℝ) ≤ n := by exact_mod_cast (by omega : 1 ≤ n)
  have hmI := measurable_Iic n
  have hmk := measurable_kernelDeriv n
  have hme := measurable_ex s
  have h1 : ∫⁻ w, ex s w * ∫⁻ x in Ioi 0, ENNReal.ofReal (kernelDeriv n x) *
      refMeasure n (Iic (w - x)) = (∫⁻ x in Ioi 0, ENNReal.ofReal (kernelDeriv n x) * ex s x) *
        (lp n s * ENNReal.ofReal s⁻¹) := by
    have hm : Measurable fun z : ℝ × ℝ ↦ ex s z.1 * (ENNReal.ofReal (kernelDeriv n z.2) *
        refMeasure n (Iic (z.1 - z.2))) :=
      (hme.comp measurable_fst).mul ((ENNReal.measurable_ofReal.comp (hmk.comp measurable_snd)).mul
        (hmI.comp (measurable_fst.sub measurable_snd)))
    have h2 (w : ℝ) : ex s w * ∫⁻ x in Ioi 0, ENNReal.ofReal (kernelDeriv n x) *
        refMeasure n (Iic (w - x)) = ∫⁻ x in Ioi 0, ex s w * (ENNReal.ofReal (kernelDeriv n x) *
          refMeasure n (Iic (w - x))) :=
      (lintegral_const_mul' _ _ ENNReal.ofReal_ne_top).symm
    simp only [h2]
    rw [lintegral_lintegral_swap (f := fun w x ↦ ex s w * (ENNReal.ofReal (kernelDeriv n x) *
      refMeasure n (Iic (w - x)))) hm.aemeasurable,
      ← lintegral_mul_const _ (f := fun x ↦ ENNReal.ofReal (kernelDeriv n x) * ex s x)
        ((ENNReal.measurable_ofReal.comp hmk).mul hme)]
    refine lintegral_congr fun x ↦ ?_
    rw [← transform_Iic hs, ← lintegral_const_mul _ (f := fun w ↦ ex s w * refMeasure n (Iic w))
      (hme.mul hmI),
      ← lintegral_add_right_eq_self (fun w ↦ ex s w * (ENNReal.ofReal (kernelDeriv n x) *
        refMeasure n (Iic (w - x)))) x]
    refine lintegral_congr fun w ↦ ?_
    simp only [add_sub_cancel_right, ex_add]
    ring
  have h3 : ∫⁻ x in Ioi 0, ENNReal.ofReal (kernelDeriv n x) * ex s x =
      ENNReal.ofReal (∫ x in Ioi 0, kernelDeriv n x * Real.exp (-(s * x))) := by
    rw [ofReal_integral_eq_lintegral_ofReal]
    · refine setLIntegral_congr_fun measurableSet_Ioi fun x hx ↦ ?_
      rw [ENNReal.ofReal_mul (kernelDeriv_nonneg (by omega) hx), ex]
    · refine (integrableOn_kernelDeriv (show 1 ≤ n by omega)).mono' (by fun_prop) ?_
      filter_upwards [ae_restrict_mem measurableSet_Ioi] with x (hx : 0 < x)
      have := kernelDeriv_nonneg (n := n) (by omega) hx
      rw [Real.norm_eq_abs, abs_of_nonneg (mul_nonneg this (Real.exp_pos _).le)]
      exact mul_le_of_le_one_right this (Real.exp_le_one_iff.mpr (by nlinarith))
    · filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
      exact mul_nonneg (kernelDeriv_nonneg (by omega) hx) (Real.exp_pos _).le
  have h0 : 0 ≤ ∫ x in Ioi 0, kernelDeriv n x * Real.exp (-(s * x)) :=
    setIntegral_nonneg measurableSet_Ioi fun x hx ↦
      mul_nonneg (kernelDeriv_nonneg (by omega) hx) (Real.exp_pos _).le
  simp only [renewalE, mul_add]
  have hmc : Measurable fun w ↦ ex s w * (ENNReal.ofReal ((n - 1) / 2) * refMeasure n (Iic w)) :=
    hme.mul (hmI.const_mul _)
  rw [lintegral_add_left hmc, h1, h3]
  have h4 : ∫⁻ w, ex s w * (ENNReal.ofReal ((n - 1) / 2) * refMeasure n (Iic w)) =
      ENNReal.ofReal ((n - 1) / 2) * (lp n s * ENNReal.ofReal s⁻¹) := by
    rw [← transform_Iic hs, ← lintegral_const_mul _ (f := fun w ↦ ex s w * refMeasure n (Iic w))
      (hme.mul hmI)]
    exact lintegral_congr fun w ↦ by ring
  rw [h4, ← add_mul, ← ENNReal.ofReal_add (by linarith) h0, transform_kernel (by omega) hs,
    ENNReal.ofReal_mul hs.le]
  calc _ = lp n s * ENNReal.ofReal (scoreGap (s / n) - scoreGap s) *
        (ENNReal.ofReal s * ENNReal.ofReal s⁻¹) := by ring
    _ = _ := by
        rw [← ENNReal.ofReal_mul hs.le, mul_inv_cancel₀ hs.ne', ENNReal.ofReal_one, mul_one]

/-- The renewal equation between measures. -/
private theorem withDensity_eq (hn : 2 ≤ n) :
    (refMeasure n).withDensity ENNReal.ofReal = volume.withDensity (renewalE n) := by
  have hn' : (1 : ℝ) < n := by exact_mod_cast (by omega : 1 < n)
  have key (ν : Measure ℝ) {s : ℝ} (hs : 0 < s) : mgf id ν (-s) = (∫⁻ w, ex s w ∂ν).toReal := by
    rw [mgf, integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun _ ↦ (Real.exp_pos _).le)
      (by fun_prop)]
    simp only [id, neg_mul, ex]
  have h1 {s : ℝ} (hs : 0 < s) : ∫⁻ w, ex s w ∂(refMeasure n).withDensity ENNReal.ofReal =
      lp n s * ENNReal.ofReal (scoreGap (s / n) - scoreGap s) := by
    rw [lintegral_withDensity_eq_lintegral_mul _ ENNReal.measurable_ofReal (measurable_ex s)]
    exact (transform hn hs).2.2
  have h2 {s : ℝ} (hs : 0 < s) : ∫⁻ w, ex s w ∂volume.withDensity (renewalE n) =
      lp n s * ENNReal.ofReal (scoreGap (s / n) - scoreGap s) := by
    rw [lintegral_withDensity_eq_lintegral_mul _ (measurable_renewalE n) (measurable_ex s),
      ← transform_renewalE hn hs]
    exact lintegral_congr fun w ↦ mul_comm _ _
  refine LaplaceDetermination.ext_of_mgf (t := -1) ?_ ?_ <;>
    filter_upwards [Iio_mem_nhds (show (-1 : ℝ) < 0 by norm_num)] with u hu
  · have hs : 0 < -u := neg_pos.mpr hu
    have h3 := key ((refMeasure n).withDensity ENNReal.ofReal) hs
    have h4 := key (volume.withDensity (renewalE n)) hs
    rw [neg_neg] at h3 h4
    rw [h3, h4, h1 hs, h2 hs]
  · have hs : 0 < -u := neg_pos.mpr hu
    have h3 := key ((refMeasure n).withDensity ENNReal.ofReal) hs
    rw [neg_neg] at h3
    rw [h3, h1 hs]
    have h5 : scoreGap (-u) < scoreGap (-u / n) :=
      scoreGap_strictAnti (div_pos hs (by linarith)) hs (div_lt_self hs hn')
    refine ENNReal.toReal_ne_zero.mpr ⟨mul_ne_zero (transform hn hs).1 ?_,
      ENNReal.mul_ne_top (transform hn hs).2.1 ENNReal.ofReal_ne_top⟩
    exact (ENNReal.ofReal_pos.mpr (sub_pos.mpr h5)).ne'

private theorem refMeasure_eq (hn : 2 ≤ n) : refMeasure n =
    volume.withDensity (fun w ↦ renewalE n w * (ENNReal.ofReal w)⁻¹) := by
  have h1 : ∀ᵐ w ∂refMeasure n, ENNReal.ofReal w ≠ 0 := by
    rw [ae_iff]
    refine measure_mono_null (fun w hw ↦ ?_) (refMeasure_Iic_zero hn)
    exact ENNReal.ofReal_eq_zero.mp (not_not.mp hw)
  have h2 := withDensity_inv_same (μ := refMeasure n) ENNReal.measurable_ofReal h1
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_ne_top)
  rw [withDensity_eq hn] at h2
  exact h2.symm.trans (withDensity_mul _ (measurable_renewalE n)
    ENNReal.measurable_ofReal.inv).symm

/-! ## The equation for the volume -/

/-- The right side of the renewal equation. -/
@[expose] noncomputable def renewal (n : ℕ) (w : ℝ) : ℝ :=
  (n - 1) / 2 * refVolume n w + ∫ x in Ioi 0, kernelDeriv n x * refVolume n (w - x)

theorem refVolume_nonneg (n : ℕ) (w : ℝ) : 0 ≤ refVolume n w := measureReal_nonneg

theorem refVolume_zero (hn : 2 ≤ n) {w : ℝ} (hw : w ≤ 0) : refVolume n w = 0 := by
  rw [refVolume_eq, measure_mono_null (Iic_subset_Iic.mpr hw) (refMeasure_Iic_zero hn)]
  rfl

theorem monotone_refVolume (hn : 0 < n) : Monotone (refVolume n) := fun v w h ↦ by
  rw [refVolume_eq, refVolume_eq]
  exact ENNReal.toReal_mono (refMeasure_Iic_ne_top hn w) (measure_mono (Iic_subset_Iic.mpr h))

theorem refVolume_pos {w : ℝ} (hw : 0 < w) (hn : 0 < n) : 0 < refVolume n w := by
  obtain ⟨m, rfl⟩ : ∃ m, n = m + 1 := ⟨n - 1, by omega⟩
  have hc : Continuous (sliceRatio (m + 1)) := by
    change Continuous fun y : Fin m → ℝ ↦ logRatio (slice y)
    have h1 : Continuous (slice (m := m)) := by
      refine continuous_pi fun i ↦ ?_
      refine Fin.cases ?_ (fun i ↦ ?_) i
      · simpa [slice] using continuous_const
      · simpa [slice, Function.comp_def] using Real.continuous_exp.comp (continuous_apply i)
    have h2 (i : Fin (m + 1)) : Continuous fun y : Fin m → ℝ ↦ slice y i :=
      (continuous_apply i).comp h1
    unfold logRatio
    refine Continuous.sub (Continuous.log (by fun_prop) fun y ↦ ?_) ?_
    · have : 0 < ∑ i, slice y i := Finset.sum_pos (fun i _ ↦ slice_pos y i) Finset.univ_nonempty
      positivity
    · exact (continuous_finsetSum _ fun i _ ↦ (h2 i).log fun y ↦ (slice_pos y i).ne').div_const _
  have h0 : sliceRatio (m + 1) 0 = 0 := by
    change logRatio (slice (0 : Fin m → ℝ)) = 0
    have : slice (0 : Fin m → ℝ) = fun _ ↦ 1 := by
      funext i
      refine Fin.cases ?_ (fun i ↦ ?_) i <;> simp [slice]
    rw [this]
    have : (m : ℝ) + 1 ≠ 0 := by positivity
    simp [logRatio, this]
  have h1 : 0 < volume {y | sliceRatio (m + 1) y < w} :=
    (isOpen_lt hc continuous_const).measure_pos _ ⟨0, by simpa [h0] using hw⟩
  refine ENNReal.toReal_pos ?_ ?_
  · exact (h1.trans_le (measure_mono fun y (hy : _ < _) ↦ hy.le)).ne'
  · rw [← refMeasure_Iic]
    exact refMeasure_Iic_ne_top hn w

private theorem renewalE_ne_top (hn : 2 ≤ n) (w : ℝ) : ENNReal.ofReal ((n - 1) / 2) *
    refMeasure n (Iic w) ≠ ∞ ∧ ∫⁻ x in Ioi 0, ENNReal.ofReal (kernelDeriv n x) *
      refMeasure n (Iic (w - x)) ≠ ∞ := by
  have h0 := refMeasure_Iic_ne_top (show 0 < n by omega) w
  refine ⟨ENNReal.mul_ne_top ENNReal.ofReal_ne_top h0, ?_⟩
  have h1 : ∫⁻ x in Ioi 0, ENNReal.ofReal (kernelDeriv n x) ≠ ∞ :=
    (integrableOn_kernelDeriv (show 1 ≤ n by omega)).lintegral_lt_top.ne
  refine ne_top_of_le_ne_top (ENNReal.mul_ne_top h1 h0) ?_
  rw [← lintegral_mul_const' _ _ h0]
  refine setLIntegral_mono_ae' measurableSet_Ioi (ae_of_all _ fun x (hx : 0 < x) ↦ ?_)
  gcongr
  linarith

private theorem renewalE_toReal (hn : 2 ≤ n) (w : ℝ) : (renewalE n w).toReal = renewal n w := by
  have hn' : (1 : ℝ) ≤ n := by exact_mod_cast (show 1 ≤ n by omega)
  obtain ⟨h1, h2⟩ := renewalE_ne_top hn w
  have hm := (monotone_refVolume (show 0 < n by omega)).measurable
  have hk := measurable_kernelDeriv n
  rw [renewalE, renewal, ENNReal.toReal_add h1 h2, ENNReal.toReal_mul,
    ENNReal.toReal_ofReal (by linarith), ← refVolume_eq, integral_eq_lintegral_of_nonneg_ae
      ?_ (by fun_prop)]
  · congr 2
    refine setLIntegral_congr_fun measurableSet_Ioi fun x hx ↦ ?_
    rw [ENNReal.ofReal_mul (kernelDeriv_nonneg (by omega) hx), refVolume_eq,
      ENNReal.ofReal_toReal (refMeasure_Iic_ne_top (by omega) _)]
  · filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
    exact mul_nonneg (kernelDeriv_nonneg (by omega) hx) (refVolume_nonneg _ _)

theorem refVolume_sub (hn : 2 ≤ n) {u v : ℝ} (hu : 0 ≤ u) (huv : u ≤ v) :
    IntegrableOn (fun w ↦ renewal n w / w) (Ioc u v) ∧
      refVolume n v - refVolume n u = ∫ w in u..v, renewal n w / w := by
  have hn0 : 0 < n := by omega
  have hmf : Measurable fun w ↦ renewalE n w * (ENNReal.ofReal w)⁻¹ :=
    (measurable_renewalE n).mul ENNReal.measurable_ofReal.inv
  have h1 : refMeasure n (Ioc u v) = ∫⁻ w in Ioc u v, renewalE n w * (ENNReal.ofReal w)⁻¹ := by
    conv_lhs => rw [refMeasure_eq hn]
    exact withDensity_apply _ measurableSet_Ioc
  have h2 : refMeasure n (Ioc u v) ≠ ∞ :=
    ne_top_of_le_ne_top (refMeasure_Iic_ne_top hn0 v) (measure_mono fun _ h ↦ h.2)
  rw [h1] at h2
  have h3 : ∀ w ∈ Ioc u v,
      (renewalE n w * (ENNReal.ofReal w)⁻¹).toReal = renewal n w / w := fun w hw ↦ by
    have : 0 < w := hu.trans_lt hw.1
    rw [ENNReal.toReal_mul, renewalE_toReal hn, ENNReal.toReal_inv,
      ENNReal.toReal_ofReal this.le, div_eq_mul_inv]
  refine ⟨(integrable_toReal_of_lintegral_ne_top hmf.aemeasurable h2).congr ?_, ?_⟩
  · filter_upwards [ae_restrict_mem measurableSet_Ioc] with w hw using h3 w hw
  rw [intervalIntegral.integral_of_le huv, ← setIntegral_congr_fun measurableSet_Ioc h3,
    integral_toReal hmf.aemeasurable (ae_lt_top hmf h2), ← h1, refVolume_eq, refVolume_eq,
    ← ENNReal.toReal_sub_of_le (measure_mono (Iic_subset_Iic.mpr huv))
      (refMeasure_Iic_ne_top hn0 v), ← measure_sdiff (Iic_subset_Iic.mpr huv)
      measurableSet_Iic.nullMeasurableSet (refMeasure_Iic_ne_top hn0 u), Iic_sdiff_Iic]

theorem continuous_refVolume (hn : 2 ≤ n) : Continuous (refVolume n) := by
  have hi (b : ℝ) : IntegrableOn (fun w ↦ renewal n w / w) (Ioc 0 b) := by
    rcases le_total 0 b with h | h
    · exact (refVolume_sub hn le_rfl h).1
    · simp [Ioc_eq_empty_of_le h]
  have h1 : refVolume n = fun w ↦ ∫ x in (0 : ℝ)..max 0 w, renewal n x / x := by
    funext w
    rcases le_total 0 w with h | h
    · rw [max_eq_right h, ← (refVolume_sub hn le_rfl h).2, refVolume_zero hn le_rfl, sub_zero]
    · rw [max_eq_left h, intervalIntegral.integral_same, refVolume_zero hn h]
  have h2 : ContinuousOn (fun b ↦ ∫ x in (0 : ℝ)..b, renewal n x / x) (Ici 0) := by
    intro b hb
    have h3 := intervalIntegral.continuousOn_primitive_interval
      (f := fun x ↦ renewal n x / x) (μ := volume) (a := 0) (b := b + 1) (by
        have hb' : (0 : ℝ) ≤ b + 1 := by linarith [show (0 : ℝ) ≤ b from hb]
        rw [uIcc_of_le hb', integrableOn_Icc_iff_integrableOn_Ioc]
        exact hi _)
    rw [uIcc_of_le (by linarith [show (0 : ℝ) ≤ b from hb])] at h3
    refine (h3 b ⟨hb, by linarith⟩).mono_of_mem_nhdsWithin ?_
    rw [← Ici_inter_Iic]
    exact inter_mem_nhdsWithin _ (Iic_mem_nhds (by linarith))
  rw [h1]
  exact h2.comp_continuous (by fun_prop) fun w ↦ le_max_left _ _

theorem integrableOn_kernel_refVolume (hn : 2 ≤ n) (w : ℝ) :
    IntegrableOn (fun x ↦ kernelDeriv n x * refVolume n (w - x)) (Ioi 0) := by
  have hm := (monotone_refVolume (show 0 < n by omega)).measurable
  have hk := measurable_kernelDeriv n
  refine ((integrableOn_kernelDeriv (show 1 ≤ n by omega)).mul_const (refVolume n w)).mono'
    (by fun_prop) ?_
  filter_upwards [ae_restrict_mem measurableSet_Ioi] with x (hx : 0 < x)
  have h1 := kernelDeriv_nonneg (n := n) (by omega) hx
  rw [Real.norm_eq_abs, abs_of_nonneg (mul_nonneg h1 (refVolume_nonneg _ _))]
  exact mul_le_mul_of_nonneg_left (monotone_refVolume (by omega) (by linarith)) h1

theorem continuous_renewal (hn : 2 ≤ n) : Continuous (renewal n) := by
  have hc := continuous_refVolume hn
  have hk := measurable_kernelDeriv n
  refine (hc.const_mul _).add (continuous_iff_continuousAt.mpr fun w ↦ ?_)
  refine continuousAt_of_dominated (bound := fun x ↦ kernelDeriv n x * refVolume n (w + 1))
    (Eventually.of_forall fun v ↦ by fun_prop) ?_
    ((integrableOn_kernelDeriv (show 1 ≤ n by omega)).mul_const _)
    (ae_of_all _ fun x ↦ by fun_prop)
  filter_upwards [Iio_mem_nhds (show w < w + 1 by linarith)] with v (hv : v < w + 1)
  filter_upwards [ae_restrict_mem measurableSet_Ioi] with x (hx : 0 < x)
  have h1 := kernelDeriv_nonneg (n := n) (by omega) hx
  rw [Real.norm_eq_abs, abs_of_nonneg (mul_nonneg h1 (refVolume_nonneg _ _))]
  exact mul_le_mul_of_nonneg_left (monotone_refVolume (by omega) (by linarith)) h1

/-- **The renewal equation.** -/
theorem hasDerivAt_refVolume (hn : 2 ≤ n) {w : ℝ} (hw : 0 < w) :
    HasDerivAt (refVolume n) (renewal n w / w) w := by
  have hc : ContinuousOn (fun w ↦ renewal n w / w) (Ioi 0) :=
    (continuous_renewal hn).continuousOn.div continuousOn_id fun x hx ↦ ne_of_gt hx
  have hw2 : 0 < w / 2 := half_pos hw
  have h1 := intervalIntegral.integral_hasDerivAt_right (a := w / 2) (b := w)
    (f := fun w ↦ renewal n w / w)
    ((intervalIntegrable_iff_integrableOn_Ioc_of_le (by linarith)).mpr
      (refVolume_sub hn hw2.le (by linarith)).1)
    (hc.stronglyMeasurableAtFilter isOpen_Ioi _ hw) (hc.continuousAt (Ioi_mem_nhds hw))
  refine (h1.const_add (refVolume n (w / 2))).congr_of_eventuallyEq ?_
  filter_upwards [Ioi_mem_nhds (show w / 2 < w by linarith)] with v hv
  rw [← (refVolume_sub hn hw2.le (le_of_lt hv)).2]
  ring

/-- The density of `refMeasure n`. -/
theorem refMeasure_eq_withDensity (hn : 2 ≤ n) : refMeasure n =
    (volume.restrict (Ioi 0)).withDensity fun w ↦ ENNReal.ofReal (renewal n w / w) := by
  have h1 : (refMeasure n).restrict (Ioi 0) = refMeasure n := by
    refine Measure.restrict_eq_self_of_ae_mem ?_
    have := refMeasure_Iic_zero hn
    rw [ae_iff]
    simpa [Iic] using this
  rw [← h1]
  conv_lhs => rw [refMeasure_eq hn]
  rw [restrict_withDensity measurableSet_Ioi]
  refine withDensity_congr_ae ?_
  filter_upwards [ae_restrict_mem measurableSet_Ioi] with w (hw : 0 < w)
  have h2 : renewalE n w ≠ ∞ := ENNReal.add_ne_top.mpr (renewalE_ne_top hn w)
  rw [← renewalE_toReal hn, ENNReal.ofReal_div_of_pos hw, ENNReal.ofReal_toReal h2, div_eq_mul_inv]

theorem lintegral_exp_ne_top (hn : 2 ≤ n) {s : ℝ} (hs : 0 < s) :
    ∫⁻ w, ENNReal.ofReal (Real.exp (-(s * w))) ∂refMeasure n ≠ ∞ :=
  (transform hn hs).2.1

/-- The equation between the transforms of `w K (dw)` and `G w dw`, solved for the kernel. -/
theorem kernelDeriv_transform (hn : 1 ≤ n) {s : ℝ} (hs : 0 < s) :
    (n - 1) / 2 + ∫ x in Ioi 0, kernelDeriv n x * Real.exp (-(s * x)) =
      s * (scoreGap (s / n) - scoreGap s) :=
  transform_kernel hn hs

end Asymptotics.Uniform.GammaCorner

end
