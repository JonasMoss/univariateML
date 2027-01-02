module

public import Asymptotics.Uniform.GammaFiniteLemma
import Mathlib.MeasureTheory.Integral.IntegralEqImproper
import Mathlib.MeasureTheory.Integral.IntervalIntegral.FundThmCalculus
import Mathlib.Tactic

set_option linter.style.header false

/-! # The scale of a gamma sample at every sample size

* `finite_scale_tail`: for `n ≥ 2`, every truth and every `c ≥ 0`, the likelihood ratio statistic
  `D` of the scale satisfies `P (D > c) ≤ exp (-c (n - 1) / (2 n))`.
* `finite_scale_coverage`: the set of scales with `D ≤ 2 log 20 n / (n - 1)` covers the true scale
  with probability at least `0.95`.
* `isLeast_finiteCutoff_scale`: this is the smallest cutoff that is valid for every truth.

No hypothesis is left. Lemma 1 of the chapter is `logRatioGrowth`.

Given the mean `L` of the logarithms, in units of the true scale, let `x = exp (L + w)`. The law of
`W` has a density proportional to `K' w exp (-n x)`, and `D ≤ 2 n d w` with `d' w = x - α w`. So `d`
falls to zero at a point `w₁` and rises after it. On both sides the integral of the density beyond a
point is at most `α / |α - x| K w exp (-n x)`, by comparing derivatives.

This is Step 3 of `dev/research/uniform-wilks/gamma-finite.md`.

## Deviations

* The chapter uses that `h = K' / K` is nonincreasing, from the Brunn–Minkowski inequality. Here
  it is not needed. The right side is bounded with `α / (x - α) K exp (-n x)` in place of
  `K' exp (-n x) / ((n - 1) (x - α))`, which only needs `h ≤ n α`.
* The bound `h ≤ n α` is weaker than (2) of the chapter. `dens_le` derives it from the renewal
  equation and from Lemma 1 itself, which gives `K (w - x) ≤ K w exp (-(n - 1) α x)`.
* On the left the integral is compared with its bound by derivatives, without integration by parts.
-/

public section

open Filter Set MeasureTheory Topology UnivariateML.Gamma
open scoped ENNReal

namespace Asymptotics.Uniform.GammaCorner

variable {n : ℕ}

/-! ## Two bounds for the logarithmic derivative of `K` -/

/-- Lemma 1 as a bound for the derivative: `(n - 1) α ≤ K' / K`. -/
theorem mul_shape_le_renewal (hn : 2 ≤ n) {w : ℝ} (hw : 0 < w) :
    (n - 1) * shape w * refVolume n w ≤ renewal n w / w := by
  have hder : HasDerivAt (fun w ↦ refVolume n w * Real.exp (-((n - 1) * cost w)))
      ((renewal n w / w - (n - 1) * shape w * refVolume n w) * Real.exp (-((n - 1) * cost w)))
      w := by
    refine ((hasDerivAt_refVolume hn hw).mul
      (((hasDerivAt_cost hw).const_mul ((n : ℝ) - 1)).neg.exp)).congr_deriv ?_
    simp only [Pi.neg_apply]
    ring
  have h1 := (logRatioGrowth hn).derivWithin_nonneg (x := w)
  rw [(hder.hasDerivWithinAt).derivWithin (isOpen_Ioi.uniqueDiffWithinAt hw)] at h1
  have h2 := (mul_nonneg_iff_of_pos_right (Real.exp_pos _)).mp h1
  linarith

/-- The upper bound: `K' / K ≤ n α`. -/
theorem dens_le (hn : 2 ≤ n) {w : ℝ} (hw : 0 < w) :
    renewal n w / w ≤ n * shape w * refVolume n w := by
  have hn' : (2 : ℝ) ≤ n := by exact_mod_cast hn
  have hn0 : (0 : ℝ) < n := by linarith
  have hn1 : (0 : ℝ) < n - 1 := by linarith
  have ha := shape_pos hw
  set a := shape w with had
  have hs : 0 < (n - 1) * a := mul_pos hn1 ha
  have hK := refVolume_nonneg n w
  have hratio (x : ℝ) (hx : 0 < x) :
      refVolume n (w - x) ≤ refVolume n w * Real.exp (-((n - 1) * a * x)) := by
    rcases le_or_gt w x with h | h
    · rw [refVolume_zero hn (by linarith)]
      positivity
    have hwx : 0 < w - x := by linarith
    have h1 := logRatioGrowth hn hwx hw (by linarith : w - x ≤ w)
    simp only at h1
    have h2 := le_cost_sub hw hwx
    have h3 := mul_le_mul_of_nonneg_right h1 (Real.exp_pos ((n - 1) * cost (w - x))).le
    rw [mul_assoc, mul_assoc, ← Real.exp_add, ← Real.exp_add, neg_add_cancel, Real.exp_zero,
      mul_one] at h3
    refine h3.trans (mul_le_mul_of_nonneg_left (Real.exp_le_exp.mpr ?_) hK)
    have h4 := mul_le_mul_of_nonneg_left h2 hn1.le
    rw [show w - (w - x) = x by ring, ← had] at h4
    nlinarith
  have hi : IntegrableOn (fun x ↦ kernelDeriv n x * Real.exp (-((n - 1) * a * x))) (Ioi 0) := by
    have hk := measurable_kernelDeriv n
    refine (integrableOn_kernelDeriv (show 1 ≤ n by omega)).mono' (by fun_prop) ?_
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with x (hx : 0 < x)
    have h1 := kernelDeriv_nonneg (n := n) (by omega) hx
    rw [Real.norm_eq_abs, abs_of_nonneg (mul_nonneg h1 (Real.exp_pos _).le)]
    exact mul_le_of_le_one_right h1 (Real.exp_le_one_iff.mpr (by
      have := mul_pos hs hx
      linarith))
  have h1 : ∫ x in Ioi 0, kernelDeriv n x * refVolume n (w - x) ≤
      refVolume n w * ∫ x in Ioi 0, kernelDeriv n x * Real.exp (-((n - 1) * a * x)) := by
    rw [← integral_const_mul]
    refine setIntegral_mono_on (integrableOn_kernel_refVolume hn w) (hi.const_mul _)
      measurableSet_Ioi fun x hx ↦ ?_
    have h2 := mul_le_mul_of_nonneg_left (hratio x hx) (kernelDeriv_nonneg (n := n) (by omega) hx)
    linarith
  have h2 : renewal n w ≤ refVolume n w *
      ((n - 1) * a * (scoreGap ((n - 1) * a / n) - scoreGap ((n - 1) * a))) := by
    rw [← kernelDeriv_transform (show 1 ≤ n by omega) hs, renewal]
    linarith
  -- The increment of `k`.
  have hs' : 0 < (n - 1) * a / n := div_pos hs hn0
  have h3 : scoreGap ((n - 1) * a / n) - scoreGap a ≤ ((n - 1) * a)⁻¹ := by
    have h4 := (scoreGap_sub_bounds (c := 0) (C := 1) hs' (b := a)
      (by rw [div_le_iff₀ hn0]; nlinarith)
      (fun z hz ↦ (curv_pos (hs'.trans_le hz.1)).le)
      fun z hz ↦ (curv_lt_one (hs'.trans_le hz.1)).le).2
    refine h4.trans_eq ?_
    field_simp
    ring
  have hhalf (b : ℝ) (hb : 0 < b) : 1 / 2 ≤ b * scoreGap b := by
    have h5 : 0 ≤ ∫ t in Ioi (0 : ℝ), binetDeriv t * Real.exp (-(b * t)) :=
      setIntegral_nonneg measurableSet_Ioi fun t ht ↦
        mul_nonneg (binetDeriv_pos ht).le (Real.exp_pos _).le
    linarith [mul_scoreGap_eq hb]
  have h4 := hhalf a ha
  have h5 := hhalf _ hs
  rw [had, scoreGap_shape hw, ← had] at h3 h4
  have h6 : (n - 1) * a * (scoreGap ((n - 1) * a / n) - scoreGap ((n - 1) * a)) ≤ n * a * w := by
    have h7 := mul_le_mul_of_nonneg_left h3 hs.le
    rw [mul_inv_cancel₀ hs.ne'] at h7
    linarith
  rw [div_le_iff₀ hw]
  have h7 := h2.trans (mul_le_mul_of_nonneg_left h6 hK)
  linarith

/-! ## The one-dimensional problem -/

/-- The point `w₁` and the loss `d`. -/
private noncomputable def xx (l w : ℝ) : ℝ := Real.exp (l + w)

private noncomputable def dd (l w₁ w : ℝ) : ℝ := cost w₁ - cost w + xx l w - xx l w₁

private noncomputable def ff (n : ℕ) (l w : ℝ) : ℝ :=
  renewal n w / w * Real.exp (-(n * xx l w))

private theorem hasDerivAt_xx (l w : ℝ) : HasDerivAt (xx l) (xx l w) w := by
  refine (((hasDerivAt_id w).const_add l).exp).congr_deriv ?_
  simp [xx]

private theorem ff_nonneg (hn : 2 ≤ n) (l : ℝ) {w : ℝ} (hw : 0 < w) : 0 ≤ ff n l w := by
  have hn' : (2 : ℝ) ≤ n := by exact_mod_cast hn
  refine mul_nonneg (le_trans ?_ (mul_shape_le_renewal hn hw)) (Real.exp_pos _).le
  exact mul_nonneg (mul_nonneg (by linarith) (shape_pos hw).le) (refVolume_nonneg _ _)

private theorem continuousOn_ff (hn : 2 ≤ n) (l : ℝ) : ContinuousOn (ff n l) (Ioi 0) := by
  refine ((continuous_renewal hn).continuousOn.div continuousOn_id fun x hx ↦ ne_of_gt hx).mul ?_
  unfold xx
  fun_prop

private theorem measurable_ff (hn : 2 ≤ n) (l : ℝ) : Measurable (ff n l) := by
  have := (continuous_renewal hn).measurable
  unfold ff xx
  fun_prop

private theorem lintegral_ff (hn : 2 ≤ n) (l : ℝ) {A : Set ℝ} (hA : MeasurableSet A) :
    ∫⁻ w in A, ENNReal.ofReal (Real.exp (-(n * xx l w))) ∂refMeasure n =
      ∫⁻ w in A ∩ Ioi 0, ENNReal.ofReal (ff n l w) := by
  have hm1 : Measurable fun w ↦ ENNReal.ofReal (renewal n w / w) := by
    have := (continuous_renewal hn).measurable
    fun_prop
  have hm2 : Measurable fun w ↦ ENNReal.ofReal (Real.exp (-(n * xx l w))) := by
    unfold xx
    fun_prop
  rw [refMeasure_eq_withDensity hn, setLIntegral_withDensity_eq_setLIntegral_mul _ hm1 hm2 hA,
    Measure.restrict_restrict hA]
  refine setLIntegral_congr_fun (hA.inter measurableSet_Ioi) fun w hw ↦ ?_
  have hw0 : 0 < w := hw.2
  have hn' : (2 : ℝ) ≤ n := by exact_mod_cast hn
  have h0 : 0 ≤ renewal n w / w := le_trans
    (mul_nonneg (mul_nonneg (by linarith) (shape_pos hw0).le) (refVolume_nonneg _ _))
    (mul_shape_le_renewal hn hw0)
  simp only [Pi.mul_apply]
  rw [← ENNReal.ofReal_mul h0, ff]

private theorem integrableOn_ff (hn : 2 ≤ n) (l : ℝ) : IntegrableOn (ff n l) (Ioi 0) := by
  have hn' : (2 : ℝ) ≤ n := by exact_mod_cast hn
  refine ⟨(measurable_ff hn l).aestronglyMeasurable, ?_⟩
  rw [hasFiniteIntegral_iff_ofReal ((ae_restrict_mem measurableSet_Ioi).mono fun w hw ↦
    ff_nonneg hn l hw)]
  have h1 := lintegral_ff hn l MeasurableSet.univ
  rw [Measure.restrict_univ, univ_inter] at h1
  rw [← h1]
  refine lt_of_le_of_lt (lintegral_mono (g := fun w ↦ ENNReal.ofReal (Real.exp (-(n * (l + 1)))) *
    ENNReal.ofReal (Real.exp (-(n * w)))) fun w ↦ ?_) ?_
  · simp only
    rw [← ENNReal.ofReal_mul (Real.exp_pos _).le, ← Real.exp_add]
    refine ENNReal.ofReal_le_ofReal (Real.exp_le_exp.mpr ?_)
    have h2 := Real.add_one_le_exp (l + w)
    change -(n * Real.exp (l + w)) ≤ _
    nlinarith
  · rw [lintegral_const_mul' _ _ ENNReal.ofReal_ne_top]
    exact ENNReal.mul_lt_top ENNReal.ofReal_lt_top
      (lintegral_exp_ne_top hn (by linarith : (0 : ℝ) < n)).lt_top

private noncomputable def left (n : ℕ) (l w : ℝ) : ℝ := ∫ u in (0 : ℝ)..w, ff n l u

private theorem hasDerivAt_left (hn : 2 ≤ n) (l : ℝ) {w : ℝ} (hw : 0 < w) :
    HasDerivAt (left n l) (ff n l w) w :=
  intervalIntegral.integral_hasDerivAt_right
    ((intervalIntegrable_iff_integrableOn_Ioc_of_le hw.le).mpr
      ((integrableOn_ff hn l).mono_set Ioc_subset_Ioi_self))
    ((continuousOn_ff hn l).stronglyMeasurableAtFilter isOpen_Ioi _ hw)
    ((continuousOn_ff hn l).continuousAt (Ioi_mem_nhds hw))

/-- The bound `α / (α - x) K exp (-n x)`, with a sign. -/
private noncomputable def bound (n : ℕ) (l w : ℝ) : ℝ :=
  shape w / (shape w - xx l w) * (refVolume n w * Real.exp (-(n * xx l w)))

private theorem hasDerivAt_bound (hn : 2 ≤ n) (l : ℝ) {w : ℝ} (hw : 0 < w)
    (hne : shape w ≠ xx l w) : ∃ D, HasDerivAt (bound n l) D w ∧
      D * (shape w - xx l w) ^ 2 = Real.exp (-(n * xx l w)) *
        (xx l w * (shape w + shape w ^ 2 * (curv (shape w))⁻¹) * refVolume n w +
          shape w * (shape w - xx l w) *
            (renewal n w / w - n * xx l w * refVolume n w)) := by
  have h1 := hasDerivAt_shape hw
  have h2 := hasDerivAt_xx l w
  have h3 := (hasDerivAt_refVolume hn hw).mul (((h2.const_mul (n : ℝ)).neg).exp)
  have h0 : shape w - xx l w ≠ 0 := sub_ne_zero.mpr hne
  refine ⟨_, (h1.div (h1.sub h2) h0).mul h3, ?_⟩
  simp only [Pi.div_apply, Pi.sub_apply, Pi.neg_apply]
  field_simp
  ring

/-- Left of `w₁` the integral is at most `α / (α - x) K exp (-n x)`. -/
private theorem left_le (hn : 2 ≤ n) (l : ℝ) {w₁ : ℝ}
    (hlt : ∀ w, 0 < w → w < w₁ → xx l w < shape w) {w : ℝ} (hw : 0 < w) (hw1 : w < w₁) :
    left n l w ≤ bound n l w := by
  have hn' : (2 : ℝ) ≤ n := by exact_mod_cast hn
  have hmono : MonotoneOn (fun w ↦ bound n l w - left n l w) (Ioo 0 w₁) := by
    have hd (u : ℝ) (hu : u ∈ Ioo 0 w₁) := hasDerivAt_bound hn l hu.1 (hlt u hu.1 hu.2).ne'
    refine monotoneOn_of_deriv_nonneg (convex_Ioo _ _) (fun u hu ↦ ?_) (fun u hu ↦ ?_)
      fun u hu ↦ ?_
    · obtain ⟨D, hD, -⟩ := hd u hu
      exact (hD.sub (hasDerivAt_left hn l hu.1)).continuousAt.continuousWithinAt
    · rw [interior_Ioo] at hu
      obtain ⟨D, hD, -⟩ := hd u hu
      exact (hD.sub (hasDerivAt_left hn l hu.1)).differentiableAt.differentiableWithinAt
    · rw [interior_Ioo] at hu
      obtain ⟨D, hD, hDe⟩ := hd u hu
      have h1 : deriv (fun w ↦ bound n l w - left n l w) u = D - ff n l u :=
        (hD.sub (hasDerivAt_left hn l hu.1)).deriv
      rw [h1, sub_nonneg]
      have h2 : 0 < shape u - xx l u := sub_pos.mpr (hlt u hu.1 hu.2)
      refine le_of_mul_le_mul_right ?_ (pow_pos h2 2)
      rw [hDe, ff]
      have h3 := mul_shape_le_renewal hn hu.1
      have ha := shape_pos hu.1
      have hx : 0 < xx l u := Real.exp_pos _
      have hK := refVolume_nonneg n u
      have hβ : 1 ≤ (curv (shape u))⁻¹ := (one_le_inv₀ (curv_pos ha)).mpr (curv_lt_one ha).le
      rw [mul_comm (renewal n u / u), mul_assoc]
      refine mul_le_mul_of_nonneg_left ?_ (Real.exp_pos _).le
      generalize renewal n u / u = G at *
      generalize shape u = a at *
      generalize xx l u = x at *
      generalize refVolume n u = K at *
      generalize (curv a)⁻¹ = β at *
      have e : x * (a + a ^ 2 * β) * K + a * (a - x) * (G - n * x * K) - G * (a - x) ^ 2 =
          x * (a - x) * (G - (n - 1) * a * K) + x * a * x * K + x * a * K +
            x * a ^ 2 * (β - 1) * K := by ring
      have h4 : 0 ≤ x * (a - x) * (G - (n - 1) * a * K) :=
        mul_nonneg (mul_nonneg hx.le h2.le) (by linarith)
      have h5 : 0 ≤ x * a ^ 2 * (β - 1) * K :=
        mul_nonneg (mul_nonneg (by positivity) (by linarith)) hK
      have h6 : 0 ≤ x * a * x * K + x * a * K := by positivity
      linarith
  have hlim : Tendsto (fun u ↦ -left n l u) (𝓝[>] 0) (𝓝 0) := by
    have h1 := intervalIntegral.continuousOn_primitive_interval
      (f := ff n l) (μ := volume) (a := 0) (b := 1) (by
        rw [uIcc_of_le zero_le_one, integrableOn_Icc_iff_integrableOn_Ioc]
        exact (integrableOn_ff hn l).mono_set Ioc_subset_Ioi_self)
    rw [uIcc_of_le zero_le_one] at h1
    have h2 : Tendsto (left n l) (𝓝[Icc 0 1] 0) (𝓝 (left n l 0)) := h1 0 ⟨le_rfl, zero_le_one⟩
    have h3 : left n l 0 = 0 := intervalIntegral.integral_same
    rw [h3] at h2
    have h4 : 𝓝[>] (0 : ℝ) ≤ 𝓝[Icc 0 1] 0 := by
      rw [← nhdsWithin_Ioc_eq_nhdsGT (zero_lt_one' ℝ)]
      exact nhdsWithin_mono _ Ioc_subset_Icc_self
    simpa using (h2.mono_left h4).neg
  have hfin : 0 ≤ bound n l w - left n l w := by
    refine le_of_tendsto hlim ?_
    filter_upwards [Ioo_mem_nhdsGT hw] with u hu
    have h1 := hmono ⟨hu.1, hu.2.trans hw1⟩ ⟨hw, hw1⟩ hu.2.le
    have h2 : 0 ≤ bound n l u := by
      have h3 := hlt u hu.1 (hu.2.trans hw1)
      exact mul_nonneg (div_nonneg (shape_pos hu.1).le (by linarith))
        (mul_nonneg (refVolume_nonneg _ _) (Real.exp_pos _).le)
    simp only at h1
    linarith
  linarith

/-- Right of `w₁` the integral is at most `α / (x - α) K exp (-n x)`. -/
private theorem right_le (hn : 2 ≤ n) (l : ℝ) {w₁ : ℝ} (hw₁ : 0 < w₁)
    (hlt : ∀ w, w₁ < w → shape w < xx l w) {w : ℝ} (hw1 : w₁ < w) :
    (∫ u in Ioi 0, ff n l u) - left n l w ≤ -bound n l w := by
  have hn' : (2 : ℝ) ≤ n := by exact_mod_cast hn
  have hmono : MonotoneOn (fun w ↦ bound n l w - left n l w) (Ioi w₁) := by
    have hd (u : ℝ) (hu : w₁ < u) := hasDerivAt_bound hn l (hw₁.trans hu) (hlt u hu).ne
    refine monotoneOn_of_deriv_nonneg (convex_Ioi _) (fun u hu ↦ ?_) (fun u hu ↦ ?_)
      fun u hu ↦ ?_
    · obtain ⟨D, hD, -⟩ := hd u hu
      exact (hD.sub (hasDerivAt_left hn l (hw₁.trans hu))).continuousAt.continuousWithinAt
    · rw [interior_Ioi] at hu
      obtain ⟨D, hD, -⟩ := hd u hu
      exact (hD.sub (hasDerivAt_left hn l (hw₁.trans hu))).differentiableAt.differentiableWithinAt
    · rw [interior_Ioi] at hu
      have hu0 : 0 < u := hw₁.trans hu
      obtain ⟨D, hD, hDe⟩ := hd u hu
      have h1 : deriv (fun w ↦ bound n l w - left n l w) u = D - ff n l u :=
        (hD.sub (hasDerivAt_left hn l hu0)).deriv
      rw [h1, sub_nonneg]
      have h2 : 0 < xx l u - shape u := sub_pos.mpr (hlt u hu)
      have h2' : 0 < (shape u - xx l u) ^ 2 := by
        rw [← neg_sub, neg_sq]
        positivity
      refine le_of_mul_le_mul_right ?_ h2'
      rw [hDe, ff]
      have h3 := dens_le hn hu0
      have ha := shape_pos hu0
      have hx : 0 < xx l u := Real.exp_pos _
      have hK := refVolume_nonneg n u
      have hβ : 0 < (curv (shape u))⁻¹ := inv_pos.mpr (curv_pos ha)
      rw [mul_comm (renewal n u / u), mul_assoc]
      refine mul_le_mul_of_nonneg_left ?_ (Real.exp_pos _).le
      generalize renewal n u / u = G at *
      generalize shape u = a at *
      generalize xx l u = x at *
      generalize refVolume n u = K at *
      generalize (curv a)⁻¹ = β at *
      have e : x * (a + a ^ 2 * β) * K + a * (a - x) * (G - n * x * K) - G * (a - x) ^ 2 =
          x * (x - a) * (n * a * K - G) + x * (a + a ^ 2 * β) * K := by ring
      have h4 : 0 ≤ x * (x - a) * (n * a * K - G) :=
        mul_nonneg (mul_nonneg hx.le h2.le) (by linarith)
      have h6 : 0 ≤ x * (a + a ^ 2 * β) * K := by positivity
      linarith
  have hlim : Tendsto (fun u ↦ -left n l u) atTop (𝓝 (-∫ u in Ioi 0, ff n l u)) :=
    (intervalIntegral_tendsto_integral_Ioi 0 (integrableOn_ff hn l) tendsto_id).neg
  have hfin : bound n l w - left n l w ≤ -∫ u in Ioi 0, ff n l u := by
    refine ge_of_tendsto hlim ?_
    filter_upwards [eventually_gt_atTop w] with u hu
    have h1 := hmono (show w ∈ Ioi w₁ from hw1) (show u ∈ Ioi w₁ from hw1.trans hu) hu.le
    have h2 : bound n l u ≤ 0 := by
      have h3 := hlt u (hw1.trans hu)
      exact mul_nonpos_of_nonpos_of_nonneg
        (div_nonpos_of_nonneg_of_nonpos (shape_pos (hw₁.trans (hw1.trans hu))).le (by linarith))
        (mul_nonneg (refVolume_nonneg _ _) (Real.exp_pos _).le)
    simp only at h1
    linarith
  linarith

private theorem hasDerivAt_dd (l w₁ : ℝ) {w : ℝ} (hw : 0 < w) :
    HasDerivAt (dd l w₁) (xx l w - shape w) w := by
  refine ((((hasDerivAt_cost hw).const_sub (cost w₁)).add (hasDerivAt_xx l w)).sub_const
    (xx l w₁)).congr_deriv ?_
  ring

private theorem side_sign (l : ℝ) {w₁ : ℝ} (hw₁ : 0 < w₁) (h : xx l w₁ = shape w₁) :
    (∀ w, 0 < w → w < w₁ → xx l w < shape w) ∧ ∀ w, w₁ < w → shape w < xx l w := by
  have hsh {u v : ℝ} (hu : 0 < u) (huv : u ≤ v) : shape v ≤ shape u :=
    (inv_le_inv₀ (shape_pos hu) (shape_pos (hu.trans_le huv))).mp (monotone_inv_shape huv)
  have hxx {u v : ℝ} (huv : u < v) : xx l u < xx l v := Real.exp_lt_exp.mpr (by linarith)
  exact ⟨fun w hw hw1 ↦ (hxx hw1).trans_le (h.trans_le (hsh hw hw1.le)),
    fun w hw1 ↦ ((hsh hw₁ hw1.le).trans_eq h.symm).trans_lt (hxx hw1)⟩

/-- The integrals beyond a point, in terms of the loss there. -/
private theorem sides (hn : 2 ≤ n) (l : ℝ) {w₁ : ℝ} (hw₁ : 0 < w₁) (h : xx l w₁ = shape w₁) :
    (∀ w, 0 < w → w ≤ w₁ → left n l w ≤ Real.exp (-((n - 1) * dd l w₁ w)) * left n l w₁) ∧
    ∀ w, w₁ ≤ w → (∫ u in Ioi 0, ff n l u) - left n l w ≤
      Real.exp (-((n - 1) * dd l w₁ w)) * ((∫ u in Ioi 0, ff n l u) - left n l w₁) := by
  have hn' : (2 : ℝ) ≤ n := by exact_mod_cast hn
  obtain ⟨hs1, hs2⟩ := side_sign l hw₁ h
  have hd0 : dd l w₁ w₁ = 0 := by simp [dd]
  have hder (w : ℝ) (hw : 0 < w) : HasDerivAt
      (fun w ↦ Real.exp ((n - 1) * dd l w₁ w)) (Real.exp ((n - 1) * dd l w₁ w) *
        ((n - 1) * (xx l w - shape w))) w :=
    ((hasDerivAt_dd l w₁ hw).const_mul ((n : ℝ) - 1)).exp
  have hb (w : ℝ) (hw : 0 < w) (hne : shape w ≠ xx l w) :
      (n - 1) * (shape w - xx l w) * bound n l w ≤ ff n l w := by
    have h1 : shape w - xx l w ≠ 0 := sub_ne_zero.mpr hne
    have e : (n - 1) * (shape w - xx l w) * bound n l w =
        (n - 1) * shape w * refVolume n w * Real.exp (-(n * xx l w)) := by
      rw [bound]
      field_simp
    rw [e]
    exact mul_le_mul_of_nonneg_right (mul_shape_le_renewal hn hw) (Real.exp_pos _).le
  have hconv (A B d : ℝ) (h : Real.exp ((n - 1) * d) * A ≤ B) :
      A ≤ Real.exp (-((n - 1) * d)) * B := by
    have h1 := mul_le_mul_of_nonneg_left h (Real.exp_pos (-((n - 1) * d))).le
    rwa [← mul_assoc, ← Real.exp_add, neg_add_cancel, Real.exp_zero, one_mul] at h1
  constructor
  · have hm : MonotoneOn (fun w ↦ Real.exp ((n - 1) * dd l w₁ w) * left n l w) (Ioc 0 w₁) := by
      have hd (w : ℝ) (hw : 0 < w) := (hder w hw).mul (hasDerivAt_left hn l hw)
      refine monotoneOn_of_deriv_nonneg (convex_Ioc _ _)
        (fun w hw ↦ (hd w hw.1).continuousAt.continuousWithinAt)
        (fun w hw ↦ (hd w (interior_subset hw).1).differentiableAt.differentiableWithinAt)
        fun w hw ↦ ?_
      rw [interior_Ioc] at hw
      have e := (hd w hw.1).deriv
      have h1 := hs1 w hw.1 hw.2
      have h2 := hb w hw.1 h1.ne'
      have h3 := mul_le_mul_of_nonneg_left (left_le hn l hs1 hw.1 hw.2)
        (show 0 ≤ ((n : ℝ) - 1) * (shape w - xx l w) from
          mul_nonneg (by linarith) (by linarith))
      refine le_of_le_of_eq ?_ e.symm
      have h4 := mul_nonneg (Real.exp_pos ((n - 1) * dd l w₁ w)).le
        (show 0 ≤ ff n l w - (n - 1) * (shape w - xx l w) * left n l w by linarith)
      linarith
    intro w hw hw1
    refine hconv _ _ _ ?_
    have h1 := hm ⟨hw, hw1⟩ ⟨hw₁, le_rfl⟩ hw1
    simpa only [hd0, mul_zero, Real.exp_zero, one_mul] using h1
  · have hm : AntitoneOn (fun w ↦ Real.exp ((n - 1) * dd l w₁ w) *
        ((∫ u in Ioi 0, ff n l u) - left n l w)) (Ici w₁) := by
      have hd (w : ℝ) (hw : w₁ ≤ w) := (hder w (hw₁.trans_le hw)).mul
        ((hasDerivAt_left hn l (hw₁.trans_le hw)).const_sub (∫ u in Ioi 0, ff n l u))
      refine antitoneOn_of_deriv_nonpos (convex_Ici _)
        (fun w hw ↦ (hd w hw).continuousAt.continuousWithinAt)
        (fun w hw ↦ (hd w (interior_subset hw)).differentiableAt.differentiableWithinAt)
        fun w hw ↦ ?_
      rw [interior_Ici] at hw
      have e := (hd w (le_of_lt hw)).deriv
      have h1 := hs2 w hw
      have h2 := hb w (hw₁.trans hw) h1.ne
      have h3 := mul_le_mul_of_nonneg_left (right_le hn l hw₁ hs2 hw)
        (show 0 ≤ ((n : ℝ) - 1) * (xx l w - shape w) from
          mul_nonneg (by linarith) (by linarith))
      refine le_of_eq_of_le e ?_
      have h4 := mul_nonneg (Real.exp_pos ((n - 1) * dd l w₁ w)).le
        (show 0 ≤ ff n l w - (n - 1) * (xx l w - shape w) *
          ((∫ u in Ioi 0, ff n l u) - left n l w) by linarith)
      linarith
    intro w hw1
    refine hconv _ _ _ ?_
    have h1 := hm self_mem_Ici hw1 hw1
    simpa only [hd0, mul_zero, Real.exp_zero, one_mul] using h1

/-- The tail given the mean of the logarithms. -/
private theorem slice_tail (hn : 2 ≤ n) (l : ℝ) {w₁ : ℝ} (hw₁ : 0 < w₁) (h : xx l w₁ = shape w₁)
    {b : ℝ} (hb : 0 ≤ b) :
    ∫⁻ w in {w | 0 < w ∧ b < dd l w₁ w}, ENNReal.ofReal (Real.exp (-(n * xx l w))) ∂refMeasure n ≤
      ENNReal.ofReal (Real.exp (-((n - 1) * b))) *
        ∫⁻ w, ENNReal.ofReal (Real.exp (-(n * xx l w))) ∂refMeasure n := by
  have hn' : (2 : ℝ) ≤ n := by exact_mod_cast hn
  rcases hb.eq_or_lt with rfl | hb
  · rw [mul_zero, neg_zero, Real.exp_zero, ENNReal.ofReal_one, one_mul]
    exact setLIntegral_le_lintegral _ _
  obtain ⟨hL, hR⟩ := sides hn l hw₁ h
  have hi := integrableOn_ff hn l
  have hpos : ∀ᵐ w ∂volume.restrict (Ioi 0), 0 ≤ ff n l w :=
    (ae_restrict_mem measurableSet_Ioi).mono fun w hw ↦ ff_nonneg hn l hw
  have hdd : Measurable (dd l w₁) := by
    unfold dd xx
    fun_prop
  have hS : MeasurableSet {w | 0 < w ∧ b < dd l w₁ w} :=
    (measurableSet_lt measurable_const measurable_id).inter (measurableSet_lt measurable_const hdd)
  set T := ∫ u in Ioi 0, ff n l u with hT
  set q := Real.exp (-((n - 1) * b)) with hq
  have hq0 : 0 < q := Real.exp_pos _
  have hqle {d : ℝ} (hd : b ≤ d) : Real.exp (-((n - 1) * d)) ≤ q :=
    Real.exp_le_exp.mpr (neg_le_neg (mul_le_mul_of_nonneg_left hd (by linarith)))
  have hleft {u : ℝ} (hu : 0 ≤ u) :
      ∫⁻ w in Ioc 0 u, ENNReal.ofReal (ff n l w) = ENNReal.ofReal (left n l u) := by
    rw [left, intervalIntegral.integral_of_le hu, ofReal_integral_eq_lintegral_ofReal
      (hi.mono_set Ioc_subset_Ioi_self)
      ((ae_restrict_mem measurableSet_Ioc).mono fun w hw ↦ ff_nonneg hn l hw.1)]
  have hleft0 {u : ℝ} (hu : 0 ≤ u) : 0 ≤ left n l u := by
    rw [left, intervalIntegral.integral_of_le hu]
    exact setIntegral_nonneg measurableSet_Ioc fun w hw ↦ ff_nonneg hn l hw.1
  have hsplit {u : ℝ} (hu : 0 ≤ u) : ∫ w in Ioi u, ff n l w = T - left n l u := by
    rw [hT, ← Ioc_union_Ioi_eq_Ioi hu, setIntegral_union Ioc_disjoint_Ioi_same measurableSet_Ioi
      (hi.mono_set Ioc_subset_Ioi_self) (hi.mono_set (Ioi_subset_Ioi hu)), left,
      intervalIntegral.integral_of_le hu]
    ring
  have hright {u : ℝ} (hu : 0 ≤ u) :
      ∫⁻ w in Ici u, ENNReal.ofReal (ff n l w) = ENNReal.ofReal (T - left n l u) := by
    rw [← restrict_Ioi_eq_restrict_Ici, ← hsplit hu, ofReal_integral_eq_lintegral_ofReal
      (hi.mono_set (Ioi_subset_Ioi hu))
      ((ae_restrict_mem measurableSet_Ioi).mono fun w hw ↦ ff_nonneg hn l (hu.trans_lt hw))]
  have hright0 {u : ℝ} (hu : 0 ≤ u) : 0 ≤ T - left n l u := by
    rw [← hsplit hu]
    exact setIntegral_nonneg measurableSet_Ioi fun w hw ↦ ff_nonneg hn l (hu.trans_lt hw)
  -- The loss at a limit point of the set.
  have hclos {B : Set ℝ} {u : ℝ} (hu : 0 < u) (hB : ∀ w ∈ B, b < dd l w₁ w) (hm : u ∈ closure B) :
      b ≤ dd l w₁ u :=
    ge_of_tendsto_of_frequently (hasDerivAt_dd l w₁ hu).continuousAt
      ((mem_closure_iff_frequently.mp hm).mono fun w hw ↦ (hB w hw).le)
  set A := {w | 0 < w ∧ b < dd l w₁ w} with hA
  have hA1 (w : ℝ) (hw : w ∈ A) : 0 < w ∧ b < dd l w₁ w := hw
  have h1 : ∫⁻ w in A ∩ Iic w₁, ENNReal.ofReal (ff n l w) ≤
      ENNReal.ofReal (q * left n l w₁) := by
    rcases (A ∩ Iic w₁).eq_empty_or_nonempty with he | ⟨z, hz⟩
    · rw [he, setLIntegral_empty]
      exact bot_le
    have hbdd : BddAbove (A ∩ Iic w₁) := ⟨w₁, fun w hw ↦ hw.2⟩
    set u := sSup (A ∩ Iic w₁)
    have hu0 : 0 < u := (hA1 z hz.1).1.trans_le (le_csSup hbdd hz)
    have hu1 : u ≤ w₁ := csSup_le ⟨z, hz⟩ fun w hw ↦ hw.2
    have hbu : b ≤ dd l w₁ u := hclos (B := A ∩ Iic w₁) hu0 (fun w hw ↦ (hA1 w hw.1).2)
      (csSup_mem_closure ⟨z, hz⟩ hbdd)
    refine (lintegral_mono_set (show A ∩ Iic w₁ ⊆ Ioc 0 u from
      fun w hw ↦ ⟨(hA1 w hw.1).1, le_csSup hbdd hw⟩)).trans ?_
    rw [hleft hu0.le]
    exact ENNReal.ofReal_le_ofReal ((hL u hu0 hu1).trans
      (mul_le_mul_of_nonneg_right (hqle hbu) (hleft0 hw₁.le)))
  have h2 : ∫⁻ w in A ∩ Ioi w₁, ENNReal.ofReal (ff n l w) ≤
      ENNReal.ofReal (q * (T - left n l w₁)) := by
    rcases (A ∩ Ioi w₁).eq_empty_or_nonempty with he | ⟨z, hz⟩
    · rw [he, setLIntegral_empty]
      exact bot_le
    have hbdd : BddBelow (A ∩ Ioi w₁) := ⟨w₁, fun w hw ↦ le_of_lt hw.2⟩
    set u := sInf (A ∩ Ioi w₁)
    have hu1 : w₁ ≤ u := le_csInf ⟨z, hz⟩ fun w hw ↦ le_of_lt hw.2
    have hu0 : 0 < u := hw₁.trans_le hu1
    have hbu : b ≤ dd l w₁ u := hclos (B := A ∩ Ioi w₁) hu0 (fun w hw ↦ (hA1 w hw.1).2)
      (csInf_mem_closure ⟨z, hz⟩ hbdd)
    refine (lintegral_mono_set (show A ∩ Ioi w₁ ⊆ Ici u from fun w hw ↦ csInf_le hbdd hw)).trans ?_
    rw [hright hu0.le]
    exact ENNReal.ofReal_le_ofReal ((hR u hu1).trans
      (mul_le_mul_of_nonneg_right (hqle hbu) (hright0 hw₁.le)))
  have htot := lintegral_ff hn l MeasurableSet.univ
  rw [Measure.restrict_univ, univ_inter, ← ofReal_integral_eq_lintegral_ofReal hi hpos] at htot
  rw [lintegral_ff hn l hS, htot, ← ENNReal.ofReal_mul hq0.le,
    inter_eq_self_of_subset_left (show A ⊆ Ioi 0 from fun w hw ↦ (hA1 w hw).1)]
  calc _ ≤ (∫⁻ w in A ∩ Iic w₁, ENNReal.ofReal (ff n l w)) +
        ∫⁻ w in A ∩ Ioi w₁, ENNReal.ofReal (ff n l w) := by
        conv_lhs => rw [← inter_union_compl A (Iic w₁), compl_Iic]
        exact lintegral_union_le _ _ _
    _ ≤ ENNReal.ofReal (q * left n l w₁) + ENNReal.ofReal (q * (T - left n l w₁)) :=
        add_le_add h1 h2
    _ = _ := by
        rw [← ENNReal.ofReal_add (mul_nonneg hq0.le (hleft0 hw₁.le))
          (mul_nonneg hq0.le (hright0 hw₁.le))]
        congr 1
        ring

/-! ## The null fit -/

private theorem exists_digamma_eq (l : ℝ) : ∃ a > 0, digamma a = l := by
  have hk (a : ℝ) : digamma a = Real.log a - scoreGap a := by rw [scoreGap]; ring
  set a := Real.exp l
  set b := Real.exp (l + 1) + 1
  have ha : 0 < a := Real.exp_pos _
  have hab : a ≤ b := by
    have := Real.exp_le_exp.mpr (show l ≤ l + 1 by linarith)
    change Real.exp l ≤ Real.exp (l + 1) + 1
    linarith
  have hb : 0 < b := ha.trans_le hab
  have hc : ContinuousOn digamma (Icc a b) := fun x hx ↦
    (hasDerivAt_digamma (ha.trans_le hx.1)).continuousAt.continuousWithinAt
  have h1 : digamma a ≤ l := by
    rw [hk, Real.log_exp]
    linarith [scoreGap_pos ha]
  have h2 : l ≤ digamma b := by
    have h3 : b⁻¹ ≤ 1 := inv_le_one_of_one_le₀ (by
      change 1 ≤ Real.exp (l + 1) + 1
      linarith [Real.exp_pos (l + 1)])
    have h4 : l + 1 ≤ Real.log b := by
      rw [Real.le_log_iff_exp_le hb]
      change Real.exp (l + 1) ≤ Real.exp (l + 1) + 1
      linarith
    rw [hk]
    linarith [scoreGap_lt_inv hb]
  obtain ⟨x, hx, he⟩ := intermediate_value_Icc hab hc ⟨h1, h2⟩
  exact ⟨x, ha.trans_le hx.1, he⟩

private noncomputable def nullShape (l : ℝ) : ℝ := (exists_digamma_eq l).choose

private theorem nullShape_spec (l : ℝ) : 0 < nullShape l ∧ digamma (nullShape l) = l :=
  (exists_digamma_eq l).choose_spec

private theorem monotone_nullShape : Monotone nullShape := fun l m h ↦ by
  obtain ⟨h1, h2⟩ := nullShape_spec l
  obtain ⟨h3, h4⟩ := nullShape_spec m
  by_contra! hlt
  have := digamma_strictMono h3 h1 hlt
  rw [h2, h4] at this
  linarith

private noncomputable def crit (l : ℝ) : ℝ := scoreGap (nullShape l)

private theorem crit_pos (l : ℝ) : 0 < crit l := scoreGap_pos (nullShape_spec l).1

private theorem xx_crit (l : ℝ) : xx l (crit l) = shape (crit l) := by
  obtain ⟨h1, h2⟩ := nullShape_spec l
  rw [xx, crit, shape_scoreGap h1, scoreGap, h2, add_sub_cancel, Real.exp_log h1]

private theorem measurable_crit : Measurable crit :=
  Antitone.measurable fun _ _ h ↦
    scoreGap_strictAnti.antitoneOn (nullShape_spec _).1 (nullShape_spec _).1 (monotone_nullShape h)

private theorem stat_scale_le (p : Truth) (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (hw : 0 < logRatio x) : stat Prod.snd n p x ≤ ENNReal.ofReal (2 * n *
      dd (Real.log (avg x) - logRatio x - Real.log p.1.2)
        (crit (Real.log (avg x) - logRatio x - Real.log p.1.2)) (logRatio x)) := by
  have hm := avg_pos hn hx
  have hθ := p.scale_pos
  set l := Real.log (avg x) - logRatio x - Real.log p.1.2 with hl
  obtain ⟨ha, hda⟩ := nullShape_spec l
  refine (stat_le Prod.snd p hn hx hw (q := (nullShape l, p.1.2)) ⟨ha, hθ⟩ rfl).trans_eq ?_
  congr 2
  have hs : shape (crit l) = nullShape l := shape_scoreGap ha
  have hx1 : xx l (crit l) = nullShape l := (xx_crit l).trans hs
  have hx2 : xx l (logRatio x) = avg x / p.1.2 := by
    rw [xx, hl, show Real.log (avg x) - logRatio x - Real.log p.1.2 + logRatio x =
      Real.log (avg x) - Real.log p.1.2 by ring, Real.exp_sub, Real.exp_log hm, Real.exp_log hθ]
  have hk : Real.log (nullShape l) = l + crit l := by
    rw [crit, scoreGap, hda]
    ring
  simp only [loss]
  rw [dd, hx1, hx2, cost, cost, hs, prof, prof, prof, h,
    Real.log_div hm.ne' (mul_pos ha hθ).ne', Real.log_mul ha.ne' hθ.ne', hk, hl]
  have e : nullShape l * (avg x / (nullShape l * p.1.2)) = avg x / p.1.2 := by field_simp
  have e2 (A B : ℝ) : nullShape l * (avg x / (nullShape l * p.1.2) - A - B) =
      avg x / p.1.2 - nullShape l * A - nullShape l * B := by
    rw [mul_sub, mul_sub, e]
  rw [← hl, e2]
  ring

/-! ## The scale -/

/-- **The scale at every sample size.** For `n ≥ 2` gamma observations, every truth and every
`c ≥ 0`, `P (D > c) ≤ exp (-c (n - 1) / (2 n))`. -/
theorem finite_scale_tail (hn : 2 ≤ n) (p : Truth) {c : ℝ} (hc : 0 ≤ c) :
    sampleLaw n p {x | ENNReal.ofReal c < stat Prod.snd n p x} ≤
      ENNReal.ofReal (Real.exp (-c * (n - 1) / (2 * n))) := by
  have hn0 : 0 < n := by omega
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn0
  have hθ := p.scale_pos
  set b := c / (2 * n) with hb
  have hb0 : 0 ≤ b := by positivity
  set g : ℝ × ℝ → ℝ := fun q ↦
    dd (q.2 - q.1 - Real.log p.1.2) (crit (q.2 - q.1 - Real.log p.1.2)) q.1 with hg
  have hgm : Measurable g := by
    have h1 := measurable_crit
    simp only [hg, dd, xx]
    fun_prop
  set S : Set (ℝ × ℝ) := {q | 0 < q.1 ∧ b < g q} with hS
  have hSm : MeasurableSet S := (measurableSet_lt measurable_const measurable_fst).inter
    (measurableSet_lt measurable_const hgm)
  have hmt : Measurable fun x : Fin n → ℝ ↦ (logRatio x, Real.log (avg x)) := by
    have : Measurable (avg (n := n)) := by
      unfold avg
      fun_prop
    exact measurable_logRatio.prodMk this.log
  have h1 : sampleLaw n p {x | ENNReal.ofReal c < stat Prod.snd n p x} ≤
      ∫⁻ x, S.indicator (fun _ ↦ 1) (logRatio x, Real.log (avg x)) ∂sampleLaw n p := by
    have hm : MeasurableSet {x : Fin n → ℝ | (logRatio x, Real.log (avg x)) ∈ S} := hmt hSm
    have e : ∫⁻ x, S.indicator (fun _ ↦ (1 : ℝ≥0∞)) (logRatio x, Real.log (avg x)) ∂sampleLaw n p =
        sampleLaw n p {x : Fin n → ℝ | (logRatio x, Real.log (avg x)) ∈ S} := by
      rw [← lintegral_indicator_one hm]
      rfl
    rw [e]
    refine measure_mono_ae ?_
    filter_upwards [ae_sample p hn] with x hx (h2 : _ < _)
    have h3 := h2.trans_le (stat_scale_le p hn0 hx.1 hx.2)
    rw [ENNReal.ofReal_lt_ofReal_iff_of_nonneg hc] at h3
    refine ⟨hx.2, ?_⟩
    change c / (2 * n) < _
    rwa [div_lt_iff₀ (by positivity), mul_comm]
  obtain ⟨C, -, hC⟩ := lintegral_sample hn0 p
  -- Integrate over the mean of the logarithms last.
  have key (F : ℝ × ℝ → ℝ≥0∞) (hF : Measurable F) :
      ∫⁻ x, F (logRatio x, Real.log (avg x)) ∂sampleLaw n p =
        C * ∫⁻ t, ENNReal.ofReal (Real.exp (n * p.1.1 * t)) *
          ∫⁻ w, F (w, t + w) * ENNReal.ofReal (Real.exp (-(n * xx (t - Real.log p.1.2) w)))
            ∂refMeasure n := by
    have hmx : Measurable fun q : ℝ × ℝ ↦ xx (q.2 - Real.log p.1.2) q.1 := by
      unfold xx
      fun_prop
    rw [hC F hF]
    congr 1
    have h2 (w : ℝ) : ∫⁻ t, F (w, t) * ENNReal.ofReal
        (Real.exp (n * p.1.1 * (t - w) - n * p.1.2⁻¹ * Real.exp t)) =
        ∫⁻ t, ENNReal.ofReal (Real.exp (n * p.1.1 * t)) * (F (w, t + w) *
          ENNReal.ofReal (Real.exp (-(n * xx (t - Real.log p.1.2) w)))) := by
      rw [← lintegral_add_right_eq_self _ w]
      refine lintegral_congr fun t ↦ ?_
      have e : n * p.1.1 * (t + w - w) - n * p.1.2⁻¹ * Real.exp (t + w) =
          n * p.1.1 * t + -(n * xx (t - Real.log p.1.2) w) := by
        rw [xx, show t - Real.log p.1.2 + w = t + w - Real.log p.1.2 by ring, Real.exp_sub,
          Real.exp_log hθ]
        ring
      rw [e, Real.exp_add, ENNReal.ofReal_mul (Real.exp_pos _).le]
      ring
    simp only [h2]
    have hm : Measurable fun q : ℝ × ℝ ↦ ENNReal.ofReal (Real.exp (n * p.1.1 * q.2)) *
        (F (q.1, q.2 + q.1) *
          ENNReal.ofReal (Real.exp (-(n * xx (q.2 - Real.log p.1.2) q.1)))) := by
      have hF' : Measurable fun q : ℝ × ℝ ↦ F (q.1, q.2 + q.1) := hF.comp (by fun_prop)
      fun_prop
    rw [lintegral_lintegral_swap hm.aemeasurable]
    exact lintegral_congr fun t ↦ lintegral_const_mul' _ _ ENNReal.ofReal_ne_top
  have h2 := key (fun _ ↦ 1) measurable_const
  rw [lintegral_one, measure_univ] at h2
  simp only [one_mul] at h2
  refine h1.trans ?_
  rw [key _ (measurable_const.indicator hSm)]
  have h3 (t : ℝ) : ∫⁻ w, S.indicator (fun _ ↦ 1) (w, t + w) *
      ENNReal.ofReal (Real.exp (-(n * xx (t - Real.log p.1.2) w))) ∂refMeasure n ≤
      ENNReal.ofReal (Real.exp (-((n - 1) * b))) *
        ∫⁻ w, ENNReal.ofReal (Real.exp (-(n * xx (t - Real.log p.1.2) w))) ∂refMeasure n := by
    set l := t - Real.log p.1.2 with hl
    refine le_trans (le_of_eq ?_) (slice_tail hn l (crit_pos l) (xx_crit l) hb0)
    have hdd : Measurable (dd l (crit l)) := by
      unfold dd xx
      fun_prop
    have hS' : MeasurableSet {w | 0 < w ∧ b < dd l (crit l) w} :=
      (measurableSet_lt measurable_const measurable_id).inter
        (measurableSet_lt measurable_const hdd)
    rw [← lintegral_indicator hS']
    refine lintegral_congr fun w ↦ ?_
    have e : g (w, t + w) = dd l (crit l) w := by
      simp only [hg]
      rw [show t + w - w - Real.log p.1.2 = l by rw [hl]; ring]
    by_cases h4 : 0 < w ∧ b < dd l (crit l) w
    · have h5 : (w, t + w) ∈ S := ⟨h4.1, by rw [e]; exact h4.2⟩
      rw [indicator_of_mem h5, one_mul,
        indicator_of_mem (show w ∈ {w | 0 < w ∧ b < dd l (crit l) w} from h4)]
    · have h5 : (w, t + w) ∉ S := fun h5 ↦ h4 ⟨h5.1, by rw [← e]; exact h5.2⟩
      rw [indicator_of_notMem h5, zero_mul,
        indicator_of_notMem (show w ∉ {w | 0 < w ∧ b < dd l (crit l) w} from h4)]
  calc _ ≤ C * ∫⁻ t, ENNReal.ofReal (Real.exp (-((n - 1) * b))) *
        (ENNReal.ofReal (Real.exp (n * p.1.1 * t)) * ∫⁻ w,
          ENNReal.ofReal (Real.exp (-(n * xx (t - Real.log p.1.2) w))) ∂refMeasure n) := by
        refine mul_le_mul_right (lintegral_mono fun t ↦ ?_) C
        refine (mul_le_mul_right (h3 t) _).trans_eq ?_
        ring
    _ = ENNReal.ofReal (Real.exp (-((n - 1) * b))) := by
        rw [lintegral_const_mul' _ _ ENNReal.ofReal_ne_top, mul_left_comm, ← h2, mul_one]
    _ = _ := by
        congr 2
        rw [hb]
        ring

/-- **Coverage for the scale.** The likelihood ratio set with cutoff `2 log 20 n / (n - 1)` covers
the scale with probability at least `0.95`, for every truth and every `n ≥ 2`. -/
theorem finite_scale_coverage (hn : 2 ≤ n) (p : Truth) :
    0.95 ≤ (sampleLaw n p).real {x | p.1.2 ∈ wilksSet Prod.snd (finiteCutoff n) x} := by
  refine coverage_of_tail (φ := Prod.snd) ?_
  rw [← finiteCutoff_level hn]
  exact finite_scale_tail hn p (finiteCutoff_pos hn).le

/-- **The exact cutoff for the scale.** At sample size `n ≥ 2` the smallest cutoff whose rejection
probability is at most `1 / 20` for every truth is `2 log 20 n / (n - 1)`. -/
theorem isLeast_finiteCutoff_scale (hn : 2 ≤ n) :
    IsLeast (validCutoffs Prod.snd n) (ENNReal.ofReal (finiteCutoff n)) := by
  refine ⟨fun p ↦ ?_, fun c hc ↦ scale_cutoff_ge hn hc⟩
  refine (finite_scale_tail hn p (finiteCutoff_pos hn).le).trans_eq ?_
  rw [finiteCutoff_level hn, one_div, ENNReal.ofReal_inv_of_pos (by norm_num)]
  norm_num

end Asymptotics.Uniform.GammaCorner

end
