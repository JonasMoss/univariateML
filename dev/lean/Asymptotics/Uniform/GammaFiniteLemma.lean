module

public import Asymptotics.Uniform.GammaFiniteRenewal
public import Asymptotics.Uniform.GammaFiniteSign
public import Asymptotics.Uniform.GammaFiniteTwo
import Mathlib.Analysis.Calculus.Deriv.Slope
import Mathlib.MeasureTheory.Integral.Layercake
import Mathlib.Tactic

set_option linter.style.header false

/-! # Lemma 1 for every sample size

Let `K = refVolume n` and let `s = cost` be the negative maximal profile, with derivative `shape`.

* `logRatioGrowth`: for `n ≥ 2`, `K w exp (- (n - 1) s w)` is nondecreasing. This is Lemma 1 of the
  chapter.
* `finite_mean_tail`, `finite_mean_coverage`, `isLeast_finiteCutoff_mean`: the consequences for
  the mean, for every sample size `n ≥ 2` and every truth, without any hypothesis.

For `n ≥ 3` it is enough that `h = K' / K` exceeds `(n - 1) shape`. Suppose that `h w` first meets
`(n - 1) shape (w + ε)` at `w₀`. Up to `w₀` the ratio of `K` to `exp ((n - 1) s (· + ε))` increases,
which bounds `K (w₀ - x) / K w₀` from above by a power. The renewal equation then bounds the
derivative of `w K' w` at `w₀` from below, and `kernel_integral_gt` contradicts the meeting.

These are Lemma 1 and Steps 5 and 6 of `dev/research/uniform-wilks/gamma-finite.md`.

## Deviations

* The chapter compares `K` with `J = exp ((n - 1) s)` and then bounds the integral for `J`. Here
  the bound for `J (v - x) / J v` is inserted before the comparison, so that (C) is not stated.
* The chapter differentiates the renewal equation. Here Fatou's lemma bounds the left difference
  quotients, so that no second derivative of `K` is needed.
* The chapter integrates by parts with the second derivative of the kernel. Here the comparison of
  the integrals is the layer cake formula for the antitone kernel `kernelDeriv n`.
-/

public section

open Filter Set MeasureTheory Topology UnivariateML.Gamma
open scoped ENNReal

namespace Asymptotics.Uniform.GammaCorner

variable {n : ℕ}

/-! ## A comparison of integrals -/

/-- If `γ` gives no more mass than `α` to every interval `(0, y]`, with `y ≤ Y`, and none beyond
`Y`, then antitone functions have the larger integral under `α`. -/
private theorem lintegral_antitone_le {α γ : Measure ℝ} (ha : ∀ x, α {x} = 0) {Y : ℝ} (hY : 0 < Y)
    (h0 : γ (Ioi Y) = 0) (h : ∀ y, 0 < y → y ≤ Y → γ (Ioc 0 y) ≤ α (Ioc 0 y)) {r : ℝ → ℝ}
    (hr : AntitoneOn r (Ioi 0)) (hr0 : ∀ x > 0, 0 ≤ r x) (hm : Measurable r) :
    ∫⁻ x in Ioi 0, ENNReal.ofReal (r x) ∂γ ≤ ∫⁻ x in Ioi 0, ENNReal.ofReal (r x) ∂α := by
  have key (S : Set ℝ) (hS : S ⊆ Ioi 0) (hd : ∀ x ∈ S, ∀ y, 0 < y → y ≤ x → y ∈ S) :
      γ S ≤ α S := by
    by_cases hb : ∃ y ∈ S, Y ≤ y
    · obtain ⟨y, hy, hYy⟩ := hb
      have h1 : Ioc 0 Y ⊆ S := fun x hx ↦ hd y hy x hx.1 (hx.2.trans hYy)
      have h2 : S ⊆ Ioc 0 Y ∪ Ioi Y := fun x hx ↦ by
        rcases le_or_gt x Y with h3 | h3
        · exact Or.inl ⟨hS hx, h3⟩
        · exact Or.inr h3
      calc γ S ≤ γ (Ioc 0 Y) + γ (Ioi Y) := (measure_mono h2).trans (measure_union_le _ _)
        _ ≤ α (Ioc 0 Y) := by rw [h0, add_zero]; exact h Y hY le_rfl
        _ ≤ α S := measure_mono h1
    push Not at hb
    rcases S.eq_empty_or_nonempty with rfl | ⟨z, hz⟩
    · simp
    have hbdd : BddAbove S := ⟨Y, fun y hy ↦ (hb y hy).le⟩
    have h1 : 0 < sSup S := (hS hz).trans_le (le_csSup hbdd hz)
    calc γ S ≤ γ (Ioc 0 (sSup S)) := measure_mono fun x hx ↦ ⟨hS hx, le_csSup hbdd hx⟩
      _ ≤ α (Ioc 0 (sSup S)) := h _ h1 (csSup_le ⟨z, hz⟩ fun y hy ↦ (hb y hy).le)
      _ ≤ α (Ioo 0 (sSup S)) + α {sSup S} := by
        rw [← Ioo_union_right h1]
        exact measure_union_le _ _
      _ = α (Ioo 0 (sSup S)) := by rw [ha, add_zero]
      _ ≤ α S := measure_mono fun x hx ↦ by
        obtain ⟨y, hy, hxy⟩ := exists_lt_of_lt_csSup ⟨z, hz⟩ hx.2
        exact hd y hy x hx.1 hxy.le
  have e (μ : Measure ℝ) : ∫⁻ x in Ioi 0, ENNReal.ofReal (r x) ∂μ =
      ∫⁻ t in Ioi 0, μ ({x | t < r x} ∩ Ioi 0) := by
    rw [lintegral_eq_lintegral_meas_lt (μ.restrict (Ioi 0))
      ((ae_restrict_mem measurableSet_Ioi).mono hr0) hm.aemeasurable]
    exact lintegral_congr fun t ↦
      Measure.restrict_apply (measurableSet_lt measurable_const hm)
  rw [e, e]
  exact lintegral_mono fun t ↦ key _ inter_subset_right fun x hx y hy hyx ↦
    ⟨lt_of_lt_of_le hx.1 (hr hy hx.2 hyx), hy⟩

/-! ## The fitted shape -/

theorem hasDerivAt_shape {w : ℝ} (hw : 0 < w) :
    HasDerivAt shape (-(shape w ^ 2 * (curv (shape w))⁻¹)) w := by
  have ha := shape_pos hw
  have h1 := hasDerivAt_scoreGap ha
  have hc := curv_pos ha
  refine (HasDerivAt.of_local_left_inverse (continuousAt_shape hw) h1
    (div_ne_zero (neg_ne_zero.mpr hc.ne') (by positivity)) ?_).congr_deriv ?_
  · filter_upwards [Ioi_mem_nhds hw] with v hv using scoreGap_shape hv
  · field_simp

/-- The bound for `J (v - x) / J v`. -/
private theorem exp_cost_le {v x c : ℝ} (hx : 0 ≤ x) (hxv : x < v) (hc : 0 ≤ c) :
    0 < 1 - (curv (shape v))⁻¹ * shape v * x ∧
    Real.exp (c * (cost (v - x) - cost v)) ≤
      (1 - (curv (shape v))⁻¹ * shape v * x) ^ (c / (curv (shape v))⁻¹) := by
  have hv : 0 < v := hx.trans_lt hxv
  set a := shape v with ha
  have ha0 : 0 < a := shape_pos hv
  have hm := curv_pos ha0
  set m := curv a with hmd
  have h1 (y : ℝ) (hy : 0 ≤ y) (hyv : y < v) :
      0 < 1 - m⁻¹ * a * y ∧ a / (1 - m⁻¹ * a * y) ≤ shape (v - y) := by
    have hvy : 0 < v - y := by linarith
    have hs := shape_pos hvy
    have has : a ≤ shape (v - y) := by
      have h2 := monotone_inv_shape (show v - y ≤ v by linarith)
      exact (inv_le_inv₀ hs ha0).mp h2
    have h2 := (scoreGap_sub_bounds (c := 0) (C := m) ha0 has
      (fun z hz ↦ (curv_pos (ha0.trans_le hz.1)).le)
      fun z hz ↦ antitoneOn_curv ha0 (ha0.trans_le hz.1) hz.1).2
    rw [scoreGap_shape hvy, ha, scoreGap_shape hv, ← ha] at h2
    have h3 : (shape (v - y))⁻¹ ≤ (1 - m⁻¹ * a * y) / a := by
      have e : (1 - m⁻¹ * a * y) / a = a⁻¹ - m⁻¹ * y := by field_simp
      rw [e]
      have h4 := mul_le_mul_of_nonneg_left h2 (inv_pos.mpr hm).le
      rw [← mul_assoc, inv_mul_cancel₀ hm.ne'] at h4
      linarith
    have h4 : 0 < 1 - m⁻¹ * a * y := by
      have h5 := (inv_pos.mpr hs).trans_le h3
      exact (div_pos_iff_of_pos_right ha0).mp h5
    refine ⟨h4, ?_⟩
    have h5 := inv_anti₀ (inv_pos.mpr hs) h3
    rwa [inv_inv, inv_div] at h5
  have hd (y : ℝ) (hy : y ∈ Ico 0 v) :
      HasDerivAt (fun y ↦ cost (v - y) - m * Real.log (1 - m⁻¹ * a * y))
        (-shape (v - y) + a / (1 - m⁻¹ * a * y)) y := by
    have h2 := (hasDerivAt_cost (show 0 < v - y by linarith [hy.2])).comp y
      ((hasDerivAt_id y).const_sub v)
    have h3 := ((((hasDerivAt_id y).const_mul (m⁻¹ * a)).const_sub 1).log
      (h1 y hy.1 hy.2).1.ne').const_mul m
    refine (h2.sub h3).congr_deriv ?_
    have := (h1 y hy.1 hy.2).1.ne'
    simp only [id]
    field_simp
    ring
  have hanti : AntitoneOn (fun y ↦ cost (v - y) - m * Real.log (1 - m⁻¹ * a * y)) (Ico 0 v) := by
    refine antitoneOn_of_deriv_nonpos (convex_Ico _ _)
      (fun y hy ↦ (hd y hy).continuousAt.continuousWithinAt)
      (fun y hy ↦ (hd y (interior_subset hy)).differentiableAt.differentiableWithinAt)
      fun y hy ↦ ?_
    have hy' := interior_subset hy
    rw [(hd y hy').deriv]
    linarith [(h1 y hy'.1 hy'.2).2]
  have h2 := hanti (show (0 : ℝ) ∈ Ico 0 v from ⟨le_rfl, hv⟩) (show x ∈ Ico 0 v from ⟨hx, hxv⟩) hx
  simp only [sub_zero, mul_zero, Real.log_one] at h2
  have hpos := (h1 x hx hxv).1
  refine ⟨hpos, ?_⟩
  rw [Real.rpow_def_of_pos hpos]
  refine Real.exp_le_exp.mpr ?_
  rw [div_inv_eq_mul]
  have := mul_le_mul_of_nonneg_left h2 hc
  linarith

/-! ## The first meeting point -/

/-- The density of `K`. -/
private noncomputable def dens (n : ℕ) (w : ℝ) : ℝ := renewal n w / w

private theorem renewal_eq_zero (hn : 2 ≤ n) {w : ℝ} (hw : w ≤ 0) : renewal n w = 0 := by
  have h : ∫ x in Ioi 0, kernelDeriv n x * refVolume n (w - x) = 0 := by
    refine setIntegral_eq_zero_of_forall_eq_zero fun x (hx : 0 < x) ↦ ?_
    rw [refVolume_zero hn (by linarith), mul_zero]
  rw [renewal, h, refVolume_zero hn hw]
  simp

private theorem renewal_ge (hn : 2 ≤ n) (w : ℝ) : (n - 1) / 2 * refVolume n w ≤ renewal n w := by
  have : 0 ≤ ∫ x in Ioi 0, kernelDeriv n x * refVolume n (w - x) :=
    setIntegral_nonneg measurableSet_Ioi fun x hx ↦
      mul_nonneg (kernelDeriv_nonneg (by omega) hx) (refVolume_nonneg _ _)
  rw [renewal]
  linarith

private theorem dens_nonneg (hn : 2 ≤ n) (w : ℝ) : 0 ≤ dens n w := by
  have hn' : (2 : ℝ) ≤ n := by exact_mod_cast hn
  rcases le_total w 0 with h | h
  · rw [dens, renewal_eq_zero hn h, zero_div]
  · exact div_nonneg (le_trans (mul_nonneg (by linarith) (refVolume_nonneg _ _))
      (renewal_ge hn w)) h

private theorem hasDerivAt_dens (hn : 2 ≤ n) {w : ℝ} (hw : w ≠ 0) :
    HasDerivAt (refVolume n) (dens n w) w := by
  rcases lt_or_gt_of_ne hw with h | h
  · rw [dens, renewal_eq_zero hn h.le, zero_div]
    refine (hasDerivAt_const w (0 : ℝ)).congr_of_eventuallyEq ?_
    filter_upwards [Iio_mem_nhds h] with v hv using refVolume_zero hn (le_of_lt hv)
  · exact hasDerivAt_refVolume hn h

/-- The left difference quotients of the renewal equation. -/
private theorem lintegral_dens_le (hn : 2 ≤ n) {w₀ D : ℝ} (hw₀ : 0 < w₀) {φ : ℝ → ℝ}
    (hφ : HasDerivAt φ D w₀) (h0 : renewal n w₀ = φ w₀)
    (hle : ∀ᶠ w in 𝓝[<] w₀, φ w ≤ renewal n w) :
    ∫⁻ x in Ioi 0, ENNReal.ofReal (kernelDeriv n x * dens n (w₀ - x)) ≤
      ENNReal.ofReal (D - (n - 1) / 2 * dens n w₀) := by
  have hk := measurable_kernelDeriv n
  have hmK := (continuous_refVolume hn).measurable
  have hmono := monotone_refVolume (show 0 < n by omega)
  let δ (j : ℕ) : ℝ := 1 / ((j : ℝ) + 1)
  have hδ (j : ℕ) : 0 < δ j := by positivity
  have hδ0 : Tendsto δ atTop (𝓝 0) := tendsto_one_div_add_atTop_nhds_zero_nat
  have hslope {f : ℝ → ℝ} {f' y : ℝ} (hf : HasDerivAt f f' y) :
      Tendsto (fun j ↦ (f y - f (y - δ j)) / δ j) atTop (𝓝 f') := by
    have h1 : Tendsto (fun j ↦ -δ j) atTop (𝓝[≠] 0) := by
      refine tendsto_nhdsWithin_iff.mpr ⟨by simpa using hδ0.neg, Eventually.of_forall fun j ↦ ?_⟩
      exact neg_ne_zero.mpr (hδ j).ne'
    refine (hf.tendsto_slope_zero.comp h1).congr fun j ↦ ?_
    have := (hδ j).ne'
    simp only [Function.comp_apply, smul_eq_mul, ← sub_eq_add_neg]
    field_simp
    ring
  let q (j : ℕ) (x : ℝ) : ℝ :=
    kernelDeriv n x * ((refVolume n (w₀ - x) - refVolume n (w₀ - x - δ j)) / δ j)
  have hq0 (j : ℕ) (x : ℝ) (hx : 0 < x) : 0 ≤ q j x :=
    mul_nonneg (kernelDeriv_nonneg (by omega) hx) (div_nonneg
      (sub_nonneg.mpr (hmono (by linarith [hδ j]))) (hδ j).le)
  have hqi (j : ℕ) : IntegrableOn (q j) (Ioi 0) ∧ ∫ x in Ioi 0, q j x =
      (renewal n w₀ - renewal n (w₀ - δ j)) / δ j -
        (n - 1) / 2 * ((refVolume n w₀ - refVolume n (w₀ - δ j)) / δ j) := by
    have i1 := integrableOn_kernel_refVolume hn w₀
    have i2 := integrableOn_kernel_refVolume hn (w₀ - δ j)
    have e (x : ℝ) : q j x = (kernelDeriv n x * refVolume n (w₀ - x) -
        kernelDeriv n x * refVolume n (w₀ - δ j - x)) / δ j := by
      simp only [q]
      rw [show w₀ - x - δ j = w₀ - δ j - x by ring]
      ring
    have e' : q j = fun x ↦ (kernelDeriv n x * refVolume n (w₀ - x) -
        kernelDeriv n x * refVolume n (w₀ - δ j - x)) / δ j := funext e
    rw [e']
    refine ⟨(i1.sub i2).div_const _, ?_⟩
    rw [integral_div, integral_sub i1 i2, renewal, renewal]
    ring
  have hlim := (hslope hφ).sub
    ((hslope (hasDerivAt_dens hn hw₀.ne')).const_mul (((n : ℝ) - 1) / 2))
  have hδw : Tendsto (fun j ↦ w₀ - δ j) atTop (𝓝[<] w₀) := by
    refine tendsto_nhdsWithin_iff.mpr ⟨by simpa using hδ0.const_sub w₀,
      Eventually.of_forall fun j ↦ ?_⟩
    exact sub_lt_self _ (hδ j)
  calc ∫⁻ x in Ioi 0, ENNReal.ofReal (kernelDeriv n x * dens n (w₀ - x))
      ≤ ∫⁻ x in Ioi 0, liminf (fun j ↦ ENNReal.ofReal (q j x)) atTop := by
        have hne : ∀ᵐ x : ℝ, x ≠ w₀ := by
          rw [ae_iff]
          simp
        refine lintegral_mono_ae ((ae_restrict_of_ae hne).mono fun x hx ↦ ?_)
        have h1 := (hslope (hasDerivAt_dens hn (sub_ne_zero.mpr hx.symm))).const_mul
          (kernelDeriv n x)
        exact (ENNReal.tendsto_ofReal h1).liminf_eq.ge
    _ ≤ liminf (fun j ↦ ∫⁻ x in Ioi 0, ENNReal.ofReal (q j x)) atTop :=
        lintegral_liminf_le fun j ↦ by
          simp only [q]
          fun_prop
    _ ≤ liminf (fun j ↦ ENNReal.ofReal ((φ w₀ - φ (w₀ - δ j)) / δ j -
          (n - 1) / 2 * ((refVolume n w₀ - refVolume n (w₀ - δ j)) / δ j))) atTop := by
        refine liminf_le_liminf ?_
        filter_upwards [hδw.eventually hle] with j hj
        rw [← ofReal_integral_eq_lintegral_ofReal (hqi j).1
          ((ae_restrict_mem measurableSet_Ioi).mono (hq0 j)), (hqi j).2, h0]
        refine ENNReal.ofReal_le_ofReal (sub_le_sub_right ?_ _)
        exact div_le_div_of_nonneg_right (by linarith) (hδ j).le
    _ = _ := (ENNReal.tendsto_ofReal hlim).liminf_eq

private theorem lintegral_dens (hn : 2 ≤ n) {w₀ y : ℝ} (hy : 0 < y) (hyw : y ≤ w₀) :
    ∫⁻ x in Ioc 0 y, ENNReal.ofReal (dens n (w₀ - x)) =
      ENNReal.ofReal (refVolume n w₀ - refVolume n (w₀ - y)) := by
  obtain ⟨h1, h2⟩ := refVolume_sub hn (show 0 ≤ w₀ - y by linarith) (show w₀ - y ≤ w₀ by linarith)
  have h3 : ∫ x in (0 : ℝ)..y, dens n (w₀ - x) = refVolume n w₀ - refVolume n (w₀ - y) := by
    rw [h2, intervalIntegral.integral_comp_sub_left (dens n) w₀, sub_zero]
    rfl
  have h4 : IntervalIntegrable (fun x ↦ dens n (w₀ - x)) volume 0 y := by
    have h5 : IntervalIntegrable (dens n) volume (w₀ - y) w₀ :=
      (intervalIntegrable_iff_integrableOn_Ioc_of_le (by linarith)).mpr h1
    have h6 := h5.symm.comp_sub_left w₀
    simpa using h6
  rw [← h3, intervalIntegral.integral_of_le hy.le, ofReal_integral_eq_lintegral_ofReal
    ((intervalIntegrable_iff_integrableOn_Ioc_of_le hy.le).mp h4)
    (ae_of_all _ fun x ↦ dens_nonneg hn _)]

private theorem measurable_dens (hn : 2 ≤ n) : Measurable (dens n) :=
  (continuous_renewal hn).measurable.div measurable_id

/-- The comparison of the two integrals at the meeting point. -/
private theorem lintegral_cutPow_le (hn : 3 ≤ n) {w₀ v : ℝ} (hw₀ : 0 < w₀) (hwv : w₀ < v)
    (h : ∀ x, 0 ≤ x → x < w₀ → refVolume n (w₀ - x) ≤
      refVolume n w₀ * Real.exp ((n - 1) * (cost (v - x) - cost v))) :
    ENNReal.ofReal (refVolume n w₀ * ((n - 1) * shape v) * ∫ x in Ioi 0,
      kernelDeriv n x * cutPow (n - 1) (curv (shape v))⁻¹ (shape v * x)) ≤
      ∫⁻ x in Ioi 0, ENNReal.ofReal (kernelDeriv n x * dens n (w₀ - x)) := by
  have hn2 : 2 ≤ n := by omega
  have hn' : (3 : ℝ) ≤ n := by exact_mod_cast hn
  have hv : 0 < v := hw₀.trans hwv
  have hbd (x : ℝ) (hx : 0 ≤ x) (hxv : x < v) := exp_cost_le (c := (n : ℝ) - 1) hx hxv (by linarith)
  set a := shape v
  have ha : 0 < a := shape_pos hv
  have hm := curv_pos ha
  have hβ2 : (curv a)⁻¹ < 2 := by
    rw [inv_lt_comm₀ hm two_pos]
    linarith [half_lt_curv ha]
  set β := (curv a)⁻¹
  have hβ0 : 0 < β := inv_pos.mpr hm
  have hβc : β < n - 1 := by linarith
  have hr : 0 ≤ ((n : ℝ) - 1) / β - 1 := by
    rw [sub_nonneg, one_le_div hβ0]
    exact hβc.le
  set K₀ := refVolume n w₀
  have hK : 0 < K₀ := refVolume_pos hw₀ (by omega)
  have hmk := measurable_kernelDeriv n
  have hmd := measurable_dens hn2
  have hmF := measurable_cutPow ((n : ℝ) - 1) β
  have hk0 (x : ℝ) (hx : 0 < x) := kernelDeriv_nonneg (n := n) (by omega) hx
  set C := K₀ * ((n - 1) * a)
  have hC : 0 < C := mul_pos hK (mul_pos (by linarith) ha)
  have hm1 : Measurable fun x ↦ ENNReal.ofReal (dens n (w₀ - x)) := by fun_prop
  have hm2 : Measurable fun x ↦ ENNReal.ofReal (C * cutPow (n - 1) β (a * x)) := by fun_prop
  set α := volume.withDensity fun x ↦ ENNReal.ofReal (dens n (w₀ - x)) with hα
  set γ := volume.withDensity fun x ↦ ENNReal.ofReal (C * cutPow (n - 1) β (a * x)) with hγ
  have hα0 (x : ℝ) : α {x} = 0 := withDensity_absolutelyContinuous _ _ (by simp)
  set Y := (β * a)⁻¹ with hY
  have hY0 : 0 < Y := by positivity
  have hbY : β * a * Y = 1 := mul_inv_cancel₀ (by positivity)
  have h0 : γ (Ioi Y) = 0 := by
    rw [hγ, withDensity_apply _ measurableSet_Ioi, setLIntegral_congr_fun (g := fun _ ↦ 0)
      measurableSet_Ioi fun x (hx : Y < x) ↦ ?_, lintegral_zero]
    have h1 : 1 ≤ β * (a * x) := by
      rw [← hbY, ← mul_assoc]
      gcongr
    simp only [cutPow_eq_zero hβ0 hβc h1, mul_zero, ENNReal.ofReal_zero]
  have hα1 (y : ℝ) (hy : 0 < y) (hyw : y ≤ w₀) :
      α (Ioc 0 y) = ENNReal.ofReal (K₀ - refVolume n (w₀ - y)) := by
    rw [hα, withDensity_apply _ measurableSet_Ioc, lintegral_dens hn2 hy hyw]
  have hle (y : ℝ) (hy : 0 < y) (hyY : y ≤ Y) : γ (Ioc 0 y) ≤ α (Ioc 0 y) := by
    have hy1 : β * a * y ≤ 1 := by
      rw [← hbY]
      gcongr
    have h1 : γ (Ioc 0 y) = ENNReal.ofReal (K₀ * (1 - (1 - β * a * y) ^ (((n : ℝ) - 1) / β))) := by
      have hc := (continuous_cutPow hβ0 hβc a).const_mul C
      rw [hγ, withDensity_apply _ measurableSet_Ioc, ← ofReal_integral_eq_lintegral_ofReal
        ((hc.integrableOn_Icc (a := 0) (b := y)).mono_set Ioc_subset_Icc_self)
        (ae_of_all _ fun x ↦ mul_nonneg hC.le (cutPow_nonneg _ _ _)),
        ← intervalIntegral.integral_of_le hy.le, intervalIntegral.integral_const_mul,
        intervalIntegral_cutPow hβ0 hβc ha hy.le hy1]
      congr 1
      have : (n : ℝ) - 1 ≠ 0 := by linarith
      simp only [C]
      field_simp
    have hP : 0 ≤ (1 - β * a * y) ^ (((n : ℝ) - 1) / β) := Real.rpow_nonneg (by linarith) _
    rw [h1]
    rcases lt_or_ge y w₀ with h2 | h2
    · rw [hα1 y hy h2.le]
      refine ENNReal.ofReal_le_ofReal ?_
      have h3 := (h y hy.le h2).trans
        (mul_le_mul_of_nonneg_left (hbd y hy.le (h2.trans hwv)).2 hK.le)
      linarith
    · refine le_trans ?_ (measure_mono (Ioc_subset_Ioc_right h2))
      rw [hα1 w₀ hw₀ le_rfl, sub_self, refVolume_zero hn2 le_rfl]
      refine ENNReal.ofReal_le_ofReal ?_
      nlinarith
  have hmain := lintegral_antitone_le hα0 hY0 h0 hle (antitoneOn_kernelDeriv (show 1 ≤ n by omega))
    hk0 hmk
  rw [hα, hγ, setLIntegral_withDensity_eq_setLIntegral_mul _ hm1 (by fun_prop) measurableSet_Ioi,
    setLIntegral_withDensity_eq_setLIntegral_mul _ hm2 (by fun_prop) measurableSet_Ioi] at hmain
  refine (le_of_eq ?_).trans (hmain.trans (le_of_eq ?_))
  · rw [← integral_const_mul, ofReal_integral_eq_lintegral_ofReal]
    · refine setLIntegral_congr_fun measurableSet_Ioi fun x (hx : 0 < x) ↦ ?_
      simp only [Pi.mul_apply]
      rw [← ENNReal.ofReal_mul (mul_nonneg hC.le (cutPow_nonneg _ _ _))]
      congr 1
      ring
    · refine ((integrableOn_kernelDeriv (show 1 ≤ n by omega)).const_mul C).mono' (by fun_prop) ?_
      filter_upwards [ae_restrict_mem measurableSet_Ioi] with x (hx : 0 < x)
      have h1 := cutPow_nonneg ((n : ℝ) - 1) β (a * x)
      have h2 : cutPow (n - 1) β (a * x) ≤ 1 := cutPow_le_one hr (by positivity)
      have h3 := hk0 x hx
      rw [Real.norm_eq_abs, abs_of_nonneg (by positivity)]
      exact mul_le_mul_of_nonneg_left (mul_le_of_le_one_right h3 h2) hC.le
    · filter_upwards [ae_restrict_mem measurableSet_Ioi] with x (hx : 0 < x)
      exact mul_nonneg hC.le (mul_nonneg (hk0 x hx) (cutPow_nonneg _ _ _))
  · refine setLIntegral_congr_fun measurableSet_Ioi fun x (hx : 0 < x) ↦ ?_
    simp only [Pi.mul_apply]
    rw [← ENNReal.ofReal_mul (dens_nonneg hn2 _), mul_comm]

/-- The growth rate never meets the shifted comparison rate. -/
private theorem lt_dens (hn : 3 ≤ n) {ε : ℝ} (hε : 0 < ε) {w₁ : ℝ} (hw₁ : 0 < w₁) :
    (n - 1) * shape (w₁ + ε) * refVolume n w₁ < dens n w₁ := by
  have hn2 : 2 ≤ n := by omega
  have hn' : (3 : ℝ) ≤ n := by exact_mod_cast hn
  by_contra! hcon
  let f (w : ℝ) : ℝ := (n - 1) * shape (w + ε) * refVolume n w
  have hshape (w : ℝ) (hw : 0 ≤ w) : ContinuousAt (fun w ↦ shape (w + ε)) w :=
    ContinuousAt.comp (g := shape) (continuousAt_shape (by linarith)) (by fun_prop)
  have hf : ContinuousOn f (Ioi 0) := fun w hw ↦
    ((((hshape w (le_of_lt hw)).const_mul _)).mul
      (continuous_refVolume hn2).continuousAt).continuousWithinAt
  have hdc : ContinuousOn (dens n) (Ioi 0) :=
    (continuous_renewal hn2).continuousOn.div continuousOn_id fun x hx ↦ ne_of_gt hx
  have hsε := shape_pos hε
  -- No meeting near zero.
  have hsmall (w : ℝ) (hw : 0 < w) (hw2 : w ≤ (4 * shape ε)⁻¹) : f w < dens n w := by
    have hK := refVolume_pos (n := n) hw (by omega)
    have h1 : shape (w + ε) ≤ shape ε := by
      have h2 := monotone_inv_shape (show ε ≤ w + ε by linarith)
      exact (inv_le_inv₀ hsε (shape_pos (by linarith))).mp h2
    have h2 := renewal_ge hn2 w
    have h3 : w * shape ε ≤ 1 / 4 := by
      have := mul_le_mul_of_nonneg_right hw2 hsε.le
      refine this.trans_eq ?_
      field_simp
    simp only [f]
    rw [dens, lt_div_iff₀ hw]
    refine lt_of_lt_of_le ?_ h2
    have h4 : w * shape (w + ε) ≤ 1 / 4 := (mul_le_mul_of_nonneg_left h1 hw.le).trans h3
    have h5 : 0 < ((n : ℝ) - 1) * refVolume n w := mul_pos (by linarith) hK
    nlinarith
  set d := min w₁ (4 * shape ε)⁻¹ with hd
  have hd0 : 0 < d := lt_min hw₁ (by positivity)
  have hclosed : IsClosed {w ∈ Icc d w₁ | dens n w ≤ f w} :=
    IsClosed.isClosed_le isClosed_Icc (hdc.mono fun w hw ↦ hd0.trans_le hw.1)
      (hf.mono fun w hw ↦ hd0.trans_le hw.1)
  have hcomp : IsCompact {w ∈ Icc d w₁ | dens n w ≤ f w} :=
    isCompact_Icc.of_isClosed_subset hclosed fun w hw ↦ hw.1
  obtain ⟨w₀, ⟨hw0I, hw0le⟩, hleast⟩ :=
    hcomp.exists_isLeast ⟨w₁, ⟨min_le_left _ _, le_rfl⟩, hcon⟩
  have hw₀ : 0 < w₀ := hd0.trans_le hw0I.1
  have hbefore (w : ℝ) (hw : 0 < w) (hww : w < w₀) : f w < dens n w := by
    by_contra! h
    rcases le_total w d with h1 | h1
    · exact (hsmall w hw (h1.trans (min_le_right _ _))).not_ge h
    · exact (hleast ⟨⟨h1, hww.le.trans hw0I.2⟩, h⟩).not_gt hww
  have hev : ∀ᶠ w in 𝓝[<] w₀, 0 < w ∧ w < w₀ := Ioo_mem_nhdsLT hw₀
  have heq : dens n w₀ = f w₀ := by
    refine le_antisymm hw0le ?_
    have h1 := (hf.continuousAt (Ioi_mem_nhds hw₀)).tendsto.mono_left
      (nhdsWithin_le_nhds (s := Iio w₀))
    have h2 := (hdc.continuousAt (Ioi_mem_nhds hw₀)).tendsto.mono_left
      (nhdsWithin_le_nhds (s := Iio w₀))
    exact le_of_tendsto_of_tendsto h1 h2 (hev.mono fun w hw ↦ (hbefore w hw.1 hw.2).le)
  set v := w₀ + ε with hv
  have hv0 : 0 < v := by linarith
  have ha := shape_pos hv0
  have hK := refVolume_pos (n := n) hw₀ (by omega)
  -- Up to the meeting point the ratio of `K` to `exp ((n - 1) s (· + ε))` increases.
  have hmono : MonotoneOn (fun w ↦ refVolume n w * Real.exp (-((n - 1) * cost (w + ε))))
      (Ioc 0 w₀) := by
    have hder (w : ℝ) (hw : 0 < w) :
        HasDerivAt (fun w ↦ refVolume n w * Real.exp (-((n - 1) * cost (w + ε))))
          ((dens n w - f w) * Real.exp (-((n - 1) * cost (w + ε)))) w := by
      have h1 : HasDerivAt (fun w ↦ cost (w + ε)) (shape (w + ε)) w :=
        (hasDerivAt_cost (show 0 < w + ε by linarith)).comp_add_const w ε
      refine ((hasDerivAt_dens hn2 hw.ne').mul
        ((h1.const_mul ((n : ℝ) - 1)).neg.exp)).congr_deriv ?_
      simp only [f, Pi.neg_apply]
      ring
    refine monotoneOn_of_deriv_nonneg (convex_Ioc _ _)
      (fun w hw ↦ (hder w hw.1).continuousAt.continuousWithinAt)
      (fun w hw ↦ (hder w (interior_subset hw).1).differentiableAt.differentiableWithinAt)
      fun w hw ↦ ?_
    rw [interior_Ioc] at hw
    rw [(hder w hw.1).deriv]
    exact mul_nonneg (sub_nonneg.mpr (hbefore w hw.1 hw.2).le) (Real.exp_pos _).le
  have hratio (x : ℝ) (hx : 0 ≤ x) (hxw : x < w₀) : refVolume n (w₀ - x) ≤
      refVolume n w₀ * Real.exp ((n - 1) * (cost (v - x) - cost v)) := by
    have h1 := hmono (show w₀ - x ∈ Ioc 0 w₀ from ⟨by linarith, by linarith⟩)
      (show w₀ ∈ Ioc 0 w₀ from ⟨hw₀, le_rfl⟩) (by linarith)
    simp only at h1
    rw [show w₀ - x + ε = v - x by rw [hv]; ring, ← hv] at h1
    have h2 := mul_le_mul_of_nonneg_right h1 (Real.exp_pos ((n - 1) * cost (v - x))).le
    rw [mul_assoc, mul_assoc, ← Real.exp_add, ← Real.exp_add, neg_add_cancel, Real.exp_zero,
      mul_one] at h2
    refine h2.trans_eq ?_
    congr 2
    ring
  have h1 := lintegral_cutPow_le hn hw₀ (show w₀ < v by linarith) hratio
  have hshd : HasDerivAt (fun w ↦ shape (w + ε)) (-(shape v ^ 2 * (curv (shape v))⁻¹)) w₀ :=
    (hasDerivAt_shape hv0).comp_add_const w₀ ε
  have h2 := lintegral_dens_le hn2 hw₀ (φ := fun w ↦ w * f w)
    ((hasDerivAt_id w₀).mul ((hshd.const_mul ((n : ℝ) - 1)).mul (hasDerivAt_dens hn2 hw₀.ne')))
    (by
      simp only [← heq, dens]
      field_simp)
    (hev.mono fun w hw ↦ by
      have h3 := mul_le_mul_of_nonneg_left (hbefore w hw.1 hw.2).le hw.1.le
      refine h3.trans_eq ?_
      rw [dens]
      field_simp [hw.1.ne'])
  have h3 := h1.trans h2
  have h4 := kernel_integral_gt hn ha
  have h5 := mul_scoreGap_eq ha
  have h6 : 0 ≤ ∫ t in Ioi (0 : ℝ), binetDeriv t * Real.exp (-(shape v * t)) :=
    setIntegral_nonneg measurableSet_Ioi fun t ht ↦
      mul_nonneg (binetDeriv_pos ht).le (Real.exp_pos _).le
  rw [scoreGap_shape hv0] at h4 h5
  have hm := curv_pos ha
  have hβ2 : (curv (shape v))⁻¹ < 2 := by
    rw [inv_lt_comm₀ hm two_pos]
    linarith [half_lt_curv ha]
  set a := shape v with had
  set β := (curv a)⁻¹
  set I := ∫ x in Ioi 0, kernelDeriv n x * cutPow (n - 1) β (a * x)
  have hC : 0 < refVolume n w₀ * ((n - 1) * a) := mul_pos hK (mul_pos (by linarith) ha)
  have hI : 0 < I := by nlinarith
  rw [ENNReal.ofReal_le_ofReal_iff'] at h3
  rcases h3 with h3 | h3
  · have e : f w₀ = refVolume n w₀ * ((n - 1) * a) := by
      simp only [f]
      rw [← hv, ← had]
      ring
    have h7 : w₀ * a * (n - 1 - β) ≤ a * v * (n - 1 - β) := by
      refine mul_le_mul_of_nonneg_right ?_ (by linarith)
      rw [mul_comm]
      exact mul_le_mul_of_nonneg_left (by linarith) ha.le
    have h8 := mul_lt_mul_of_pos_left (show 1 + w₀ * a * (n - 1 - β) - (n - 1) / 2 < I by
      linarith) hC
    refine absurd h3 (not_le.mpr (lt_of_eq_of_lt ?_ h8))
    simp only [id, one_mul]
    rw [heq, e]
    ring
  · exact (mul_pos hC hI).not_ge h3

/-! ## Lemma 1 and the mean -/

private theorem logRatioGrowth_of_three_le (hn : 3 ≤ n) : LogRatioGrowth n := by
  have hn2 : 2 ≤ n := by omega
  have key (w : ℝ) (hw : 0 < w) : (n - 1) * shape w * refVolume n w ≤ dens n w := by
    have h1 : Tendsto (fun ε ↦ (n - 1) * shape (w + ε) * refVolume n w) (𝓝[>] 0)
        (𝓝 ((n - 1) * shape w * refVolume n w)) := by
      have h2 : Tendsto (fun ε ↦ w + ε) (𝓝[>] 0) (𝓝 w) := by
        have : Continuous fun ε ↦ w + ε := by fun_prop
        simpa using (this.tendsto 0).mono_left nhdsWithin_le_nhds
      exact (((continuousAt_shape hw).tendsto.comp h2).const_mul _).mul_const _
    refine le_of_tendsto h1 ?_
    filter_upwards [self_mem_nhdsWithin] with ε hε using (lt_dens hn hε hw).le
  have hder (w : ℝ) (hw : 0 < w) :
      HasDerivAt (fun w ↦ refVolume n w * Real.exp (-((n - 1) * cost w)))
        ((dens n w - (n - 1) * shape w * refVolume n w) * Real.exp (-((n - 1) * cost w))) w := by
    refine ((hasDerivAt_dens hn2 hw.ne').mul
      (((hasDerivAt_cost hw).const_mul ((n : ℝ) - 1)).neg.exp)).congr_deriv ?_
    simp only [Pi.neg_apply]
    ring
  refine monotoneOn_of_deriv_nonneg (convex_Ioi _)
    (fun w hw ↦ (hder w hw).continuousAt.continuousWithinAt)
    (fun w hw ↦ (hder w (interior_subset hw)).differentiableAt.differentiableWithinAt)
    fun w hw ↦ ?_
  have hw0 : 0 < w := interior_subset hw
  rw [(hder w hw0).deriv]
  exact mul_nonneg (sub_nonneg.mpr (key w hw0)) (Real.exp_pos _).le

/-- **Lemma 1 of the chapter.** For `n ≥ 2` the volume of `{W ≤ w}` grows at least as fast as
`exp ((n - 1) s w)`. -/
theorem logRatioGrowth (hn : 2 ≤ n) : LogRatioGrowth n := by
  rcases hn.eq_or_lt with rfl | h
  · exact logRatioGrowth_two
  · exact logRatioGrowth_of_three_le h

/-- **The mean at every sample size.** For `n ≥ 2` gamma observations, every truth and every
`c ≥ 0`, `P (D > c) ≤ exp (-c (n - 1) / (2 n))`. -/
theorem finite_mean_tail (hn : 2 ≤ n) (p : Truth) {c : ℝ} (hc : 0 ≤ c) :
    sampleLaw n p {x | ENNReal.ofReal c < stat (fun q ↦ q.1 * q.2) n p x} ≤
      ENNReal.ofReal (Real.exp (-c * (n - 1) / (2 * n))) :=
  mean_tail_of_growth (logRatioGrowth hn) hn p hc

/-- **Coverage for the mean.** The likelihood ratio set with cutoff `2 log 20 n / (n - 1)` covers
the mean with probability at least `0.95`, for every truth and every `n ≥ 2`. -/
theorem finite_mean_coverage (hn : 2 ≤ n) (p : Truth) : 0.95 ≤ (sampleLaw n p).real
    {x | p.1.1 * p.1.2 ∈ wilksSet (fun q ↦ q.1 * q.2) (finiteCutoff n) x} :=
  mean_coverage_of_growth (logRatioGrowth hn) hn p

/-- **The exact cutoff for the mean.** At sample size `n ≥ 2` the smallest cutoff whose rejection
probability is at most `1 / 20` for every truth is `2 log 20 n / (n - 1)`. -/
theorem isLeast_finiteCutoff_mean (hn : 2 ≤ n) :
    IsLeast (validCutoffs (fun q ↦ q.1 * q.2) n) (ENNReal.ofReal (finiteCutoff n)) :=
  isLeast_cutoff_mean_of_growth (logRatioGrowth hn) hn

end Asymptotics.Uniform.GammaCorner

end
