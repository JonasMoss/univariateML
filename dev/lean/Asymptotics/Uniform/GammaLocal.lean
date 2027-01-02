module

public import Asymptotics.Uniform.GammaNormal
import Mathlib.Tactic

set_option linter.style.header false

/-! # Local comparison of the gamma likelihood with its quadratic form

Let `v = α / α̂`, where `α̂` is the fitted shape. Everything here is a deterministic inequality for
`|v - 1| ≤ η`, or a probability bound that holds at every sample size and every truth.

* `h_quadratic`: `h (1 + t)` lies between `t² / (2 (1 + η))` and `t² / (2 (1 - η))` for `|t| ≤ η`.
* `score_linear`: `α (W - k α)` is `m(α) (v - 1)` up to `2 η |v - 1|`.
* `prof_gap_local`: the loss of the shape likelihood at `α` is `m(α) h v` up to `2 η h v`.
* `measure_far_shape`, `measure_far_mean`: `√n |v - 1|` and `n α h r` are bounded in probability,
  uniformly.
* `limsup_le_of_approx`, `eventually_le_of_approx`: passage to the limit with an error that
  vanishes with a truncation level.

## Deviations

These bounds replace the second-order expansions of Steps 4 and 5 of
`dev/research/uniform-wilks/gamma.md`.
-/

public section

open Filter Set MeasureTheory ProbabilityTheory Topology UnivariateML.Gamma
open scoped ENNReal NNReal

namespace Asymptotics.Uniform

/-- An upper limit with an error that vanishes with the truncation level `M`. -/
theorem limsup_le_of_approx {a : ℕ → ℝ≥0∞} {L : ℝ≥0∞} {err : ℝ → ℝ≥0∞}
    (herr : Tendsto err atTop (𝓝 0))
    (h : ∀ M > 0, ∃ b : ℕ → ℝ≥0∞, Tendsto b atTop (𝓝 L) ∧ ∀ᶠ n in atTop, a n ≤ b n + err M) :
    limsup a atTop ≤ L := by
  have h1 : Tendsto (fun M ↦ L + err M) atTop (𝓝 L) := by
    simpa using tendsto_const_nhds.add herr
  refine ge_of_tendsto h1 ?_
  filter_upwards [eventually_gt_atTop 0] with M hM
  obtain ⟨b, hb, hab⟩ := h M hM
  exact (limsup_le_limsup hab).trans (hb.add_const (err M)).limsup_eq.le

/-- The matching lower bound. -/
theorem eventually_le_of_approx {a : ℕ → ℝ≥0∞} {L β : ℝ≥0∞} {err : ℝ → ℝ≥0∞}
    (herr : Tendsto err atTop (𝓝 0))
    (h : ∀ M > 0, ∃ b : ℕ → ℝ≥0∞, Tendsto b atTop (𝓝 L) ∧ ∀ᶠ n in atTop, b n ≤ a n + err M)
    (hβ : β < L) : ∀ᶠ n in atTop, β ≤ a n := by
  have hβt : β ≠ ∞ := (hβ.trans_le le_top).ne
  have h1 : Tendsto (fun M ↦ β + err M) atTop (𝓝 β) := by
    simpa using tendsto_const_nhds.add herr
  obtain ⟨M, hM, hM0⟩ := ((h1.eventually_lt_const hβ).and (eventually_gt_atTop 0)).exists
  obtain ⟨b, hb, hab⟩ := h M hM0
  filter_upwards [hab, hb.eventually_const_lt hM] with n h2 h3
  have h4 := h3.trans_le h2
  have h5 : err M ≠ ∞ := fun h ↦ by simp [h] at hM
  exact (ENNReal.add_le_add_iff_right h5).mp h4.le

namespace GammaCorner

/-! ## Deterministic bounds -/

private theorem nonneg_of_sign {f f' : ℝ → ℝ} {η : ℝ}
    (hd : ∀ t ∈ Icc (-η) η, HasDerivAt f (f' t) t) (h0 : f 0 = 0)
    (hs : ∀ t ∈ Icc (-η) η, 0 ≤ t * f' t) {t : ℝ} (ht : t ∈ Icc (-η) η) : 0 ≤ f t := by
  have hη : 0 ≤ η := by linarith [ht.1, ht.2]
  rcases le_total 0 t with h | h
  · have hsub : Icc 0 η ⊆ Icc (-η) η := Icc_subset_Icc_left (by linarith)
    have hm : MonotoneOn f (Icc 0 η) := by
      refine monotoneOn_of_deriv_nonneg (convex_Icc _ _)
        (fun x hx ↦ (hd x (hsub hx)).continuousAt.continuousWithinAt)
        (fun x hx ↦ (hd x (hsub (interior_subset hx))).differentiableAt.differentiableWithinAt)
        fun x hx ↦ ?_
      have hx' := hsub (interior_subset hx)
      rw [interior_Icc] at hx
      rw [(hd x hx').deriv]
      exact nonneg_of_mul_nonneg_right (hs x hx') hx.1
    simpa [h0] using hm ⟨le_rfl, hη⟩ ⟨h, ht.2⟩ h
  · have hsub : Icc (-η) 0 ⊆ Icc (-η) η := Icc_subset_Icc_right hη
    have hm : AntitoneOn f (Icc (-η) 0) := by
      refine antitoneOn_of_deriv_nonpos (convex_Icc _ _)
        (fun x hx ↦ (hd x (hsub hx)).continuousAt.continuousWithinAt)
        (fun x hx ↦ (hd x (hsub (interior_subset hx))).differentiableAt.differentiableWithinAt)
        fun x hx ↦ ?_
      have hx' := hsub (interior_subset hx)
      rw [interior_Icc] at hx
      rw [(hd x hx').deriv]
      by_contra! hc
      exact (mul_neg_of_neg_of_pos hx.2 hc).not_ge (hs x hx')
    simpa [h0] using hm ⟨ht.1, h⟩ ⟨by linarith, le_rfl⟩ h

private theorem hasDerivAt_h_sub (c : ℝ) {t : ℝ} (ht : -1 < t) :
    HasDerivAt (fun t ↦ h (1 + t) - c * t ^ 2 / 2) (t * ((1 + t)⁻¹ - c)) t := by
  have h1 : 0 < 1 + t := by linarith
  have h2 := (hasDerivAt_h h1).comp t ((hasDerivAt_id t).const_add 1)
  have h3 := (((hasDerivAt_id t).pow 2).const_mul c).div_const 2
  refine (h2.sub h3).congr_deriv ?_
  simp only [id]
  field_simp
  ring

/-- `h` near one against a square. -/
theorem h_quadratic {η t : ℝ} (hη : η < 1) (ht : |t| ≤ η) :
    t ^ 2 / (2 * (1 + η)) ≤ h (1 + t) ∧ h (1 + t) ≤ t ^ 2 / (2 * (1 - η)) := by
  have ht' : t ∈ Icc (-η) η := abs_le.mp ht
  have hη0 : 0 ≤ η := (abs_nonneg t).trans ht
  have h1 (x : ℝ) (hx : x ∈ Icc (-η) η) : 0 < 1 + x := by linarith [hx.1]
  have h0 : h (1 + 0) = 0 := by simp [h]
  constructor
  · have := nonneg_of_sign (f := fun t ↦ h (1 + t) - (1 + η)⁻¹ * t ^ 2 / 2)
      (fun x hx ↦ hasDerivAt_h_sub _ (by linarith [hx.1])) (by simp only [h0]; ring)
      (fun x hx ↦ ?_) ht'
    · have e : t ^ 2 / (2 * (1 + η)) = (1 + η)⁻¹ * t ^ 2 / 2 := by field_simp
      rw [e]
      linarith
    · have h2 : (1 + η)⁻¹ ≤ (1 + x)⁻¹ := by
        have := h1 x hx
        gcongr
        exact hx.2
      nlinarith [mul_nonneg (mul_self_nonneg x) (sub_nonneg.mpr h2)]
  · have h3 : 0 < 1 - η := by linarith
    have := nonneg_of_sign (f := fun t ↦ -(h (1 + t) - (1 - η)⁻¹ * t ^ 2 / 2))
      (fun x hx ↦ (hasDerivAt_h_sub _ (by linarith [hx.1])).neg) (by simp only [h0]; ring)
      (fun x hx ↦ ?_) ht'
    · have e : t ^ 2 / (2 * (1 - η)) = (1 - η)⁻¹ * t ^ 2 / 2 := by field_simp
      rw [e]
      linarith
    · have h2 : (1 + x)⁻¹ ≤ (1 - η)⁻¹ := by
        gcongr
        linarith [hx.1]
      nlinarith [mul_nonneg (mul_self_nonneg x) (sub_nonneg.mpr h2)]

/-- The logarithm near one. -/
theorem abs_log_le {v η : ℝ} (hη : η ≤ 1 / 2) (hv : |v - 1| ≤ η) : |Real.log v| ≤ 2 * η := by
  obtain ⟨h1, h2⟩ := abs_le.mp hv
  have hv0 : 1 / 2 ≤ v := by linarith
  have h3 := Real.log_le_sub_one_of_pos (show 0 < v by linarith)
  have h4 := Real.one_sub_inv_le_log_of_pos (show 0 < v by linarith)
  have h5 : v⁻¹ ≤ 1 + 2 * η := by
    rw [inv_le_iff_one_le_mul₀ (by linarith)]
    nlinarith
  rw [abs_le]
  constructor <;> linarith

/-- `m` is nearly constant between two shapes with a ratio near one. -/
theorem abs_curv_sub_le_of_mem {a b x η : ℝ} (ha : 0 < a) (hb : 0 < b) (hη : η ≤ 1 / 2)
    (hv : |a / b - 1| ≤ η) (hx : x ∈ uIcc a b) : |curv x - curv a| ≤ 2 * η := by
  have hx0 : 0 < x := (lt_min ha hb).trans_le hx.1
  have h1 := abs_log_le hη hv
  rw [Real.log_div ha.ne' hb.ne'] at h1
  have h2 : |Real.log x - Real.log a| ≤ |Real.log a - Real.log b| := by
    rw [abs_sub_comm (Real.log a)]
    rcases le_total a b with hab | hab
    · rw [uIcc_of_le hab] at hx
      have h3 := Real.log_le_log ha hx.1
      have h4 := Real.log_le_log hx0 hx.2
      rw [abs_of_nonneg (by linarith), abs_of_nonneg (by linarith)]
      linarith
    · rw [uIcc_of_ge hab] at hx
      have h3 := Real.log_le_log hb hx.1
      have h4 := Real.log_le_log hx0 hx.2
      rw [abs_of_nonpos (by linarith), abs_of_nonpos (by linarith)]
      linarith
  exact (abs_curv_sub_le hx0 ha).trans (h2.trans h1)

/-- The centered statistic `α (W - k α)` is nearly linear in `v - 1`. -/
theorem score_linear {a w η : ℝ} (ha : 0 < a) (hw : 0 < w) (hη : η ≤ 1 / 2)
    (hv : |a / shape w - 1| ≤ η) :
    |a * (w - scoreGap a) - curv a * (a / shape w - 1)| ≤ 2 * η * |a / shape w - 1| := by
  have hs := shape_pos hw
  have hc (x : ℝ) (hx : x ∈ uIcc a (shape w)) := abs_le.mp (abs_curv_sub_le_of_mem ha hs hη hv hx)
  have e1 : a * ((shape w)⁻¹ - a⁻¹) = a / shape w - 1 := by field_simp
  have hk := scoreGap_shape hw
  rcases le_total a (shape w) with hab | hab
  · rw [uIcc_of_le hab] at hc
    obtain ⟨h1, h2⟩ := scoreGap_sub_bounds (c := curv a - 2 * η) (C := curv a + 2 * η) ha hab
      (fun x hx ↦ by linarith [(hc x hx).1]) fun x hx ↦ by linarith [(hc x hx).2]
    rw [hk] at h1 h2
    have h3 := mul_le_mul_of_nonneg_left h1 ha.le
    have h4 := mul_le_mul_of_nonneg_left h2 ha.le
    have h5 : a / shape w - 1 ≤ 0 := by rw [sub_nonpos, div_le_one hs]; exact hab
    have e2 (C : ℝ) : a * (C * (a⁻¹ - (shape w)⁻¹)) = -(C * (a / shape w - 1)) := by
      rw [← e1]
      ring
    rw [e2] at h3 h4
    rw [abs_of_nonpos h5, abs_le]
    constructor <;> nlinarith
  · rw [uIcc_of_ge hab] at hc
    obtain ⟨h1, h2⟩ := scoreGap_sub_bounds (c := curv a - 2 * η) (C := curv a + 2 * η) hs hab
      (fun x hx ↦ by linarith [(hc x hx).1]) fun x hx ↦ by linarith [(hc x hx).2]
    rw [hk] at h1 h2
    have h3 := mul_le_mul_of_nonneg_left h1 ha.le
    have h4 := mul_le_mul_of_nonneg_left h2 ha.le
    have h5 : 0 ≤ a / shape w - 1 := by rw [sub_nonneg, one_le_div hs]; exact hab
    have e2 (C : ℝ) : a * (C * ((shape w)⁻¹ - a⁻¹)) = C * (a / shape w - 1) := by
      rw [← e1]
      ring
    rw [e2] at h3 h4
    rw [abs_of_nonneg h5, abs_le]
    constructor <;> nlinarith

/-- The loss of the shape likelihood at `α`, for a fitted shape near `α`. -/
theorem prof_gap_local {a w η : ℝ} (ha : 0 < a) (hw : 0 < w) (hη : η ≤ 1 / 2)
    (hv : |a / shape w - 1| ≤ η) :
    (curv a - 2 * η) * h (a / shape w) ≤ prof w (shape w) - prof w a ∧
      prof w (shape w) - prof w a ≤ (curv a + 2 * η) * h (a / shape w) := by
  have hs := shape_pos hw
  have hc (x : ℝ) (hx : x ∈ uIcc a (shape w)) := abs_le.mp (abs_curv_sub_le_of_mem ha hs hη hv hx)
  exact ⟨le_prof_gap hw ha fun x hx ↦ by linarith [(hc x hx).1],
    prof_gap_le hw ha fun x hx ↦ by linarith [(hc x hx).2]⟩

/-! ## Uniform bounds in probability -/

variable {n : ℕ}

/-- `√n |v - 1|` is bounded in probability, uniformly over all truths. -/
theorem measure_far_shape (p : Truth) (hn : 2 ≤ n) {M : ℝ} (hM : 0 < M) :
    sampleLaw n p {x | M / √n ≤ |p.1.1 / shape (logRatio x) - 1|} ≤ ENNReal.ofReal (8 / M ^ 2) := by
  have hn' : (2 : ℝ) ≤ n := by exact_mod_cast hn
  have hs : 0 < √(n : ℝ) := Real.sqrt_pos.mpr (by linarith)
  refine (measure_inv_shape_le p hn (div_pos hM hs)).trans (ENNReal.ofReal_le_ofReal ?_)
  rw [div_pow, Real.sq_sqrt (by linarith)]
  have e : 4 * (1 / (n : ℝ) + 1 / (n : ℝ) ^ 2) / (M ^ 2 / n) = 4 * (1 + 1 / n) / M ^ 2 := by
    field_simp
  rw [e]
  gcongr
  have : 1 / (n : ℝ) ≤ 1 := by
    rw [div_le_one (by linarith)]
    linarith
  linarith

/-- `n α h r` is bounded in probability, uniformly over all truths. -/
theorem measure_far_mean (p : Truth) (hn : 0 < n) (M : ℝ) :
    sampleLaw n p {x | M < n * (p.1.1 * h (ratio p x))} ≤ ENNReal.ofReal (Real.exp (-M)) := by
  have hl : 0 < n * p.1.1 := mul_pos (by exact_mod_cast hn) p.shape_pos
  have h1 := gamma_tail hl (2 * M)
  have hm : MeasurableSet {r | 2 * M < 2 * (n * p.1.1) * h r} :=
    measurableSet_lt measurable_const (by fun_prop)
  rw [← map_ratio p hn, Measure.map_apply (by fun_prop) hm,
    show -(2 * M) / 2 = -M by ring] at h1
  refine le_trans (measure_mono fun x (hx : M < _) ↦ ?_) h1
  change 2 * M < 2 * (n * p.1.1) * h (ratio p x)
  linarith

end GammaCorner

end Asymptotics.Uniform

end
