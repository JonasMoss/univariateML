module

public import Asymptotics.Uniform.GammaFiniteSharp
import Mathlib.Analysis.SpecialFunctions.Trigonometric.Series
import Mathlib.Analysis.SpecialFunctions.Trigonometric.DerivHyp
import Mathlib.Analysis.Complex.ExponentialBounds
import Mathlib.Tactic

set_option linter.style.header false

/-! # Two gamma observations

For two observations the volume in Lemma 1 of the chapter is explicit. With `log (x₁ / x₂) = 2 t`
we have `W = log (cosh t)`, so the volume of `{W ≤ w}` is proportional to `t` at `w = log (cosh t)`.

* `logRatioGrowth_two`: Lemma 1 for `n = 2`, without any hypothesis.
* `mean_tail_two`, `isLeast_cutoff_mean_two`: the resulting tail bound and exact cutoff for
  the mean.

The proof needs `k (1 / p) ≤ log (cosh t)` for `p = t tanh t`.

This is Step 9 of `dev/research/uniform-wilks/gamma-finite.md`.

## Deviations

* For large `t` the chapter uses `ψ (1 + a) ≥ -γ` and a numerical bound for Euler's constant. Here
  `k (1 / p) ≤ p - 3 / 4` for `p ≥ 3` and `k (1 / p) ≤ p / 2 + p² / 12` suffice, both
  consequences of bounds for `m`.
* The chapter shows that `log (cosh t) - p / 2 - p² / 12` rises and then falls. Here it rises up to
  `t = 2.2`, and for larger `t` the bound `log (cosh t) ≥ t - log 2` is enough.
-/

public section

open Filter Set MeasureTheory Topology UnivariateML.Gamma

namespace Asymptotics.Uniform.GammaCorner

/-! ## Two bounds for `k` -/

theorem scoreGap_le_quad {a : ℝ} (ha : 0 < a) : scoreGap a ≤ a⁻¹ / 2 + a⁻¹ ^ 2 / 12 := by
  have hd (x : ℝ) (hx : 0 < x) : HasDerivAt (fun x ↦ scoreGap x - (x⁻¹ / 2 + x⁻¹ ^ 2 / 12))
      ((1 / 2 + 1 / 6 * x⁻¹ - curv x) / x ^ 2) x := by
    have h1 := hasDerivAt_inv hx.ne'
    refine ((hasDerivAt_scoreGap hx).sub ((h1.div_const 2).add
      ((h1.pow 2).div_const 12))).congr_deriv ?_
    have e : x⁻¹ * x = 1 := inv_mul_cancel₀ hx.ne'
    push_cast
    rw [← inv_pow]
    have e2 : (1 / 2 + 1 / 6 * x⁻¹ - curv x) / x ^ 2 =
        (1 / 2 + 1 / 6 * x⁻¹ - curv x) * x⁻¹ ^ 2 := by rw [inv_pow]; rfl
    have e3 : -curv x / x ^ 2 = -curv x * x⁻¹ ^ 2 := by rw [inv_pow]; rfl
    rw [e2, e3]
    ring
  have hm : MonotoneOn (fun x ↦ scoreGap x - (x⁻¹ / 2 + x⁻¹ ^ 2 / 12)) (Ioi 0) := by
    refine monotoneOn_of_deriv_nonneg (convex_Ioi _)
      (fun x hx ↦ (hd x hx).continuousAt.continuousWithinAt)
      (fun x hx ↦ (hd x (interior_subset hx)).differentiableAt.differentiableWithinAt)
      fun x hx ↦ ?_
    have hx0 : 0 < x := interior_subset hx
    rw [(hd x hx0).deriv]
    exact div_nonneg (sub_nonneg.mpr (curv_le hx0)) (sq_nonneg x)
  have hlim : Tendsto (fun x : ℝ ↦ scoreGap x - (x⁻¹ / 2 + x⁻¹ ^ 2 / 12)) atTop (𝓝 0) := by
    have h1 := tendsto_inv_atTop_zero (𝕜 := ℝ)
    simpa using scoreGap_tendsto_atTop.sub ((h1.div_const 2).add ((h1.pow 2).div_const 12))
  have := ge_of_tendsto hlim (by
    filter_upwards [eventually_ge_atTop a] with x hx using hm ha (ha.trans_le hx) hx)
  linarith

theorem scoreGap_le_linear {a : ℝ} (ha : 0 < a) (ha3 : a ≤ 1 / 3) :
    scoreGap a ≤ a⁻¹ - 3 / 4 := by
  have h1 := scoreGap_le_quad (show (0 : ℝ) < 1 / 3 by norm_num)
  have h2 := (scoreGap_sub_bounds (c := 1 / 2) (C := 1) ha ha3
    (fun x hx ↦ (half_lt_curv (ha.trans_le hx.1)).le)
    fun x hx ↦ (curv_lt_one (ha.trans_le hx.1)).le).2
  norm_num at h1 h2 ⊢
  linarith

/-! ## The elementary inequality -/

/-- The coefficients of the power series. -/
private noncomputable def coef (i : ℕ) : ℝ :=
  6 * 4 ^ i - (2 * i + 1) * 4 ^ i / 2 + 6 - 6 * (2 * i + 1) - (2 * i + 1) * (2 * i) -
    if i = 0 then 11 / 2 else 0

private noncomputable def bigP (x : ℝ) : ℝ :=
  3 * Real.sinh (2 * x) - x / 2 * Real.cosh (2 * x) + 6 * Real.sinh x - 6 * x * Real.cosh x -
    x ^ 2 * Real.sinh x - 11 / 2 * x

private theorem hasSum_bigP (x : ℝ) :
    HasSum (fun i : ℕ ↦ coef i * x ^ (2 * i + 1) / (2 * i + 1).factorial) (bigP x) := by
  have hf (i : ℕ) : ((2 * i + 1).factorial : ℝ) = (2 * i + 1) * (2 * i).factorial := by
    rw [Nat.factorial_succ]
    push_cast
    ring
  have hshift : HasSum (fun i : ℕ ↦ (2 * i + 1) * (2 * i) * x ^ (2 * i + 1) /
      ((2 * i + 1).factorial : ℝ)) (x ^ 2 * Real.sinh x) := by
    rw [← hasSum_nat_add_iff' 1]
    simp only [Finset.range_one, Finset.sum_singleton, Nat.cast_zero, mul_zero, zero_mul, zero_div,
      sub_zero]
    refine ((Real.hasSum_sinh x).mul_left (x ^ 2)).congr_fun fun i ↦ ?_
    have h1 : ((2 * (i + 1) + 1).factorial : ℝ) =
        (2 * i + 3) * (2 * i + 2) * (2 * i + 1).factorial := by
      rw [show 2 * (i + 1) + 1 = (2 * i + 1) + 1 + 1 by ring, Nat.factorial_succ,
        Nat.factorial_succ]
      push_cast
      ring
    rw [h1]
    have : ((2 * i + 1).factorial : ℝ) ≠ 0 := by positivity
    push_cast
    field_simp
    ring
  have hlin : HasSum (fun i : ℕ ↦ if i = 0 then 11 / 2 * x else 0) (11 / 2 * x) := by
    simpa using hasSum_ite_eq 0 (11 / 2 * x)
  have h := (((((Real.hasSum_sinh (2 * x)).mul_left 3).sub
    ((Real.hasSum_cosh (2 * x)).mul_left (x / 2))).add
    ((Real.hasSum_sinh x).mul_left 6)).sub ((Real.hasSum_cosh x).mul_left (6 * x))).sub hshift
    |>.sub hlin
  refine h.congr_fun fun i ↦ ?_
  have h2 : ((2 * i).factorial : ℝ) ≠ 0 := by positivity
  have h3 : (2 * (i : ℝ) + 1) ≠ 0 := by positivity
  rw [coef, hf]
  have e1 : (2 * x) ^ (2 * i + 1) = 2 * 4 ^ i * x ^ (2 * i + 1) := by
    rw [mul_pow, pow_succ 2, pow_mul, show (2 : ℝ) ^ 2 = 4 by norm_num]
    ring
  have e2 : (2 * x) ^ (2 * i) = 4 ^ i * x ^ (2 * i) := by
    rw [mul_pow, pow_mul 2]
    norm_num
  rw [e1, e2]
  by_cases hi : i = 0
  · subst hi
    simp
    ring
  · simp only [hi, ite_false]
    field_simp
    ring

private theorem coef_nonneg {i : ℕ} (hi : i ≤ 5) : 0 ≤ coef i := by
  interval_cases i <;> norm_num [coef]

private theorem coef_nonpos {i : ℕ} (hi : 6 ≤ i) : coef i ≤ 0 := by
  have h1 : (6 : ℝ) ≤ i := by exact_mod_cast hi
  have h2 : (0 : ℝ) < 4 ^ i := by positivity
  rw [coef, ite_eq_right (by omega)]
  nlinarith

private theorem bigP_end : 0 ≤ bigP (22 / 5) := by
  have h1 : 54 ≤ Real.exp (22 / 5) := by
    have h2 := Real.exp_one_gt_d9
    have h3 : Real.exp 1 ^ 4 ≤ Real.exp (22 / 5) := by
      rw [← Real.exp_nat_mul]
      exact Real.exp_le_exp.mpr (by norm_num)
    refine le_trans ?_ h3
    have : (2.7182818283 : ℝ) ^ 4 ≤ Real.exp 1 ^ 4 := by gcongr
    refine le_trans ?_ this
    norm_num
  rw [bigP, Real.sinh_eq, Real.cosh_eq, Real.sinh_eq, Real.cosh_eq]
  have e1 : Real.exp (2 * (22 / 5)) = Real.exp (22 / 5) ^ 2 := by
    rw [← Real.exp_nat_mul]
    norm_num
  have h2 : Real.exp (-(22 / 5)) ≤ 1 := Real.exp_le_one_iff.mpr (by norm_num)
  have h3 : Real.exp (-(2 * (22 / 5))) ≤ 1 := Real.exp_le_one_iff.mpr (by norm_num)
  rw [e1]
  nlinarith

private theorem bigP_nonneg {x : ℝ} (hx : 0 ≤ x) (hx1 : x ≤ 22 / 5) : 0 ≤ bigP x := by
  set r := x / (22 / 5) with hr
  have hr0 : 0 ≤ r := by positivity
  have hr1 : r ≤ 1 := by rw [hr, div_le_one (by norm_num)]; exact hx1
  have hxr : x = 22 / 5 * r := by rw [hr]; field_simp
  refine (mul_nonneg (pow_nonneg hr0 11) bigP_end).trans
    (hasSum_le (fun i ↦ ?_) ((hasSum_bigP (22 / 5)).mul_left (r ^ 11)) (hasSum_bigP x))
  have h0 : (0 : ℝ) ≤ (22 / 5) ^ (2 * i + 1) / (2 * i + 1).factorial := by positivity
  have e : coef i * x ^ (2 * i + 1) / (2 * i + 1).factorial =
      coef i * r ^ (2 * i + 1) * ((22 / 5) ^ (2 * i + 1) / (2 * i + 1).factorial) := by
    rw [hxr, mul_pow]
    ring
  rw [e, show r ^ 11 * (coef i * (22 / 5) ^ (2 * i + 1) / (2 * i + 1).factorial) =
    coef i * r ^ 11 * ((22 / 5) ^ (2 * i + 1) / (2 * i + 1).factorial) by ring]
  refine mul_le_mul_of_nonneg_right ?_ h0
  rcases Nat.lt_or_ge i 6 with hi | hi
  · exact mul_le_mul_of_nonneg_left (pow_le_pow_of_le_one hr0 hr1 (by omega))
      (coef_nonneg (by omega))
  · exact mul_le_mul_of_nonpos_left (pow_le_pow_of_le_one hr0 hr1 (by omega)) (coef_nonpos hi)

private theorem log_cosh_ge (t : ℝ) : t - Real.log 2 ≤ Real.log (Real.cosh t) := by
  have h1 : Real.exp t / 2 ≤ Real.cosh t := by
    rw [Real.cosh_eq]
    linarith [Real.exp_pos (-t)]
  have h2 := Real.log_le_log (by positivity) h1
  rwa [Real.log_div (Real.exp_pos t).ne' two_ne_zero, Real.log_exp] at h2

private theorem hasDerivAt_log_cosh (t : ℝ) :
    HasDerivAt (fun t ↦ Real.log (Real.cosh t)) (Real.sinh t / Real.cosh t) t :=
  (Real.hasDerivAt_cosh t).log (Real.cosh_pos t).ne'

/-- The product `t tanh t`. -/
private noncomputable def pt (t : ℝ) : ℝ := t * (Real.sinh t / Real.cosh t)

private theorem pt_pos {t : ℝ} (ht : 0 < t) : 0 < pt t :=
  mul_pos ht (div_pos (Real.sinh_pos_iff.mpr ht) (Real.cosh_pos t))

private theorem pt_le {t : ℝ} (ht : 0 ≤ t) : pt t ≤ t := by
  have h1 : Real.sinh t / Real.cosh t ≤ 1 :=
    (div_le_one (Real.cosh_pos t)).mpr (Real.sinh_lt_cosh t).le
  exact (mul_le_mul_of_nonneg_left h1 ht).trans_eq (mul_one t)

private theorem quad_le_log_cosh_small {t : ℝ} (ht : 0 ≤ t) (ht1 : t ≤ 11 / 5) :
    pt t / 2 + pt t ^ 2 / 12 ≤ Real.log (Real.cosh t) := by
  have hc (u : ℝ) := Real.cosh_pos u
  have hd (u : ℝ) : HasDerivAt (fun u ↦ Real.log (Real.cosh u) - (pt u / 2 + pt u ^ 2 / 12))
      (bigP (2 * u) / (48 * Real.cosh u ^ 4)) u := by
    have h1 : HasDerivAt pt (1 * (Real.sinh u / Real.cosh u) + u * ((Real.cosh u * Real.cosh u -
        Real.sinh u * Real.sinh u) / Real.cosh u ^ 2)) u :=
      (hasDerivAt_id u).mul ((Real.hasDerivAt_sinh u).div (Real.hasDerivAt_cosh u) (hc u).ne')
    refine ((hasDerivAt_log_cosh u).sub ((h1.div_const 2).add
      ((h1.pow 2).div_const 12))).congr_deriv ?_
    have hcs := Real.cosh_sq u
    have e1 : Real.cosh u * Real.cosh u - Real.sinh u * Real.sinh u = 1 := by
      linear_combination hcs
    rw [e1, bigP, pt, Real.sinh_two_mul (2 * u), Real.cosh_two_mul (2 * u), Real.sinh_two_mul u,
      Real.cosh_two_mul u]
    have hC := (hc u).ne'
    generalize Real.sinh u = S at hcs ⊢
    generalize Real.cosh u = C at hcs hC ⊢
    have e2 : 3 * (2 * (2 * S * C) * (C ^ 2 + S ^ 2)) - 2 * u / 2 * ((C ^ 2 + S ^ 2) ^ 2 +
        (2 * S * C) ^ 2) + 6 * (2 * S * C) - 6 * (2 * u) * (C ^ 2 + S ^ 2) -
        (2 * u) ^ 2 * (2 * S * C) - 11 / 2 * (2 * u) =
        8 * C * (6 * S * C ^ 2 - (S * C + u) * (3 * C + u * S)) := by
      linear_combination -(12 * S * C - u * (S ^ 2 - C ^ 2 + 11)) * hcs
    rw [e2]
    simp only [show (2 - 1 : ℕ) = 1 from rfl, pow_one]
    field_simp
    ring
  have hm : MonotoneOn (fun u ↦ Real.log (Real.cosh u) - (pt u / 2 + pt u ^ 2 / 12))
      (Icc 0 (11 / 5)) := by
    refine monotoneOn_of_deriv_nonneg (convex_Icc _ _)
      (fun x _ ↦ (hd x).continuousAt.continuousWithinAt)
      (fun x _ ↦ (hd x).differentiableAt.differentiableWithinAt) fun x hx ↦ ?_
    have hx' := interior_subset hx
    rw [(hd x).deriv]
    exact div_nonneg (bigP_nonneg (by linarith [hx'.1]) (by linarith [hx'.2])) (by positivity)
  have h := hm ⟨le_rfl, by norm_num⟩ ⟨ht, ht1⟩ ht
  simp [pt] at h
  simp only [pt]
  linarith

/-- **The inequality of Step 9.** -/
private theorem scoreGap_le_log_cosh {t : ℝ} (ht : 0 < t) :
    scoreGap (pt t)⁻¹ ≤ Real.log (Real.cosh t) := by
  have hp := pt_pos ht
  have hpt := pt_le ht.le
  have h1 := scoreGap_le_quad (inv_pos.mpr hp)
  rw [inv_inv] at h1
  rcases le_total t (11 / 5) with h2 | h2
  · exact h1.trans (quad_le_log_cosh_small ht.le h2)
  have h3 := log_cosh_ge t
  have h4 := Real.log_two_lt_d9
  rcases le_total (pt t) 3 with h5 | h5
  · rcases le_total t 3 with h6 | h6
    · nlinarith
    · nlinarith
  · have h6 := scoreGap_le_linear (inv_pos.mpr hp)
      (by rw [one_div]; exact inv_anti₀ (by norm_num) h5)
    rw [inv_inv] at h6
    linarith

/-! ## Lemma 1 for two observations -/

private theorem log_cosh_pos {t : ℝ} (ht : 0 < t) : 0 < Real.log (Real.cosh t) :=
  Real.log_pos (Real.one_lt_cosh.mpr ht.ne')

private theorem exists_log_cosh_eq {w : ℝ} (hw : 0 < w) : ∃ t > 0, Real.log (Real.cosh t) = w := by
  have hc : Continuous fun t ↦ Real.log (Real.cosh t) :=
    continuous_iff_continuousAt.mpr fun t ↦ (hasDerivAt_log_cosh t).continuousAt
  have h1 := log_cosh_ge (w + Real.log 2)
  have h2 := Real.log_pos one_lt_two
  obtain ⟨t, ht, he⟩ := intermediate_value_Icc (show 0 ≤ w + Real.log 2 by linarith)
    hc.continuousOn (show w ∈ Icc _ _ from ⟨by simpa using hw.le, by simpa using h1⟩)
  refine ⟨t, lt_of_le_of_ne ht.1 fun h ↦ ?_, he⟩
  rw [← h] at he
  simp at he
  exact hw.ne he

private theorem shape_log_cosh {t : ℝ} (ht : 0 < t) :
    shape (Real.log (Real.cosh t)) * (Real.sinh t / Real.cosh t) ≤ t⁻¹ := by
  have hw := log_cosh_pos ht
  have h1 : shape (Real.log (Real.cosh t)) ≤ (pt t)⁻¹ := by
    by_contra! h
    have h2 := scoreGap_strictAnti (inv_pos.mpr (pt_pos ht)) (shape_pos hw) h
    rw [scoreGap_shape hw] at h2
    exact (h2.trans_le (scoreGap_le_log_cosh ht)).false
  have h3 : 0 < Real.sinh t / Real.cosh t := div_pos (Real.sinh_pos_iff.mpr ht) (Real.cosh_pos t)
  refine (mul_le_mul_of_nonneg_right h1 h3.le).trans_eq ?_
  have h4 := h3.ne'
  rw [pt, mul_inv, mul_assoc, inv_mul_cancel₀ h4, mul_one]

private theorem sliceRatio_two (y : Fin (2 - 1) → ℝ) :
    sliceRatio 2 y = Real.log (Real.cosh (y 0 / 2)) := by
  have h1 : sliceRatio 2 y = Real.log ((1 + Real.exp (y 0)) / 2) - y 0 / 2 := by
    change logRatio (slice (m := 1) y) = _
    simp [logRatio, slice, Fin.sum_univ_succ]
  have h2 : (1 + Real.exp (y 0)) / 2 = Real.cosh (y 0 / 2) * Real.exp (y 0 / 2) := by
    rw [Real.cosh_eq, div_mul_eq_mul_div, add_mul, ← Real.exp_add, ← Real.exp_add]
    simp [add_comm]
  rw [h1, h2, Real.log_mul (Real.cosh_pos _).ne' (Real.exp_pos _).ne', Real.log_exp]
  ring

/-- **The volume for two observations** is `4 t` at `w = log (cosh t)`. -/
theorem refVolume_two {t : ℝ} (ht : 0 < t) : refVolume 2 (Real.log (Real.cosh t)) = 4 * t := by
  have h1 : {y : Fin (2 - 1) → ℝ | sliceRatio 2 y ≤ Real.log (Real.cosh t)} =
      (MeasurableEquiv.funUnique (Fin 1) ℝ) ⁻¹' Icc (-(2 * t)) (2 * t) := by
    ext y
    change sliceRatio 2 y ≤ _ ↔ y 0 ∈ Icc (-(2 * t)) (2 * t)
    rw [sliceRatio_two, Real.log_le_log_iff (Real.cosh_pos _) (Real.cosh_pos _), Real.cosh_le_cosh,
      abs_of_pos ht, abs_le, mem_Icc]
    constructor <;> rintro ⟨h1, h2⟩ <;> constructor <;> linarith
  have h2 := (volume_preserving_funUnique (Fin 1) ℝ).measure_preimage
    (measurableSet_Icc (a := -(2 * t)) (b := 2 * t)).nullMeasurableSet
  rw [Real.volume_Icc] at h2
  rw [refVolume, h1, measureReal_def]
  refine (congrArg ENNReal.toReal h2).trans ?_
  rw [ENNReal.toReal_ofReal (by linarith)]
  ring

/-- **Lemma 1 of the chapter for two observations.** -/
theorem logRatioGrowth_two : LogRatioGrowth 2 := by
  have hd (t : ℝ) (ht : 0 < t) :
      HasDerivAt (fun t ↦ Real.log t - cost (Real.log (Real.cosh t)))
        (t⁻¹ - shape (Real.log (Real.cosh t)) * (Real.sinh t / Real.cosh t)) t :=
    (Real.hasDerivAt_log ht.ne').sub
      (HasDerivAt.comp (h₂ := cost) t (hasDerivAt_cost (log_cosh_pos ht)) (hasDerivAt_log_cosh t))
  have hm : MonotoneOn (fun t ↦ Real.log t - cost (Real.log (Real.cosh t))) (Ioi 0) := by
    refine monotoneOn_of_deriv_nonneg (convex_Ioi _)
      (fun x hx ↦ (hd x hx).continuousAt.continuousWithinAt)
      (fun x hx ↦ (hd x (interior_subset hx)).differentiableAt.differentiableWithinAt)
      fun x hx ↦ ?_
    have hx0 : 0 < x := interior_subset hx
    rw [(hd x hx0).deriv]
    exact sub_nonneg.mpr (shape_log_cosh hx0)
  intro w hw v hv hwv
  obtain ⟨t, ht, rfl⟩ := exists_log_cosh_eq hw
  obtain ⟨u, hu, rfl⟩ := exists_log_cosh_eq hv
  have htu : t ≤ u := by
    rwa [Real.log_le_log_iff (Real.cosh_pos _) (Real.cosh_pos _), Real.cosh_le_cosh,
      abs_of_pos ht, abs_of_pos hu] at hwv
  have h1 := Real.exp_le_exp.mpr (hm ht hu htu)
  simp only [sub_eq_add_neg, Real.exp_add, Real.exp_log ht, Real.exp_log hu] at h1
  simp only [refVolume_two ht, refVolume_two hu]
  have e : ((2 : ℕ) : ℝ) - 1 = 1 := by norm_num
  rw [e, one_mul, one_mul]
  linarith

/-- **The mean of two observations.** For every truth and every `c ≥ 0`, `P (D > c) ≤ exp (-c / 4)`.
-/
theorem mean_tail_two (p : Truth) {c : ℝ} (hc : 0 ≤ c) :
    sampleLaw 2 p {x | ENNReal.ofReal c < stat (fun q ↦ q.1 * q.2) 2 p x} ≤
      ENNReal.ofReal (Real.exp (-c / 4)) := by
  refine (mean_tail_of_growth logRatioGrowth_two le_rfl p hc).trans_eq ?_
  congr 2
  norm_num

/-- **The exact cutoff for the mean of two observations** is `4 log 20 = 11.98`. -/
theorem isLeast_cutoff_mean_two :
    IsLeast (validCutoffs (fun q ↦ q.1 * q.2) 2) (ENNReal.ofReal (4 * Real.log 20)) := by
  have h := isLeast_cutoff_mean_of_growth logRatioGrowth_two le_rfl
  have e : finiteCutoff 2 = 4 * Real.log 20 := by
    rw [finiteCutoff]
    norm_num
    ring
  rwa [e] at h

end Asymptotics.Uniform.GammaCorner

end
