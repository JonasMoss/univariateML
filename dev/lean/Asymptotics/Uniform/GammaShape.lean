module

public import Asymptotics.Uniform.GammaCorner
public import UnivariateML.Family.Gamma
public import UnivariateML.Generic.MC2TrigammaIntegral
import Mathlib.Analysis.Calculus.SmoothSeries
import Mathlib.Tactic

set_option linter.style.header false

/-! # The shape part of the gamma likelihood

Let `k a = log a - digamma a`, the function `scoreGap` of the gamma family file, and let `w` be the
statistic `W = log (mean x) - mean (log x)`. Per observation the log likelihood splits into
`prof w a - a h (mean x / μ)` and a term without parameters, where `a` is the shape, `μ` the mean
and `prof w a = a log a - a - log Γ(a) - a w`.

* `hasDerivAt_digamma`: the derivative of digamma is the trigamma series.
* `curv a = a² ψ'(a) - a`, the function `m` of the chapter. `half_lt_curv`, `curv_lt_one`,
  `tendsto_curv_zero` and `tendsto_curv_atTop` give its range `(1/2, 1)` and its limits.
* `abs_curv_sub_le`: `curv` changes by at most `|log a - log b|`.
* `scoreGap_pos`, `scoreGap_lt_inv`: `0 < k a < 1 / a`.
* `shape w` is the solution of `k a = w` for `w > 0`. `isMaxOn_prof` and `eq_shape_of_isMaxOn`
  show that it is the only maximizer of the strictly concave `prof w`.
* `prof_gap_le`, `le_prof_gap`: the loss `prof w (shape w) - prof w a` lies between
  `c h (a / shape w)` and `C h (a / shape w)` if `c ≤ curv ≤ C` between `a` and `shape w`.

These are the deterministic parts of Steps 1 and 2 of `dev/research/uniform-wilks/gamma.md`.

## Deviations

The bound on the change of `curv` and the two-sided comparison with `h` are not in the chapter.
They replace its second-order expansions.
-/

public section

open Set Filter Topology UnivariateML.Gamma UnivariateML.MC2TrigammaIntegral

namespace Asymptotics.Uniform.GammaCorner

/-! ## Digamma and its derivatives as series -/

private theorem tendsto_inv_shift (t : ℝ) : Tendsto (fun N : ℕ ↦ (t + N)⁻¹) atTop (𝓝 0) :=
  tendsto_inv_atTop_zero.comp
    (tendsto_atTop_add_const_left atTop t tendsto_natCast_atTop_atTop)

/-- Telescoping upper bound for a series. -/
private theorem tsum_le_of_step {f : ℕ → ℝ} {g : ℝ → ℝ} {t : ℝ} (hf : Summable f)
    (hs : ∀ j : ℕ, f j ≤ g (t + j) - g (t + j + 1))
    (hg : Tendsto (fun N : ℕ ↦ g (t + N)) atTop (𝓝 0)) : ∑' j, f j ≤ g t := by
  have h1 (N : ℕ) : ∑ j ∈ Finset.range N, f j ≤ g t - g (t + N) := by
    induction N with
    | zero => simp
    | succ N ih =>
      rw [Finset.sum_range_succ]
      push_cast
      rw [← add_assoc]
      linarith [hs N]
  have h2 : Tendsto (fun N : ℕ ↦ g t - g (t + N)) atTop (𝓝 (g t)) := by
    simpa using hg.const_sub (g t)
  exact le_of_tendsto_of_tendsto' hf.hasSum.tendsto_sum_nat h2 h1

private theorem le_tsum_of_step {f : ℕ → ℝ} {g : ℝ → ℝ} {t : ℝ} (hf : Summable f)
    (hs : ∀ j : ℕ, g (t + j) - g (t + j + 1) ≤ f j)
    (hg : Tendsto (fun N : ℕ ↦ g (t + N)) atTop (𝓝 0)) : g t ≤ ∑' j, f j := by
  have := tsum_le_of_step (f := fun j ↦ -f j) (g := fun s ↦ -g s) (t := t) hf.neg
    (fun j ↦ by linarith [hs j]) (by simpa using hg.neg)
  rw [tsum_neg] at this
  linarith

private theorem shift_pos {t : ℝ} (ht : 0 < t) (j : ℕ) : 0 < t + (j : ℝ) := by positivity

private theorem hasSum_digamma {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    HasSum (fun j : ℕ ↦ 1 / (a + j) - 1 / (b + j)) (digamma b - digamma a) := by
  have hsum : Summable fun j : ℕ ↦ 1 / (a + j) - 1 / (b + j) := by
    have hc : 0 < min a b := lt_min ha hb
    refine Summable.of_norm_bounded ((summable_shifted_inv_pow hc (k := 2) (by decide)).mul_left
      |b - a|) fun j ↦ ?_
    have h1 := shift_pos ha j
    have h2 := shift_pos hb j
    have h3 := shift_pos hc j
    have e : 1 / (a + j) - 1 / (b + j) = (b - a) * (1 / ((a + j) * (b + j))) := by
      field_simp
      ring
    rw [e, norm_mul, Real.norm_eq_abs, Real.norm_of_nonneg (by positivity)]
    gcongr
    rw [sq]
    gcongr
    · exact min_le_left _ _
    · exact min_le_right _ _
  have hpart (N : ℕ) : ∑ j ∈ Finset.range N, (1 / (a + j) - 1 / (b + j)) =
      (digamma (a + N) - digamma a) - (digamma (b + N) - digamma b) := by
    induction N with
    | zero => simp
    | succ N ih =>
      rw [Finset.sum_range_succ, ih]
      push_cast
      rw [← add_assoc, ← add_assoc, digamma_add_one (shift_pos ha N),
        digamma_add_one (shift_pos hb N)]
      ring
  have hlim : Tendsto (fun N : ℕ ↦ digamma (a + N) - digamma (b + N)) atTop (𝓝 0) := by
    have hs (c : ℝ) : Tendsto (fun N : ℕ ↦ scoreGap (c + N)) atTop (𝓝 0) :=
      scoreGap_tendsto_atTop.comp
        (tendsto_atTop_add_const_left atTop c tendsto_natCast_atTop_atTop)
    have hr : Tendsto (fun N : ℕ ↦ Real.log (1 + (a - b) * (b + N)⁻¹)) atTop (𝓝 0) := by
      have h1 : Tendsto (fun N : ℕ ↦ 1 + (a - b) * (b + N)⁻¹) atTop (𝓝 1) := by
        simpa using ((tendsto_inv_shift b).const_mul (a - b)).const_add 1
      simpa [Function.comp_def] using (Real.continuousAt_log one_ne_zero).tendsto.comp h1
    have h := ((hs b).sub (hs a)).add hr
    simp only [sub_zero, add_zero] at h
    refine h.congr fun N ↦ ?_
    have h1 := shift_pos ha N
    have h2 := shift_pos hb N
    have e : 1 + (a - b) * (b + N)⁻¹ = (a + N) / (b + N) := by field_simp; ring
    rw [e, Real.log_div h1.ne' h2.ne', scoreGap, scoreGap]
    ring
  have h := hsum.hasSum
  have hval := h.tendsto_sum_nat.congr hpart
  have hl2 : Tendsto (fun N : ℕ ↦ (digamma (a + N) - digamma a) - (digamma (b + N) - digamma b))
      atTop (𝓝 (digamma b - digamma a)) := by
    have := hlim.add_const (digamma b - digamma a)
    rw [zero_add] at this
    exact this.congr fun N ↦ by ring
  rwa [tendsto_nhds_unique hval hl2] at h

private theorem hasDerivAt_tsum_Ioi {g g' : ℕ → ℝ → ℝ} {t : ℝ} (ht : 0 < t) {C : ℝ} {p : ℕ}
    (hp : 1 < p) (hg : ∀ j, ∀ s > 0, HasDerivAt (g j) (g' j s) s)
    (hb : ∀ j, ∀ s > 0, |g' j s| ≤ C * (1 / (s + j) ^ p)) (hs : ∀ s > 0, Summable fun j ↦ g j s) :
    HasDerivAt (fun s ↦ ∑' j, g j s) (∑' j, g' j t) t := by
  have hh : 0 < t / 2 := by positivity
  have hC : 0 ≤ C := by
    have h1 := (abs_nonneg _).trans (hb 0 1 one_pos)
    simpa using h1
  refine hasDerivAt_tsum_of_isPreconnected (t := Ioi (t / 2)) (y₀ := t)
    ((summable_shifted_inv_pow hh hp).mul_left C) isOpen_Ioi isPreconnected_Ioi
    (fun j s hs ↦ hg j s (hh.trans hs)) (fun j s hs' ↦ ?_) (half_lt_self ht) (hs t ht)
    (half_lt_self ht)
  have h1 : t / 2 < s := hs'
  refine (hb j s (hh.trans h1)).trans (mul_le_mul_of_nonneg_left ?_ hC)
  have := shift_pos hh j
  gcongr

/-- The derivative of digamma is the trigamma series. -/
theorem hasDerivAt_digamma {t : ℝ} (ht : 0 < t) : HasDerivAt digamma (trigamma t) t := by
  have h := hasDerivAt_tsum_Ioi (g := fun j s ↦ 1 / (1 + (j : ℝ)) - 1 / (s + j))
    (g' := fun j s ↦ 1 / (s + j) ^ 2) (C := 1) ht one_lt_two (fun j s hs ↦ ?_)
    (fun j s hs ↦ ?_) (fun s hs ↦ (hasSum_digamma one_pos hs).summable)
  · refine ((h.add_const (digamma 1)).congr_of_eventuallyEq ?_)
    filter_upwards [Ioi_mem_nhds ht] with s hs
    rw [(hasSum_digamma one_pos hs).tsum_eq]
    ring
  · have h1 := shift_pos hs j
    have h2 := (((hasDerivAt_id s).add_const (j : ℝ)).fun_inv h1.ne').const_sub (1 / (1 + (j : ℝ)))
    convert h2 using 1
    · funext x
      simp
    · simp [neg_div]
  · rw [one_mul, abs_of_nonneg (by positivity)]

private theorem hasDerivAt_trigamma {t : ℝ} (ht : 0 < t) :
    HasDerivAt trigamma (∑' j : ℕ, -2 * (1 / (t + j) ^ 3)) t := by
  refine hasDerivAt_tsum_Ioi (g := fun j s ↦ 1 / (s + (j : ℝ)) ^ 2)
    (g' := fun j s ↦ -2 * (1 / (s + (j : ℝ)) ^ 3)) (C := 2) (p := 3) ht (by norm_num)
    (fun j s hs ↦ ?_) (fun j s hs ↦ ?_)
    (fun s hs ↦ summable_shifted_inv_pow hs one_lt_two)
  · have h1 := shift_pos hs j
    have h2 := (((hasDerivAt_id s).add_const (j : ℝ)).pow 2).fun_inv (pow_ne_zero 2 h1.ne')
    convert h2 using 1
    · funext x
      simp
    · simp only [Pi.pow_apply, id]
      field_simp
      simp
  · have h1 := shift_pos hs j
    rw [abs_mul, abs_of_nonneg (by positivity : (0 : ℝ) ≤ 1 / (s + j) ^ 3)]
    norm_num

/-! ## The function `m` -/

/-- The function `m a = a² ψ'(a) - a`. It is minus the second derivative of the shape likelihood,
times `a²`. -/
@[expose] noncomputable def curv (a : ℝ) : ℝ := a ^ 2 * deriv digamma a - a

private theorem curv_eq {a : ℝ} (ha : 0 < a) : curv a = a ^ 2 * trigamma a - a := by
  rw [curv, (hasDerivAt_digamma ha).deriv]

private theorem tendsto_shift_pow (t c : ℝ) (p : ℕ) (hp : p ≠ 0) :
    Tendsto (fun N : ℕ ↦ c * (t + (N : ℝ))⁻¹ ^ p) atTop (𝓝 0) := by
  simpa [hp] using ((tendsto_inv_shift t).pow p).const_mul c

private theorem trigamma_lower {t : ℝ} (ht : 0 < t) : t⁻¹ + 1 / 2 * t⁻¹ ^ 2 ≤ trigamma t := by
  refine le_tsum_of_step (f := fun j : ℕ ↦ 1 / (t + j) ^ 2)
    (g := fun s ↦ s⁻¹ + 1 / 2 * s⁻¹ ^ 2) (summable_shifted_inv_pow ht one_lt_two) (fun j ↦ ?_) ?_
  · have h1 := shift_pos ht j
    generalize t + (j : ℝ) = s at h1
    have e : 1 / s ^ 2 - ((s⁻¹ + 1 / 2 * s⁻¹ ^ 2) - ((s + 1)⁻¹ + 1 / 2 * (s + 1)⁻¹ ^ 2)) =
        1 / 2 * (s⁻¹ - (s + 1)⁻¹) ^ 2 := by
      field_simp
      ring
    have : 0 ≤ 1 / 2 * (s⁻¹ - (s + 1)⁻¹) ^ 2 := by positivity
    linarith
  · simpa using (tendsto_inv_shift t).add (tendsto_shift_pow t (1 / 2) 2 two_ne_zero)

private theorem trigamma_upper {t : ℝ} (ht : 0 < t) :
    trigamma t ≤ t⁻¹ + 1 / 2 * t⁻¹ ^ 2 + 1 / 6 * t⁻¹ ^ 3 := by
  refine tsum_le_of_step (f := fun j : ℕ ↦ 1 / (t + j) ^ 2)
    (g := fun s ↦ s⁻¹ + 1 / 2 * s⁻¹ ^ 2 + 1 / 6 * s⁻¹ ^ 3)
    (summable_shifted_inv_pow ht one_lt_two) (fun j ↦ ?_) ?_
  · have h1 := shift_pos ht j
    generalize t + (j : ℝ) = s at h1
    have e : (s⁻¹ + 1 / 2 * s⁻¹ ^ 2 + 1 / 6 * s⁻¹ ^ 3) -
        ((s + 1)⁻¹ + 1 / 2 * (s + 1)⁻¹ ^ 2 + 1 / 6 * (s + 1)⁻¹ ^ 3) - 1 / s ^ 2 =
        1 / 6 * (s⁻¹ - (s + 1)⁻¹) ^ 3 := by
      field_simp
      ring
    have h2 : (s + 1)⁻¹ ≤ s⁻¹ := by gcongr; linarith
    have : 0 ≤ 1 / 6 * (s⁻¹ - (s + 1)⁻¹) ^ 3 := by
      have := sub_nonneg.mpr h2
      positivity
    linarith
  · simpa using ((tendsto_inv_shift t).add (tendsto_shift_pow t (1 / 2) 2 two_ne_zero)).add
      (tendsto_shift_pow t (1 / 6) 3 three_ne_zero)

private theorem trigamma_step {t : ℝ} (ht : 0 < t) : trigamma t = trigamma (t + 1) + t⁻¹ ^ 2 := by
  rw [trigamma, (summable_shifted_inv_pow ht one_lt_two).tsum_eq_zero_add, trigamma, add_comm]
  congr 1
  · refine tsum_congr fun j ↦ ?_
    push_cast
    ring_nf
  · simp

private theorem trigamma_upper' {t : ℝ} (ht : 0 < t) : trigamma (t + 1) < t⁻¹ := by
  have h1 : 0 < t + 1 := by positivity
  refine (trigamma_upper h1).trans_lt (sub_pos.mp ?_)
  have e : t⁻¹ - ((t + 1)⁻¹ + 1 / 2 * (t + 1)⁻¹ ^ 2 + 1 / 6 * (t + 1)⁻¹ ^ 3) =
      (3 * t ^ 2 + 8 * t + 6) / (6 * t * (t + 1) ^ 3) := by
    field_simp
    ring
  rw [e]
  positivity

/-- `m a > 1 / 2`. -/
theorem half_lt_curv {a : ℝ} (ha : 0 < a) : 1 / 2 < curv a := by
  have h1 := trigamma_step ha
  have h2 := trigamma_lower (show 0 < a + 1 by positivity)
  rw [curv_eq ha, h1]
  have h3 := mul_le_mul_of_nonneg_left h2 (sq_nonneg a)
  have e1 : a ^ 2 * a⁻¹ ^ 2 = 1 := by field_simp
  have e2 : a ^ 2 * ((a + 1)⁻¹ + 1 / 2 * (a + 1)⁻¹ ^ 2) + 1 - a =
      1 / 2 + 1 / (2 * (a + 1) ^ 2) := by
    field_simp
    ring
  have h4 : 0 < 1 / (2 * (a + 1) ^ 2) := by positivity
  linarith

/-- `m a < 1`. -/
theorem curv_lt_one {a : ℝ} (ha : 0 < a) : curv a < 1 := by
  have h1 := trigamma_step ha
  have h2 := mul_lt_mul_of_pos_left (trigamma_upper' ha) (sq_pos_of_pos ha)
  rw [curv_eq ha, h1]
  have e1 : a ^ 2 * a⁻¹ ^ 2 = 1 := by field_simp
  have e2 : a ^ 2 * a⁻¹ = a := by field_simp
  linarith

theorem curv_pos {a : ℝ} (ha : 0 < a) : 0 < curv a := by linarith [half_lt_curv ha]

theorem tendsto_curv_zero : Tendsto curv (𝓝[>] 0) (𝓝 1) := by
  have h1 : Tendsto (fun a : ℝ ↦ 1 - a) (𝓝[>] 0) (𝓝 1) := by
    have : Continuous fun a : ℝ ↦ 1 - a := by fun_prop
    simpa using (this.tendsto 0).mono_left nhdsWithin_le_nhds
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' h1 tendsto_const_nhds ?_ ?_
  · filter_upwards [self_mem_nhdsWithin] with a (ha : 0 < a)
    have h2 := trigamma_lower (show 0 < a + 1 by positivity)
    rw [curv_eq ha, trigamma_step ha]
    have e1 : a ^ 2 * a⁻¹ ^ 2 = 1 := by field_simp
    have h3 : 0 ≤ trigamma (a + 1) := le_trans (by positivity) h2
    nlinarith [mul_nonneg (sq_nonneg a) h3]
  · filter_upwards [self_mem_nhdsWithin] with a (ha : 0 < a) using (curv_lt_one ha).le

theorem tendsto_curv_atTop : Tendsto curv atTop (𝓝 (1 / 2)) := by
  have h1 : Tendsto (fun a : ℝ ↦ 1 / 2 + 1 / 6 * a⁻¹) atTop (𝓝 (1 / 2)) := by
    have := (tendsto_inv_atTop_zero.const_mul (1 / 6 : ℝ)).const_add (1 / 2)
    rwa [mul_zero, add_zero] at this
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h1 ?_ ?_
  · filter_upwards [eventually_gt_atTop 0] with a ha using (half_lt_curv ha).le
  · filter_upwards [eventually_gt_atTop 0] with a ha
    have h2 := mul_le_mul_of_nonneg_left (trigamma_upper ha) (sq_nonneg a)
    have e : a ^ 2 * (a⁻¹ + 1 / 2 * a⁻¹ ^ 2 + 1 / 6 * a⁻¹ ^ 3) = a + 1 / 2 + 1 / 6 * a⁻¹ := by
      field_simp
    rw [curv_eq ha]
    linarith

/-- The bound `m a ≤ 1 / 2 + 1 / (6 a)`. -/
theorem curv_le {a : ℝ} (ha : 0 < a) : curv a ≤ 1 / 2 + 1 / 6 * a⁻¹ := by
  have h2 := mul_le_mul_of_nonneg_left (trigamma_upper ha) (sq_nonneg a)
  have e : a ^ 2 * (a⁻¹ + 1 / 2 * a⁻¹ ^ 2 + 1 / 6 * a⁻¹ ^ 3) = a + 1 / 2 + 1 / 6 * a⁻¹ := by
    field_simp
  rw [curv_eq ha]
  linarith

private theorem hasDerivAt_curv {a : ℝ} (ha : 0 < a) :
    ∃ c, HasDerivAt curv c a ∧ |a * c| ≤ 1 := by
  set d := ∑' j : ℕ, -2 * (1 / (a + j) ^ 3)
  have hd : HasDerivAt trigamma d a := hasDerivAt_trigamma ha
  have hc : HasDerivAt curv (2 * a * trigamma a + a ^ 2 * d - 1) a := by
    have h := (((hasDerivAt_id a).pow 2).mul hd).sub (hasDerivAt_id a)
    refine (h.congr_of_eventuallyEq ?_).congr_deriv (by simp)
    filter_upwards [Ioi_mem_nhds ha] with s hs
    exact curv_eq hs
  refine ⟨_, hc, ?_⟩
  have hup : d < -(trigamma a / a) := by
    rw [← hd.deriv]
    exact (trigamma_deriv_lt ha).2
  have hlo : -(2 * a⁻¹ ^ 3 + a⁻¹ ^ 2) ≤ d := by
    have hs := summable_shifted_inv_pow ha (k := 3) (by norm_num)
    refine le_tsum_of_step (f := fun j : ℕ ↦ -2 * (1 / (a + j) ^ 3))
      (g := fun s ↦ -(2 * s⁻¹ ^ 3 + s⁻¹ ^ 2)) (hs.mul_left (-2)) (fun j ↦ ?_) ?_
    · have h1 := shift_pos ha j
      generalize a + (j : ℝ) = s at h1
      have e : -2 * (1 / s ^ 3) - (-(2 * s⁻¹ ^ 3 + s⁻¹ ^ 2) -
          -(2 * (s + 1)⁻¹ ^ 3 + (s + 1)⁻¹ ^ 2)) = (3 * s + 1) / (s ^ 2 * (s + 1) ^ 3) := by
        field_simp
        ring
      have : 0 < (3 * s + 1) / (s ^ 2 * (s + 1) ^ 3) := by positivity
      linarith
    · simpa using ((tendsto_shift_pow a 2 3 three_ne_zero).add
        (tendsto_shift_pow a 1 2 two_ne_zero)).neg
  have h1 := half_lt_curv ha
  have h2 := curv_lt_one ha
  rw [curv_eq ha] at h1 h2
  have h3 := mul_lt_mul_of_pos_left hup (pow_pos ha 3)
  have h4 := mul_le_mul_of_nonneg_left hlo (pow_pos ha 3).le
  have e3 : a ^ 3 * -(trigamma a / a) = -(a ^ 2 * trigamma a) := by field_simp
  have e4 : a ^ 3 * -(2 * a⁻¹ ^ 3 + a⁻¹ ^ 2) = -(2 + a) := by field_simp
  rw [e3] at h3
  rw [e4] at h4
  rw [abs_le]
  constructor <;> nlinarith

/-- On the logarithmic scale `m` is Lipschitz with constant one. -/
theorem abs_curv_sub_le {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    |curv a - curv b| ≤ |Real.log a - Real.log b| := by
  have h (t : ℝ) : ∃ c, HasDerivAt (fun t ↦ curv (Real.exp t)) c t ∧ ‖c‖ ≤ 1 := by
    obtain ⟨c, hc, hb⟩ := hasDerivAt_curv (Real.exp_pos t)
    exact ⟨_, hc.comp t (Real.hasDerivAt_exp t), by rwa [Real.norm_eq_abs, mul_comm]⟩
  choose c hc hb' using h
  have := convex_univ.norm_image_sub_le_of_norm_hasDerivWithin_le
    (fun t _ ↦ (hc t).hasDerivWithinAt) (fun t _ ↦ hb' t) (mem_univ (Real.log b))
    (mem_univ (Real.log a))
  simpa [Real.exp_log ha, Real.exp_log hb] using this

/-! ## The function `k` -/

theorem hasDerivAt_scoreGap {a : ℝ} (ha : 0 < a) :
    HasDerivAt scoreGap (-curv a / a ^ 2) a := by
  have h := (Real.hasDerivAt_log ha.ne').sub (hasDerivAt_digamma ha)
  refine h.congr_deriv ?_
  rw [curv_eq ha]
  field_simp
  ring

/-- Increments of `k` against increments of `1 / a`. -/
theorem scoreGap_sub_bounds {a b c C : ℝ} (ha : 0 < a) (hab : a ≤ b)
    (hc : ∀ x ∈ Icc a b, c ≤ curv x) (hC : ∀ x ∈ Icc a b, curv x ≤ C) :
    c * (a⁻¹ - b⁻¹) ≤ scoreGap a - scoreGap b ∧ scoreGap a - scoreGap b ≤ C * (a⁻¹ - b⁻¹) := by
  have hpos (x : ℝ) (hx : x ∈ Icc a b) : 0 < x := ha.trans_le hx.1
  have hd (r x : ℝ) (hx : x ∈ Icc a b) :
      HasDerivAt (fun x ↦ scoreGap x - r * x⁻¹) ((r - curv x) / x ^ 2) x := by
    have h := (hasDerivAt_scoreGap (hpos x hx)).sub ((hasDerivAt_inv (hpos x hx).ne').const_mul r)
    exact h.congr_deriv (by ring)
  have h1 : AntitoneOn (fun x ↦ scoreGap x - c * x⁻¹) (Icc a b) := by
    refine antitoneOn_of_deriv_nonpos (convex_Icc a b)
      (fun x hx ↦ (hd c x hx).continuousAt.continuousWithinAt)
      (fun x hx ↦ (hd c x (interior_subset hx)).differentiableAt.differentiableWithinAt)
      fun x hx ↦ ?_
    have hx := interior_subset hx
    rw [(hd c x hx).deriv]
    exact div_nonpos_of_nonpos_of_nonneg (by linarith [hc x hx]) (sq_nonneg x)
  have h2 : MonotoneOn (fun x ↦ scoreGap x - C * x⁻¹) (Icc a b) := by
    refine monotoneOn_of_deriv_nonneg (convex_Icc a b)
      (fun x hx ↦ (hd C x hx).continuousAt.continuousWithinAt)
      (fun x hx ↦ (hd C x (interior_subset hx)).differentiableAt.differentiableWithinAt)
      fun x hx ↦ ?_
    have hx := interior_subset hx
    rw [(hd C x hx).deriv]
    exact div_nonneg (by linarith [hC x hx]) (sq_nonneg x)
  have h3 := h1 ⟨le_rfl, hab⟩ ⟨hab, le_rfl⟩ hab
  have h4 := h2 ⟨le_rfl, hab⟩ ⟨hab, le_rfl⟩ hab
  constructor <;> linarith

/-- The same without an order of the two shapes, in absolute values. -/
theorem abs_scoreGap_sub_bounds {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    1 / 2 * |a⁻¹ - b⁻¹| ≤ |scoreGap a - scoreGap b| ∧
      |scoreGap a - scoreGap b| ≤ |a⁻¹ - b⁻¹| := by
  wlog hab : a ≤ b generalizing a b
  · rw [abs_sub_comm a⁻¹, abs_sub_comm (scoreGap a)]
    exact this hb ha (le_of_not_ge hab)
  obtain ⟨h1, h2⟩ := scoreGap_sub_bounds (c := 1 / 2) (C := 1) ha hab
    (fun x hx ↦ (half_lt_curv (ha.trans_le hx.1)).le)
    (fun x hx ↦ (curv_lt_one (ha.trans_le hx.1)).le)
  have h3 : 0 ≤ a⁻¹ - b⁻¹ := sub_nonneg.mpr (by gcongr)
  rw [abs_of_nonneg h3, abs_of_nonneg (by linarith)]
  exact ⟨h1, by linarith⟩

/-- `k a > 0`. -/
theorem scoreGap_pos {a : ℝ} (ha : 0 < a) : 0 < scoreGap a := by
  have h1 : 0 < a + 1 := by positivity
  have h0 : 0 ≤ scoreGap (a + 1) := by
    refine le_of_tendsto scoreGap_tendsto_atTop ?_
    filter_upwards [eventually_ge_atTop (a + 1)] with b hb
    exact scoreGap_strictAnti.antitoneOn h1 (h1.trans_le hb) hb
  exact h0.trans_lt (scoreGap_strictAnti ha h1 (lt_add_one a))

/-- `k a < 1 / a`. -/
theorem scoreGap_lt_inv {a : ℝ} (ha : 0 < a) : scoreGap a < a⁻¹ := by
  have h1 : 0 < a + 1 := by positivity
  have hle {b : ℝ} (hb : 0 < b) : scoreGap b ≤ b⁻¹ := by
    have hl : Tendsto (fun x : ℝ ↦ scoreGap x + b⁻¹ - x⁻¹) atTop (𝓝 b⁻¹) := by
      simpa using (scoreGap_tendsto_atTop.add_const b⁻¹).sub tendsto_inv_atTop_zero
    refine ge_of_tendsto hl ?_
    filter_upwards [eventually_ge_atTop b] with x hx
    have := (scoreGap_sub_bounds (c := 0) (C := 1) hb hx (fun y hy ↦
      (curv_pos (hb.trans_le hy.1)).le) fun y hy ↦ (curv_lt_one (hb.trans_le hy.1)).le).2
    linarith
  have hd (x : ℝ) (hx : x ∈ Icc a (a + 1)) :
      HasDerivAt (fun x ↦ scoreGap x - x⁻¹) ((1 - curv x) / x ^ 2) x := by
    have hx0 : 0 < x := ha.trans_le hx.1
    exact ((hasDerivAt_scoreGap hx0).sub (hasDerivAt_inv hx0.ne')).congr_deriv (by ring)
  have hm : StrictMonoOn (fun x ↦ scoreGap x - x⁻¹) (Icc a (a + 1)) := by
    refine strictMonoOn_of_deriv_pos (convex_Icc _ _)
      (fun x hx ↦ (hd x hx).continuousAt.continuousWithinAt) fun x hx ↦ ?_
    have hx := interior_subset hx
    have hx0 : 0 < x := ha.trans_le hx.1
    rw [(hd x hx).deriv]
    have := curv_lt_one hx0
    exact div_pos (by linarith) (by positivity)
  have h2 := hm ⟨le_rfl, by linarith⟩ ⟨by linarith, le_rfl⟩ (lt_add_one a)
  have h3 := hle h1
  linarith

/-! ## The fitted shape -/

theorem exists_scoreGap_eq {w : ℝ} (hw : 0 < w) : ∃ a > 0, scoreGap a = w := by
  obtain ⟨a, ha, hga⟩ := ((show ∀ᶠ t : ℝ in 𝓝[>] 0, 0 < t from self_mem_nhdsWithin).and
    (scoreGap_tendsto_zero.eventually (eventually_gt_atTop w))).exists
  obtain ⟨b, hb, hgb⟩ := ((eventually_gt_atTop (0 : ℝ)).and
    (scoreGap_tendsto_atTop.eventually (Iio_mem_nhds hw))).exists
  have hc : ContinuousOn scoreGap (uIcc a b) := fun x hx ↦
    (hasDerivAt_scoreGap ((lt_min ha hb).trans_le hx.1)).continuousAt.continuousWithinAt
  obtain ⟨x, hx, he⟩ := intermediate_value_uIcc hc
    (show w ∈ uIcc (scoreGap a) (scoreGap b) from mem_uIcc.mpr (.inr ⟨le_of_lt hgb, hga.le⟩))
  exact ⟨x, (lt_min ha hb).trans_le hx.1, he⟩

open Classical in
/-- The fitted shape as a function of `w`: the solution of `k a = w`, and zero if `w ≤ 0`. -/
@[expose] noncomputable def shape (w : ℝ) : ℝ :=
  if h : 0 < w then (exists_scoreGap_eq h).choose else 0

theorem shape_pos {w : ℝ} (hw : 0 < w) : 0 < shape w := by
  rw [shape, dite_eq_left hw]
  exact (exists_scoreGap_eq hw).choose_spec.1

theorem scoreGap_shape {w : ℝ} (hw : 0 < w) : scoreGap (shape w) = w := by
  rw [shape, dite_eq_left hw]
  exact (exists_scoreGap_eq hw).choose_spec.2

theorem shape_scoreGap {a : ℝ} (ha : 0 < a) : shape (scoreGap a) = a :=
  scoreGap_strictAnti.injOn (shape_pos (scoreGap_pos ha)) ha (scoreGap_shape (scoreGap_pos ha))

theorem monotone_inv_shape : Monotone fun w ↦ (shape w)⁻¹ := by
  intro v w hvw
  rcases le_or_gt v 0 with hv | hv
  · have : shape v = 0 := by rw [shape, dite_eq_right hv.not_gt]
    simp only [this, inv_zero, inv_nonneg]
    rcases le_or_gt w 0 with hw | hw
    · rw [shape, dite_eq_right hw.not_gt]
    · exact (shape_pos hw).le
  · have hw := hv.trans_le hvw
    have h : shape w ≤ shape v := by
      by_contra! h
      have := scoreGap_strictAnti (shape_pos hv) (shape_pos hw) h
      rw [scoreGap_shape hv, scoreGap_shape hw] at this
      exact this.not_ge hvw
    have := shape_pos hw
    change (shape v)⁻¹ ≤ (shape w)⁻¹
    gcongr

@[fun_prop]
theorem measurable_shape : Measurable shape := by
  have h := monotone_inv_shape.measurable.inv
  have he : (fun w ↦ (shape w)⁻¹)⁻¹ = shape := funext fun w ↦ inv_inv (shape w)
  rwa [he] at h

/-! ## The profile likelihood of the shape -/

/-- The part `P` of the log likelihood per observation that depends on the shape alone. -/
@[expose] noncomputable def prof (w a : ℝ) : ℝ :=
  a * Real.log a - a - Real.log (Real.Gamma a) - a * w

theorem hasDerivAt_prof (w : ℝ) {a : ℝ} (ha : 0 < a) :
    HasDerivAt (prof w) (scoreGap a - w) a := by
  have h := ((((hasDerivAt_id a).mul (Real.hasDerivAt_log ha.ne')).sub (hasDerivAt_id a)).sub
    (hasDerivAt_logGamma ha)).sub ((hasDerivAt_id a).mul_const w)
  refine h.congr_deriv ?_
  simp only [id, one_mul, scoreGap]
  rw [mul_inv_cancel₀ ha.ne']
  ring

/-- `P` is strictly concave. -/
theorem strictConcaveOn_prof (w : ℝ) : StrictConcaveOn ℝ (Ioi 0) (prof w) := by
  apply StrictAntiOn.strictConcaveOn_of_deriv (convex_Ioi _)
    (fun a ha ↦ (hasDerivAt_prof w ha).continuousAt.continuousWithinAt)
  rw [interior_Ioi]
  intro a ha b hb hab
  rw [(hasDerivAt_prof w ha).deriv, (hasDerivAt_prof w hb).deriv]
  linarith [scoreGap_strictAnti ha hb hab]

theorem hasDerivAt_h {r : ℝ} (hr : 0 < r) : HasDerivAt h (1 - r⁻¹) r :=
  ((hasDerivAt_id r).sub_const 1).sub (Real.hasDerivAt_log hr.ne')

private theorem hasDerivAt_gap {w c : ℝ} (hw : 0 < w) {a : ℝ} (ha : 0 < a) :
    HasDerivAt (fun a ↦ prof w (shape w) - prof w a - c * h (a / shape w))
      (c * (a⁻¹ - (shape w)⁻¹) - (scoreGap a - scoreGap (shape w))) a := by
  have hs := shape_pos hw
  have h1 := (hasDerivAt_h (div_pos ha hs)).comp a ((hasDerivAt_id a).div_const (shape w))
  refine (((hasDerivAt_prof w ha).const_sub _).sub (h1.const_mul c)).congr_deriv ?_
  rw [scoreGap_shape hw]
  field_simp
  ring

/-- Lower comparison of the loss of the shape likelihood with `h`. -/
theorem le_prof_gap {w c a : ℝ} (hw : 0 < w) (ha : 0 < a)
    (hc : ∀ x ∈ uIcc a (shape w), c ≤ curv x) :
    c * h (a / shape w) ≤ prof w (shape w) - prof w a := by
  have hs := shape_pos hw
  have h0 : prof w (shape w) - prof w (shape w) - c * h (shape w / shape w) = 0 := by
    simp [h, div_self hs.ne']
  rcases le_total a (shape w) with hab | hab
  · rw [uIcc_of_le hab] at hc
    have hp (x : ℝ) (hx : x ∈ Icc a (shape w)) : 0 < x := ha.trans_le hx.1
    have hm : AntitoneOn (fun a ↦ prof w (shape w) - prof w a - c * h (a / shape w))
        (Icc a (shape w)) := by
      refine antitoneOn_of_deriv_nonpos (convex_Icc _ _)
        (fun x hx ↦ (hasDerivAt_gap hw (hp x hx)).continuousAt.continuousWithinAt)
        (fun x hx ↦ (hasDerivAt_gap hw
          (hp x (interior_subset hx))).differentiableAt.differentiableWithinAt) fun x hx ↦ ?_
      have hx := interior_subset hx
      rw [(hasDerivAt_gap hw (hp x hx)).deriv]
      have := (scoreGap_sub_bounds (c := c) (C := 1) (hp x hx) hx.2
        (fun y hy ↦ hc y ⟨hx.1.trans hy.1, hy.2⟩)
        fun y hy ↦ (curv_lt_one ((hp x hx).trans_le hy.1)).le).1
      linarith
    have := hm ⟨le_rfl, hab⟩ ⟨hab, le_rfl⟩ hab
    simp only [h0] at this
    linarith
  · rw [uIcc_of_ge hab] at hc
    have hp (x : ℝ) (hx : x ∈ Icc (shape w) a) : 0 < x := hs.trans_le hx.1
    have hm : MonotoneOn (fun a ↦ prof w (shape w) - prof w a - c * h (a / shape w))
        (Icc (shape w) a) := by
      refine monotoneOn_of_deriv_nonneg (convex_Icc _ _)
        (fun x hx ↦ (hasDerivAt_gap hw (hp x hx)).continuousAt.continuousWithinAt)
        (fun x hx ↦ (hasDerivAt_gap hw
          (hp x (interior_subset hx))).differentiableAt.differentiableWithinAt) fun x hx ↦ ?_
      have hx := interior_subset hx
      rw [(hasDerivAt_gap hw (hp x hx)).deriv]
      have := (scoreGap_sub_bounds (c := c) (C := 1) hs hx.1
        (fun y hy ↦ hc y ⟨hy.1, hy.2.trans hx.2⟩)
        fun y hy ↦ (curv_lt_one (hs.trans_le hy.1)).le).1
      linarith
    have := hm ⟨le_rfl, hab⟩ ⟨hab, le_rfl⟩ hab
    simp only [h0] at this
    linarith

/-- Upper comparison of the loss of the shape likelihood with `h`. -/
theorem prof_gap_le {w C a : ℝ} (hw : 0 < w) (ha : 0 < a)
    (hC : ∀ x ∈ uIcc a (shape w), curv x ≤ C) :
    prof w (shape w) - prof w a ≤ C * h (a / shape w) := by
  have hs := shape_pos hw
  have h0 : prof w (shape w) - prof w (shape w) - C * h (shape w / shape w) = 0 := by
    simp [h, div_self hs.ne']
  rcases le_total a (shape w) with hab | hab
  · rw [uIcc_of_le hab] at hC
    have hp (x : ℝ) (hx : x ∈ Icc a (shape w)) : 0 < x := ha.trans_le hx.1
    have hm : MonotoneOn (fun a ↦ prof w (shape w) - prof w a - C * h (a / shape w))
        (Icc a (shape w)) := by
      refine monotoneOn_of_deriv_nonneg (convex_Icc _ _)
        (fun x hx ↦ (hasDerivAt_gap hw (hp x hx)).continuousAt.continuousWithinAt)
        (fun x hx ↦ (hasDerivAt_gap hw
          (hp x (interior_subset hx))).differentiableAt.differentiableWithinAt) fun x hx ↦ ?_
      have hx := interior_subset hx
      rw [(hasDerivAt_gap hw (hp x hx)).deriv]
      have := (scoreGap_sub_bounds (c := 0) (C := C) (hp x hx) hx.2
        (fun y hy ↦ (curv_pos ((hp x hx).trans_le hy.1)).le)
        fun y hy ↦ hC y ⟨hx.1.trans hy.1, hy.2⟩).2
      linarith
    have := hm ⟨le_rfl, hab⟩ ⟨hab, le_rfl⟩ hab
    simp only [h0] at this
    linarith
  · rw [uIcc_of_ge hab] at hC
    have hp (x : ℝ) (hx : x ∈ Icc (shape w) a) : 0 < x := hs.trans_le hx.1
    have hm : AntitoneOn (fun a ↦ prof w (shape w) - prof w a - C * h (a / shape w))
        (Icc (shape w) a) := by
      refine antitoneOn_of_deriv_nonpos (convex_Icc _ _)
        (fun x hx ↦ (hasDerivAt_gap hw (hp x hx)).continuousAt.continuousWithinAt)
        (fun x hx ↦ (hasDerivAt_gap hw
          (hp x (interior_subset hx))).differentiableAt.differentiableWithinAt) fun x hx ↦ ?_
      have hx := interior_subset hx
      rw [(hasDerivAt_gap hw (hp x hx)).deriv]
      have := (scoreGap_sub_bounds (c := 0) (C := C) hs hx.1
        (fun y hy ↦ (curv_pos (hs.trans_le hy.1)).le)
        fun y hy ↦ hC y ⟨hy.1, hy.2.trans hx.2⟩).2
      linarith
    have := hm ⟨le_rfl, hab⟩ ⟨hab, le_rfl⟩ hab
    simp only [h0] at this
    linarith

/-- The loss is at least `h (a / shape w) / 2` for every shape. -/
theorem half_h_le_prof_gap {w a : ℝ} (hw : 0 < w) (ha : 0 < a) :
    1 / 2 * h (a / shape w) ≤ prof w (shape w) - prof w a :=
  le_prof_gap hw ha fun _ hx ↦ (half_lt_curv ((lt_min ha (shape_pos hw)).trans_le hx.1)).le

theorem isMaxOn_prof {w : ℝ} (hw : 0 < w) : IsMaxOn (prof w) (Ioi 0) (shape w) := by
  intro a (ha : 0 < a)
  have h1 := half_h_le_prof_gap hw ha
  have h2 := h_nonneg (div_pos ha (shape_pos hw))
  change prof w a ≤ prof w (shape w)
  linarith

/-- The maximizer of `P` is unique. -/
theorem eq_shape_of_isMaxOn {w a : ℝ} (hw : 0 < w) (ha : 0 < a) (hm : IsMaxOn (prof w) (Ioi 0) a) :
    a = shape w :=
  (strictConcaveOn_prof w).eq_of_isMaxOn hm (isMaxOn_prof hw) ha (shape_pos hw)

end Asymptotics.Uniform.GammaCorner

end
