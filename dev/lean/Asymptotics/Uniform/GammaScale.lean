module

public import Asymptotics.Uniform.GammaShapeCutoff
import TauCeti.Probability.Distributions.Gamma.Basic
import Mathlib.Analysis.SpecialFunctions.Complex.LogBounds
import Mathlib.Tactic

set_option linter.style.header false

/-! # The uniform likelihood ratio cutoff for the scale of a gamma sample

The shape and the scale are both unknown and the truth can be any pair of positive numbers.

* `valid_scale`: `2 log 20` is a uniformly valid cutoff at level `0.05`.
* `cStar_scale`: it is the sharp uniform cutoff.

Let `r` be the sample mean over the true mean and `v = α / α̂`. Validity combines two bounds.
If `n α` grows slowly or stays bounded, `scale_small` compares the statistic with the known-shape
statistic `2 n α h r`, whose tail is at most `exp (-c / 2)`. If `n α → ∞`, `scale_compare` bounds
the statistic by the square of a normalized sum with a standard normal limit, and
`gaussian_abs_tail` bounds the tail of the limit by `exp (-c / 2)`. Necessity comes from truths with
`n α → 0`, where `le_stat_scale` bounds the statistic from below.

This is Step 5 of `dev/research/uniform-wilks/gamma.md`.

## Deviations

* The chapter passes to subsequences with `n α → λ` in `[0, ∞]` and finds the limit law for each
  `λ`. Here each sequence of truths is split at `n α = n ^ (1 / 8)`. Only upper bounds for the tails
  are proved, and a lower bound for `n α → 0`. The limit laws are not identified.
* For `n α → ∞` the statistic is bounded by its value at one explicit shape, the minimizer of the
  quadratic approximation.
-/

public section

open Filter Set MeasureTheory ProbabilityTheory Topology UnivariateML.Gamma
open scoped ENNReal NNReal

namespace Asymptotics.Uniform

/-- The two-sided tail of a standard normal variable is at most `exp (-s² / 2)`. -/
theorem gaussian_abs_tail {s : ℝ} (hs : 0 ≤ s) :
    gaussianReal 0 1 {t | s < |t|} ≤ ENNReal.ofReal (Real.exp (-s ^ 2 / 2)) := by
  have hone (c : ℝ) : gaussianReal 0 1 {t | s < c * t} ≤
      ENNReal.ofReal (Real.exp (-s ^ 2 / 2)) * gaussianReal 0 1 {t | 0 < c * t} ∨ c ^ 2 ≠ 1 := by
    by_cases hc : c ^ 2 = 1
    swap
    · exact .inr hc
    left
    have hm (u : ℝ) : MeasurableSet {t : ℝ | u < c * t} :=
      measurableSet_lt measurable_const (by fun_prop)
    have h1 : gaussianReal 0 1 {t | s < c * t} = gaussianReal (0 - c * s) 1 {t | 0 < c * t} := by
      rw [← gaussianReal_map_sub_const, Measure.map_apply (by fun_prop) (hm 0)]
      congr 1
      ext t
      change s < c * t ↔ 0 < c * (t - c * s)
      have : c * (t - c * s) = c * t - s := by linear_combination (-s) * hc
      rw [this, sub_pos]
    rw [h1, gaussianReal_apply _ one_ne_zero, gaussianReal_apply _ one_ne_zero,
      ← lintegral_const_mul' _ _ ENNReal.ofReal_ne_top]
    refine setLIntegral_mono' (hm 0) fun t (ht : 0 < c * t) ↦ ?_
    rw [gaussianPDF, gaussianPDF, ← ENNReal.ofReal_mul (Real.exp_pos _).le]
    refine ENNReal.ofReal_le_ofReal ?_
    rw [gaussianPDFReal, gaussianPDFReal, mul_left_comm, ← Real.exp_add]
    gcongr
    have e : (t - (0 - c * s)) ^ 2 = t ^ 2 + 2 * s * (c * t) + s ^ 2 := by
      linear_combination s ^ 2 * hc
    rw [e]
    simp only [NNReal.coe_one, mul_one, sub_zero]
    nlinarith [mul_nonneg hs ht.le]
  have h1 := (hone 1).resolve_right (by norm_num)
  have h2 := (hone (-1)).resolve_right (by norm_num)
  have hsub : {t : ℝ | s < |t|} ⊆ {t | s < 1 * t} ∪ {t | s < -1 * t} := by
    intro t (ht : s < |t|)
    rcases lt_abs.mp ht with h | h
    · exact .inl (by simpa using h)
    · exact .inr (by simpa using h)
  have hdisj : Disjoint {t : ℝ | 0 < 1 * t} {t | 0 < -1 * t} := by
    refine disjoint_left.mpr fun t (h3 : 0 < 1 * t) (h4 : 0 < -1 * t) ↦ ?_
    linarith
  calc _ ≤ _ := (measure_mono hsub).trans (measure_union_le _ _)
    _ ≤ _ := add_le_add h1 h2
    _ = ENNReal.ofReal (Real.exp (-s ^ 2 / 2)) *
        gaussianReal 0 1 ({t | 0 < 1 * t} ∪ {t | 0 < -1 * t}) := by
      rw [← mul_add, measure_union hdisj (measurableSet_lt measurable_const (by fun_prop))]
    _ ≤ ENNReal.ofReal (Real.exp (-s ^ 2 / 2)) * 1 := by gcongr; exact prob_le_one
    _ = _ := mul_one _

namespace GammaCorner

variable {n : ℕ}

/-- The statistic of the scale at a shape `α̂ s`. -/
private theorem stat_scale_le (p : Truth) (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (hw : 0 < logRatio x) {s : ℝ} (hs : 0 < s) :
    stat Prod.snd n p x ≤ ENNReal.ofReal (2 * n * (prof (logRatio x) (shape (logRatio x)) -
      prof (logRatio x) (shape (logRatio x) * s) + shape (logRatio x) * s *
        h (ratio p x * (p.1.1 / shape (logRatio x)) / s))) := by
  have ha := shape_pos hw
  have hα := p.shape_pos
  have hθ := p.scale_pos
  refine (stat_le Prod.snd p hn hx hw (q := (shape (logRatio x) * s, p.1.2))
    ⟨mul_pos ha hs, hθ⟩ rfl).trans_eq ?_
  have e : avg x / (shape (logRatio x) * s * p.1.2) =
      ratio p x * (p.1.1 / shape (logRatio x)) / s := by
    rw [ratio]
    field_simp
  rw [loss, e]

/-! ## Small and moderate `n α` -/

private theorem abs_log_le_h {r : ℝ} (hr : 0 < r) : |Real.log r| ≤ 2 * h r + 2 := by
  have h1 := Real.log_le_sub_one_of_pos hr
  have h2 := Real.log_le_sub_one_of_pos (show 0 < r / 2 by positivity)
  rw [Real.log_div hr.ne' two_ne_zero] at h2
  have h3 := Real.log_le_sub_one_of_pos (show (0 : ℝ) < 2 by norm_num)
  unfold h
  rw [abs_le]
  constructor <;> linarith

/-- The known-shape statistic bounds the statistic of the scale up to a small relative and a small
absolute error. -/
private theorem scale_small (p : Truth) (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (hw : 0 < logRatio x) {η : ℝ} (hη : η ≤ 1 / 2)
    (h1 : |p.1.1 / shape (logRatio x) - 1| ≤ η) :
    stat Prod.snd n p x ≤ ENNReal.ofReal (2 * (n * p.1.1) * h (ratio p x) * (1 + 4 * η) +
      20 * (n * p.1.1) * η) := by
  refine (stat_scale_le p hn hx hw one_pos).trans (ENNReal.ofReal_le_ofReal ?_)
  have ha := shape_pos hw
  have hα := p.shape_pos
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hr := ratio_pos p hn hx
  have hlog := abs_log_le_h hr
  have hh := h_nonneg hr
  set r := ratio p x
  set a := shape (logRatio x)
  have hη0 : 0 ≤ η := (abs_nonneg _).trans h1
  obtain ⟨hv1, hv2⟩ := abs_le.mp h1
  set u := a / p.1.1 with hu
  have hu0 : 0 < u := div_pos ha hα
  have hvu : p.1.1 / a = u⁻¹ := by rw [hu, inv_div]
  rw [hvu] at hv1 hv2
  have hu1 : |u - 1| ≤ 2 * η := by
    have h3 : u⁻¹ * u = 1 := inv_mul_cancel₀ hu0.ne'
    have h4 : u ≤ 2 := by nlinarith
    rw [abs_le]
    constructor <;> nlinarith
  have hu2 : u ≤ 2 := by linarith [(abs_le.mp hu1).2]
  simp only [mul_one, div_one, sub_self, zero_add, hvu]
  have e1 : a = p.1.1 * u := by rw [hu]; field_simp
  have e2 : 2 * n * (a * h (r * u⁻¹)) = 2 * (n * p.1.1) * (u * h (r * u⁻¹)) := by
    rw [e1]
    ring
  have e3 : u * h (r * u⁻¹) = h r + (1 - u) * (1 + Real.log r) + u * Real.log u := by
    rw [h, h, Real.log_mul hr.ne' (inv_ne_zero hu0.ne'), Real.log_inv]
    field_simp
    ring
  have h5 : (1 - u) * (1 + Real.log r) ≤ 2 * η * (2 * h r + 3) := by
    refine (le_abs_self _).trans ?_
    rw [abs_mul, abs_sub_comm]
    have : |1 + Real.log r| ≤ 2 * h r + 3 := by
      refine (abs_add_le _ _).trans ?_
      rw [abs_one]
      linarith
    gcongr
  have h6 : u * Real.log u ≤ 4 * η := by
    have h7 := Real.log_le_sub_one_of_pos hu0
    have h8 := (abs_le.mp hu1).2
    nlinarith
  rw [e2, e3]
  have hl : 0 < n * p.1.1 := mul_pos hn' hα
  have h9 : h r + (1 - u) * (1 + Real.log r) + u * Real.log u ≤ h r * (1 + 4 * η) + 10 * η := by
    linarith
  calc _ ≤ 2 * (n * p.1.1) * (h r * (1 + 4 * η) + 10 * η) := by gcongr
    _ = _ := by ring

/-- The tail bound for `n α ≤ y`, where `y = n ^ (1 / 8)`. -/
@[expose] noncomputable def smallBound (c y : ℝ) : ℝ≥0∞ :=
  ENNReal.ofReal (Real.exp (-((c - 20 / y ^ 2) / (1 + 4 / y ^ 3)) / 2)) + ENNReal.ofReal (8 / y ^ 2)

private theorem tendsto_smallBound (c : ℝ) :
    Tendsto (smallBound c) atTop (𝓝 (ENNReal.ofReal (Real.exp (-c / 2)))) := by
  have hp (a : ℝ) {k : ℕ} (hk : k ≠ 0) : Tendsto (fun y : ℝ ↦ a / y ^ k) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_pow_atTop hk)
  have h1 : Tendsto (fun y : ℝ ↦ (c - 20 / y ^ 2) / (1 + 4 / y ^ 3)) atTop (𝓝 c) := by
    have h := ((hp 20 two_ne_zero).const_sub c).div ((hp 4 three_ne_zero).const_add 1) (by simp)
    rw [sub_zero, add_zero, div_one] at h
    exact h
  have h2 := (ENNReal.tendsto_ofReal ((Real.continuous_exp.tendsto _).comp
    (h1.neg.div_const 2))).add (ENNReal.tendsto_ofReal (hp 8 two_ne_zero))
  rw [ENNReal.ofReal_zero, add_zero] at h2
  exact h2

private theorem measure_scale_small (p : Truth) (hn : 2 ≤ n) {c y : ℝ} (hc : 0 ≤ c) (hy : 2 ≤ y)
    (hyn : y ^ 4 = √n) (hl : n * p.1.1 ≤ y) :
    sampleLaw n p {x | ENNReal.ofReal c < stat Prod.snd n p x} ≤ smallBound c y := by
  have hn0 : 0 < n := by omega
  have hy0 : 0 < y := by linarith
  have hl0 : 0 < n * p.1.1 := mul_pos (by exact_mod_cast hn0) p.shape_pos
  have e : y / √n = 1 / y ^ 3 := by
    rw [← hyn]
    field_simp
  have hη : 1 / y ^ 3 ≤ 1 / 2 := by
    have : (2 : ℝ) ^ 3 ≤ y ^ 3 := by gcongr
    rw [div_le_div_iff₀ (by positivity) (by norm_num)]
    linarith
  have h1 := measure_far_shape p hn hy0
  rw [e] at h1
  have h2 := gamma_tail hl0 ((c - 20 / y ^ 2) / (1 + 4 / y ^ 3))
  have hm : MeasurableSet {r | (c - 20 / y ^ 2) / (1 + 4 / y ^ 3) < 2 * (n * p.1.1) * h r} :=
    measurableSet_lt measurable_const (by fun_prop)
  rw [← map_ratio p hn0, Measure.map_apply (by fun_prop) hm] at h2
  refine le_trans (measure_mono_ae ?_) ((measure_union_le _ _).trans (add_le_add h2 h1))
  filter_upwards [ae_sample p hn] with x hx (h3 : _ < _)
  by_cases h4 : 1 / y ^ 3 ≤ |p.1.1 / shape (logRatio x) - 1|
  · exact .inr h4
  left
  change _ < 2 * (n * p.1.1) * h (ratio p x)
  have h5 := (ENNReal.ofReal_lt_ofReal_iff_of_nonneg hc).mp
    (h3.trans_le (scale_small p hn0 hx.1 hx.2 hη (not_le.mp h4).le))
  rw [div_lt_iff₀ (by positivity)]
  have h6 : 20 * (n * p.1.1) * (1 / y ^ 3) ≤ 20 / y ^ 2 := by
    calc _ ≤ 20 * y * (1 / y ^ 3) := by gcongr
      _ = _ := by field_simp
  have e2 : 4 / y ^ 3 = 4 * (1 / y ^ 3) := by ring
  rw [e2]
  linarith

/-! ## Large `n α` -/

/-- The algebra of the quadratic bound. Here `t` and `y` are the two local coordinates. -/
private theorem scale_quad {N a m ζ v q t y s G H₁ H₂ : ℝ} (hN : 0 ≤ N) (ha : 0 < a)
    (hm1 : 1 / 2 < m) (hζ0 : 0 < ζ) (hζ : ζ ≤ 1 / 100) (hv : |v - 1| ≤ ζ)
    (hq : |q| ≤ 3 * ζ) (ht : t = a * q / (m + a)) (hs : s = 1 + t) (hy : y = (q - t) / s)
    (hG : G ≤ (m + 10 * ζ) * H₁) (hH₁ : H₁ ≤ t ^ 2 / (2 * (1 - 3 * ζ)))
    (hH₂ : H₂ ≤ y ^ 2 / (2 * (1 - 4 * ζ))) :
    2 * N * (G + a / v * s * H₂) ≤ (1 + 30 * ζ) * (N * (q ^ 2 * (m * a / (m + a)))) := by
  have hma : 0 < m + a := by linarith
  have hv0 : 0 < v := by linarith [(abs_le.mp hv).1]
  have htq : |t| ≤ 3 * ζ := by
    rw [ht, abs_div, abs_mul, abs_of_pos ha, abs_of_pos hma, div_le_iff₀ hma]
    nlinarith [abs_nonneg q]
  have hs0 : 1 - 3 * ζ ≤ s := by linarith [(abs_le.mp htq).1]
  have hs1 : 0 < s := by linarith
  have e : m * t ^ 2 + a * (q - t) ^ 2 = q ^ 2 * (m * a / (m + a)) := by
    rw [ht]
    field_simp
    ring
  have h1 : 2 * G ≤ (1 + 30 * ζ) * (m * t ^ 2) := by
    have h2 := hG.trans (mul_le_mul_of_nonneg_left hH₁ (by linarith))
    have h3 : (m + 10 * ζ) / (1 - 3 * ζ) ≤ (1 + 30 * ζ) * m := by
      rw [div_le_iff₀ (by linarith)]
      have h14 : 0 ≤ (m - 1 / 2) * (ζ * (27 - 90 * ζ)) :=
        mul_nonneg (by linarith) (mul_nonneg hζ0.le (by linarith))
      have h15 : 0 ≤ ζ * (7 / 2 - 45 * ζ) := mul_nonneg hζ0.le (by linarith)
      linarith
    have h4 := mul_le_mul_of_nonneg_right h3 (sq_nonneg t)
    calc 2 * G ≤ 2 * ((m + 10 * ζ) * (t ^ 2 / (2 * (1 - 3 * ζ)))) := by gcongr
      _ = (m + 10 * ζ) / (1 - 3 * ζ) * t ^ 2 := by field_simp
      _ ≤ _ := h4
      _ = _ := by ring
  have h5 : 2 * (a / v * s * H₂) ≤ (1 + 30 * ζ) * (a * (q - t) ^ 2) := by
    have h6 : 1 - 8 * ζ ≤ v * s * (1 - 4 * ζ) := by
      have h7 : 1 - ζ ≤ v := by linarith [(abs_le.mp hv).1]
      have h8 : (1 - ζ) * (1 - 3 * ζ) ≤ v * s := by gcongr; linarith
      have h9 := mul_le_mul_of_nonneg_right h8 (show 0 ≤ 1 - 4 * ζ by linarith)
      have h14 : 0 ≤ ζ ^ 2 * (19 - 12 * ζ) := mul_nonneg (sq_nonneg ζ) (by linarith)
      linarith
    have h10 : 0 < v * s * (1 - 4 * ζ) := by linarith
    have h11 : 1 / (v * s * (1 - 4 * ζ)) ≤ 1 + 30 * ζ := by
      rw [div_le_iff₀ h10]
      have h14 := mul_le_mul_of_nonneg_left h6 (show 0 ≤ 1 + 30 * ζ by linarith)
      have h15 : 0 ≤ ζ * (22 - 240 * ζ) := mul_nonneg hζ0.le (by linarith)
      linarith
    have h12 := mul_le_mul_of_nonneg_right h11 (show 0 ≤ a * (q - t) ^ 2 by positivity)
    calc 2 * (a / v * s * H₂) ≤ 2 * (a / v * s * (y ^ 2 / (2 * (1 - 4 * ζ)))) := by gcongr
      _ = 1 / (v * s * (1 - 4 * ζ)) * (a * (q - t) ^ 2) := by
        rw [hy]
        have : 1 - 4 * ζ ≠ 0 := by linarith
        field_simp
      _ ≤ _ := h12
  have h13 := mul_le_mul_of_nonneg_left (add_le_add h1 h5) hN
  calc _ = N * (2 * G + 2 * (a / v * s * H₂)) := by ring
    _ ≤ _ := h13
    _ = (1 + 30 * ζ) * (N * (m * t ^ 2 + a * (q - t) ^ 2)) := by ring
    _ = _ := by rw [e]

/-- The weight of the sample mean in the limit. -/
private noncomputable def wMean (p : Truth) : ℝ := √(curv p.1.1 / (curv p.1.1 + p.1.1))

/-- The weight of the shape statistic in the limit. -/
private noncomputable def wShape (p : Truth) : ℝ := √(p.1.1 / (curv p.1.1 + p.1.1))

private theorem weights_sq (p : Truth) : wMean p ^ 2 + wShape p ^ 2 = 1 := by
  have hα := p.shape_pos
  have hm := curv_pos hα
  rw [wMean, wShape, Real.sq_sqrt (by positivity), Real.sq_sqrt (by positivity)]
  field_simp

/-- The normalized sum against the comparison value. Here `R` stands for `√(n α) (r - 1)`, `A` and
`B` for the two terms of the shape part and `C` for `√n (v - 1)`. -/
private theorem close_alg {e g R A B C v μ M ζ : ℝ} (hM : 0 < M) (hζ0 : 0 < ζ) (he0 : 0 ≤ e)
    (he1 : e ≤ 1) (hg0 : 0 ≤ g) (hg1 : g ≤ 1) (hμ : 1 / 2 < μ) (hR : |R| ≤ M) (hv : |v - 1| ≤ ζ)
    (hA : |A - μ ^ 2 * C| ≤ 2 * ζ * M) (hB : |B| ≤ ζ) :
    |e * R + g * (A + B) / μ - (e * R * v + g * μ * C)| ≤ (5 * M + 2) * ζ := by
  have hμ0 : 0 < μ := by linarith
  have e1 : e * R + g * (A + B) / μ - (e * R * v + g * μ * C) =
      e * R * (1 - v) + g * ((A - μ ^ 2 * C) + B) / μ := by
    field_simp
    ring
  have h4 : |e * R * (1 - v)| ≤ M * ζ := by
    rw [abs_mul, abs_mul, abs_of_nonneg he0, abs_sub_comm 1 v]
    calc _ ≤ 1 * M * ζ := by gcongr
      _ = _ := by ring
  have h7 : |g * ((A - μ ^ 2 * C) + B) / μ| ≤ 2 * (2 * ζ * M + ζ) := by
    rw [abs_div, abs_mul, abs_of_nonneg hg0, abs_of_pos hμ0, div_le_iff₀ hμ0]
    have h8 := (abs_add_le (A - μ ^ 2 * C) B).trans (add_le_add hA hB)
    have h9 : 0 ≤ 2 * ζ * M + ζ := by positivity
    calc _ ≤ 1 * (2 * ζ * M + ζ) := by gcongr
      _ = 2 * (2 * ζ * M + ζ) * (1 / 2) := by ring
      _ ≤ _ := by gcongr
  rw [e1]
  refine (abs_add_le _ _).trans ?_
  linarith

/-- The statistic of the scale is at most its quadratic approximation, up to a relative error. The
bound uses the minimizer of the approximation as the shape. -/
private theorem stat_scale_quad (p : Truth) (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (hw : 0 < logRatio x) {ζ q : ℝ} (hζ0 : 0 < ζ) (hζ : ζ ≤ 1 / 100)
    (hv1 : |p.1.1 / shape (logRatio x) - 1| ≤ ζ)
    (hq : q = ratio p x * (p.1.1 / shape (logRatio x)) - 1) (hq3 : |q| ≤ 3 * ζ) :
    stat Prod.snd n p x ≤ ENNReal.ofReal
      ((1 + 30 * ζ) * (n * (q ^ 2 * (curv p.1.1 * p.1.1 / (curv p.1.1 + p.1.1))))) := by
  have hα := p.shape_pos
  have hn' : (0 : ℝ) ≤ n := Nat.cast_nonneg n
  have hS := shape_pos hw
  have hstat (s : ℝ) (hs : 0 < s) := stat_scale_le p hn hx hw hs
  have hm1 : 1 / 2 < curv p.1.1 := half_lt_curv hα
  have hma : 0 < curv p.1.1 + p.1.1 := by linarith
  have hlocal (t : ℝ) (hs1 : 0 < 1 + t)
      (h4 : |shape (logRatio x) / (shape (logRatio x) * (1 + t)) - 1| ≤ 4 * ζ) (y : ℝ)
      (hy : y ∈ uIcc (shape (logRatio x) * (1 + t)) (shape (logRatio x))) :
      curv y ≤ curv p.1.1 + 10 * ζ := by
    have h5 := abs_curv_sub_le_of_mem hS (mul_pos hS hs1) (by linarith) h4 (by rwa [uIcc_comm])
    have h6 := abs_curv_sub_le_of_mem hα hS (by linarith) hv1 (right_mem_uIcc (a := p.1.1))
    linarith [(abs_le.mp h5).2, (abs_le.mp h6).2]
  have hgap (t : ℝ) (hs1 : 0 < 1 + t) := prof_gap_le (C := curv p.1.1 + 10 * ζ) hw
    (mul_pos hS hs1)
  have hv2 : 0 < p.1.1 / shape (logRatio x) := div_pos hα hS
  have e2 : p.1.1 / (p.1.1 / shape (logRatio x)) = shape (logRatio x) := by field_simp
  generalize p.1.1 / shape (logRatio x) = v at *
  generalize curv p.1.1 = m at *
  generalize shape (logRatio x) = b at *
  generalize ratio p x = r at *
  generalize p.1.1 = a at *
  generalize prof (logRatio x) b = P at *
  have htq : |a * q / (m + a)| ≤ 3 * ζ := by
    rw [abs_div, abs_mul, abs_of_pos hα, abs_of_pos hma, div_le_iff₀ hma]
    nlinarith [abs_nonneg q]
  have hqt : |q - a * q / (m + a)| ≤ 3 * ζ := by
    have e : q - a * q / (m + a) = m * q / (m + a) := by field_simp; ring
    rw [e, abs_div, abs_mul, abs_of_pos (show 0 < m by linarith), abs_of_pos hma,
      div_le_iff₀ hma]
    nlinarith [abs_nonneg q]
  obtain ⟨t, ht⟩ : ∃ t, t = a * q / (m + a) := ⟨_, rfl⟩
  rw [← ht] at htq hqt
  have hs1 : 0 < 1 + t := by linarith [(abs_le.mp htq).1]
  have hy : |(q - t) / (1 + t)| ≤ 4 * ζ := by
    rw [abs_div, abs_of_pos hs1, div_le_iff₀ hs1]
    nlinarith [(abs_le.mp htq).1]
  have h4 : |b / (b * (1 + t)) - 1| ≤ 4 * ζ := by
    have e : b / (b * (1 + t)) - 1 = -t / (1 + t) := by field_simp; ring
    rw [e, abs_div, abs_neg, abs_of_pos hs1, div_le_iff₀ hs1]
    nlinarith [(abs_le.mp htq).1]
  have hG := hgap t hs1 (hlocal t hs1 h4)
  rw [mul_div_cancel_left₀ _ hS.ne'] at hG
  have hH₁ := (h_quadratic (by linarith) htq).2
  have hH₂ := (h_quadratic (by linarith) hy).2
  have e1 : 1 + (q - t) / (1 + t) = r * v / (1 + t) := by
    rw [hq]
    field_simp
    ring
  rw [e1] at hH₂
  have hfin := scale_quad hn' hα hm1 hζ0 hζ hv1 hq3 ht rfl rfl hG hH₁ hH₂
  rw [e2] at hfin
  exact (hstat (1 + t) hs1).trans (ENNReal.ofReal_le_ofReal hfin)

/-- For large `n α` the statistic of the scale is at most the square of a number close to the
normalized sum, up to a small error. -/
private theorem scale_compare (p : Truth) (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (hw : 0 < logRatio x) {M ζ : ℝ} (hM : 0 < M) (hζ : ζ ≤ 1 / 100)
    (hz1 : M / √n ≤ ζ) (hz2 : M / √(n * p.1.1) ≤ ζ)
    (h1 : |p.1.1 / shape (logRatio x) - 1| ≤ M / √n) (h2 : n * (p.1.1 * h (ratio p x)) ≤ M)
    (h3 : |ratio p x - 1| ≤ M / √(n * p.1.1)) :
    ∃ X : ℝ, |normalSum (wMean p) (wShape p) p x - X| ≤ (5 * M + 2) * ζ ∧
      stat Prod.snd n p x ≤ ENNReal.ofReal (X ^ 2 + 270 * M ^ 2 * ζ) := by
  have hα := p.shape_pos
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hl : 0 < n * p.1.1 := mul_pos hn' hα
  have hr := h_nonneg (ratio_pos p hn hx)
  have hs0 : 0 < √(n : ℝ) := Real.sqrt_pos.mpr hn'
  have hs2 : √(n : ℝ) ^ 2 = n := Real.sq_sqrt hn'.le
  have hL0 : 0 < √(n * p.1.1) := Real.sqrt_pos.mpr hl
  have hL2 : √(n * p.1.1) ^ 2 = n * p.1.1 := Real.sq_sqrt hl.le
  have hζ0 : 0 < ζ := (div_pos hM hs0).trans_le hz1
  have hv1 := h1.trans hz1
  have hr1 := h3.trans hz2
  have hlin := score_linear hα hw (by linarith) h1
  have hN := normalSum_eq (wMean p) (wShape p) hn p hx
  have hquad (q : ℝ) := stat_scale_quad p hn hx hw (q := q) hζ0 hζ hv1
  have hm1 : 1 / 2 < curv p.1.1 := half_lt_curv hα
  have hm2 : curv p.1.1 < 1 := curv_lt_one hα
  have hma : 0 < curv p.1.1 + p.1.1 := by linarith
  have he2 : wMean p ^ 2 = curv p.1.1 / (curv p.1.1 + p.1.1) := Real.sq_sqrt (by positivity)
  have hg2 : wShape p ^ 2 = p.1.1 / (curv p.1.1 + p.1.1) := Real.sq_sqrt (by positivity)
  have he0 : 0 ≤ wMean p := Real.sqrt_nonneg _
  have hg0 : 0 ≤ wShape p := Real.sqrt_nonneg _
  have hwsq := weights_sq p
  have he1 : wMean p ≤ 1 := by nlinarith
  have hg1 : wShape p ≤ 1 := by nlinarith
  have hsm0 : 1 / 2 < √(curv p.1.1) := by
    rw [Real.lt_sqrt (by norm_num)]
    linarith
  have hsm1 : √(curv p.1.1) ≤ 1 := Real.sqrt_le_one.mpr hm2.le
  have hsm2 : √(curv p.1.1) ^ 2 = curv p.1.1 := Real.sq_sqrt (by linarith)
  have hrel : wMean p * √(n * p.1.1) = wShape p * √(curv p.1.1) * √n := by
    refine (sq_eq_sq₀ (by positivity) (by positivity)).mp ?_
    rw [mul_pow, mul_pow, mul_pow, hL2, he2, hg2, hs2, hsm2]
    ring
  have hv2 : 0 < p.1.1 / shape (logRatio x) := div_pos hα (shape_pos hw)
  generalize normalSum (wMean p) (wShape p) p x = T at *
  generalize p.1.1 / shape (logRatio x) = v at *
  generalize √(curv p.1.1) = μ at *
  generalize curv p.1.1 = m at *
  generalize ratio p x = r at *
  generalize √(n * p.1.1) = L at *
  generalize wMean p = e at *
  generalize wShape p = g at *
  generalize p.1.1 = a at *
  generalize √(n : ℝ) = s at *
  generalize logRatio x = w at *
  have hv3 : v ≤ 2 := by linarith [(abs_le.mp hv1).2]
  have hst : |s * (v - 1)| ≤ M := by
    rw [le_div_iff₀ hs0] at h1
    rw [abs_mul, abs_of_pos hs0]
    linarith
  have hLr : |L * (r - 1)| ≤ M := by
    rw [le_div_iff₀ hL0] at h3
    rw [abs_mul, abs_of_pos hL0]
    linarith
  have hA : |s * (a * (w - scoreGap a)) - μ ^ 2 * (s * (v - 1))| ≤ 2 * ζ * M := by
    have e1 : s * (a * (w - scoreGap a)) - μ ^ 2 * (s * (v - 1)) =
        s * (a * (w - scoreGap a) - m * (v - 1)) := by rw [hsm2]; ring
    rw [e1, abs_mul, abs_of_pos hs0]
    calc _ ≤ s * (2 * (M / s) * |v - 1|) := by gcongr
      _ ≤ s * (2 * ζ * |v - 1|) := by gcongr
      _ = 2 * ζ * |s * (v - 1)| := by rw [abs_mul, abs_of_pos hs0]; ring
      _ ≤ _ := by gcongr
  have hB : |s * (a * h r)| ≤ ζ := by
    rw [abs_of_nonneg (by positivity)]
    refine le_trans ?_ hz1
    rw [le_div_iff₀ hs0]
    calc _ = s ^ 2 * (a * h r) := by ring
      _ ≤ M := by rw [hs2]; exact h2
  have hclose := close_alg hM hζ0 he0 he1 hg0 hg1 hsm0 hLr hv1 hA hB
  rw [← hN] at hclose
  refine ⟨_, hclose, ?_⟩
  have hqe : r * v - 1 = (r - 1) * v + (v - 1) := by ring
  have hq3 : |r * v - 1| ≤ 3 * ζ := by
    rw [hqe]
    refine (abs_add_le _ _).trans ?_
    rw [abs_mul, abs_of_pos hv2]
    have : |r - 1| * v ≤ ζ * 2 := by gcongr
    linarith
  have hXq : e * (L * (r - 1)) * v + g * μ * (s * (v - 1)) = g * μ * s * (r * v - 1) := by
    linear_combination ((r - 1) * v) * hrel
  have hX2 : (e * (L * (r - 1)) * v + g * μ * (s * (v - 1))) ^ 2 =
      n * ((r * v - 1) ^ 2 * (m * a / (m + a))) := by
    rw [hXq, mul_pow, mul_pow, mul_pow, hg2, hsm2, hs2]
    ring
  have hXM : |e * (L * (r - 1)) * v + g * μ * (s * (v - 1))| ≤ 3 * M := by
    have h4 : |e * (L * (r - 1)) * v| ≤ 2 * M := by
      rw [abs_mul, abs_mul, abs_of_nonneg he0, abs_of_pos hv2]
      calc _ ≤ 1 * M * 2 := by gcongr
        _ = _ := by ring
    have h5 : |g * μ * (s * (v - 1))| ≤ M := by
      rw [abs_mul, abs_mul, abs_of_nonneg hg0, abs_of_pos (show 0 < μ by linarith)]
      calc _ ≤ 1 * 1 * M := by gcongr
        _ = _ := by ring
    exact (abs_add_le _ _).trans (by linarith)
  refine (hquad _ rfl hq3).trans (ENNReal.ofReal_le_ofReal ?_)
  rw [← hX2]
  generalize e * (L * (r - 1)) * v + g * μ * (s * (v - 1)) = X at hXM ⊢
  have h9 : X ^ 2 ≤ 9 * M ^ 2 := by
    rw [← sq_abs]
    calc |X| ^ 2 ≤ (3 * M) ^ 2 := by gcongr
      _ = _ := by ring
  have h10 := mul_le_mul_of_nonneg_left h9 hζ0.le
  linarith

/-- Chebyshev for the sample mean. -/
private theorem measure_far_ratio (p : Truth) (hn : 0 < n) {M : ℝ} (hM : 0 < M) :
    sampleLaw n p {x | M / √(n * p.1.1) ≤ |ratio p x - 1|} ≤ ENNReal.ofReal (1 / M ^ 2) := by
  have hl : 0 < n * p.1.1 := mul_pos (by exact_mod_cast hn) p.shape_pos
  have := isProbabilityMeasure_gammaMeasure hl hl
  have h1 := meas_ge_le_variance_div_sq (TauCeti.Probability.memLp_id_gammaMeasure hl hl)
    (div_pos hM (Real.sqrt_pos.mpr hl))
  have h2 : (∫ y, id y ∂gammaMeasure (n * p.1.1) (n * p.1.1)) = 1 := by
    simp only [id]
    rw [TauCeti.Probability.integral_id_gammaMeasure hl hl, div_self hl.ne']
  rw [h2, TauCeti.Probability.variance_id_gammaMeasure hl hl, div_pow, Real.sq_sqrt hl.le] at h1
  have hm : MeasurableSet {y : ℝ | M / √(n * p.1.1) ≤ |id y - 1|} :=
    measurableSet_le measurable_const (by fun_prop)
  rw [← map_ratio p hn, Measure.map_apply (by fun_prop) hm] at h1
  refine h1.trans_eq ?_
  congr 1
  generalize (n : ℝ) * p.1.1 = l at hl ⊢
  field_simp

/-- The upper bound for the tail along truths with `n α → ∞`. -/
private theorem limsup_scale_large {p : ℕ → Truth}
    (hp : Tendsto (fun n : ℕ ↦ n * (p n).1.1) atTop atTop) {c : ℝ} (hc : 0 ≤ c) :
    limsup (fun n ↦ sampleLaw n (p n) {x | ENNReal.ofReal c < stat Prod.snd n (p n) x}) atTop ≤
      ENNReal.ofReal (Real.exp (-c / 2)) := by
  have hT := tendsto_normalSum (p := p) (e := fun n ↦ wMean (p n)) (g := fun n ↦ wShape (p n))
    (fun n ↦ weights_sq (p n)) (by
      refine squeeze_zero' ?_ ?_ (tendsto_inv_atTop_zero.comp hp)
      · filter_upwards with n
        have := (p n).shape_pos
        positivity
      · filter_upwards with n
        have h1 := (p n).shape_pos
        have h2 := weights_sq (p n)
        simp only [Function.comp_apply]
        rw [div_eq_mul_inv]
        refine mul_le_of_le_one_left (by positivity) ?_
        nlinarith [sq_nonneg (wShape (p n))])
  have htail : gaussianReal 0 1 {t | √c < |t|} ≤ ENNReal.ofReal (Real.exp (-c / 2)) := by
    have := gaussian_abs_tail (Real.sqrt_nonneg c)
    rwa [Real.sq_sqrt hc] at this
  have herr : Tendsto (fun M : ℝ ↦ truncError M + ENNReal.ofReal (1 / M ^ 2)) atTop (𝓝 0) := by
    have h1 : Tendsto (fun M : ℝ ↦ 1 / M ^ 2) atTop (𝓝 0) :=
      tendsto_const_nhds.div_atTop (tendsto_pow_atTop two_ne_zero)
    simpa using tendsto_truncError.add (ENNReal.tendsto_ofReal h1)
  refine (limsup_le_of_approx herr fun M hM ↦ ?_).trans htail
  let ζ : ℕ → ℝ := fun n ↦ M / √(n : ℝ) + M / √(n * (p n).1.1)
  have hζ : Tendsto ζ atTop (𝓝 0) := by
    have h1 : Tendsto (fun n : ℕ ↦ M / √(n : ℝ)) atTop (𝓝 0) :=
      tendsto_const_nhds.div_atTop (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
    have h2 : Tendsto (fun n : ℕ ↦ M / √(n * (p n).1.1)) atTop (𝓝 0) :=
      tendsto_const_nhds.div_atTop (Real.tendsto_sqrt_atTop.comp hp)
    have h0 := h1.add h2
    rw [add_zero] at h0
    exact h0
  have hs : Tendsto (fun n ↦ √(c - 270 * M ^ 2 * ζ n) - (5 * M + 3) * ζ n) atTop (𝓝 √c) := by
    have h0 := (hζ.const_mul (270 * M ^ 2)).const_sub c
    rw [mul_zero, sub_zero] at h0
    have h1 := ((Real.continuous_sqrt.tendsto _).comp h0).sub (hζ.const_mul (5 * M + 3))
    rw [mul_zero, sub_zero] at h1
    exact h1
  refine ⟨_, tendsto_measure_lt_abs hT hs, ?_⟩
  filter_upwards [hζ.eventually_le_const (show (0 : ℝ) < 1 / 100 by norm_num),
    eventually_ge_atTop 2] with n hζn hn
  have hn0 : 0 < n := by omega
  have hz1 : M / √(n : ℝ) ≤ ζ n := le_add_of_nonneg_right (by positivity)
  have hz2 : M / √(n * (p n).1.1) ≤ ζ n := le_add_of_nonneg_left (by positivity)
  have hz0 : 0 < ζ n :=
    (div_pos hM (Real.sqrt_pos.mpr (by exact_mod_cast hn0))).trans_le hz1
  have hmain := measure_le_add_trunc (p n) hn hM
    (A := {x | ENNReal.ofReal c < stat Prod.snd n (p n) x})
    (B := {x | √(c - 270 * M ^ 2 * ζ n) - (5 * M + 3) * ζ n <
      |normalSum (wMean (p n)) (wShape (p n)) (p n) x|} ∪
        {x | M / √(n * (p n).1.1) ≤ |ratio (p n) x - 1|}) fun x hx hw h2 h3 h4 ↦ ?_
  · refine hmain.trans ?_
    rw [add_comm (truncError M), ← add_assoc]
    gcongr
    exact (measure_union_le _ _).trans (add_le_add le_rfl (measure_far_ratio (p n) hn0 hM))
  by_cases h5 : M / √(n * (p n).1.1) ≤ |ratio (p n) x - 1|
  · exact .inr h5
  left
  obtain ⟨X, h6, h7⟩ := scale_compare (p n) hn0 hx hw hM hζn hz1 hz2 h2 h3 (not_le.mp h5).le
  have h8 := (ENNReal.ofReal_lt_ofReal_iff_of_nonneg hc).mp (lt_of_lt_of_le h4 h7)
  change _ < |_|
  have h9 : √(c - 270 * M ^ 2 * ζ n) ≤ |X| := by
    refine Real.sqrt_le_iff.mpr ⟨abs_nonneg X, ?_⟩
    rw [sq_abs]
    linarith
  have h10 := abs_sub_abs_le_abs_sub X (normalSum (wMean (p n)) (wShape (p n)) (p n) x)
  rw [abs_sub_comm X] at h10
  linarith

/-! ## The cutoff -/

private theorem level_eq : ENNReal.ofReal (Real.exp (-(2 * Real.log 20) / 2)) = 20⁻¹ := by
  rw [show -(2 * Real.log 20) / 2 = -Real.log 20 by ring, Real.exp_neg,
    Real.exp_log (by norm_num), ENNReal.ofReal_inv_of_pos (by norm_num)]
  norm_num

/-- The cutoff `2 log 20 = 5.99` for the scale is uniformly valid at level `0.05`. -/
theorem valid_scale : Valid sampleLaw (stat Prod.snd) 20⁻¹
    (ENNReal.ofReal (2 * Real.log 20)) := by
  have hc : 0 ≤ 2 * Real.log 20 := by
    have := Real.log_nonneg (show (1 : ℝ) ≤ 20 by norm_num)
    positivity
  refine valid_iff_forall_seq.mpr fun p ↦ ?_
  -- Split at `n α = y` with `y ^ 4 = √n`.
  let y : ℕ → ℝ := fun n ↦ √√√(n : ℝ)
  have hy : Tendsto y atTop atTop := Real.tendsto_sqrt_atTop.comp
    (Real.tendsto_sqrt_atTop.comp (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop))
  have hy4 (n : ℕ) : y n ^ 4 = √(n : ℝ) := by
    change √√√(n : ℝ) ^ 4 = _
    rw [show √√√(n : ℝ) ^ 4 = (√√√(n : ℝ) ^ 2) ^ 2 by ring, Real.sq_sqrt (Real.sqrt_nonneg _),
      Real.sq_sqrt (Real.sqrt_nonneg _)]
  let one : Truth := ⟨(1, 1), one_pos, one_pos⟩
  classical
  let p' : ℕ → Truth := fun n ↦ if n * (p n).1.1 ≤ y n then one else p n
  have hp' : Tendsto (fun n : ℕ ↦ n * (p' n).1.1) atTop atTop := by
    refine tendsto_atTop_mono (f := fun n : ℕ ↦ min (n : ℝ) (y n)) (fun n ↦ ?_)
      (tendsto_atTop.mpr fun B ↦ by
        filter_upwards [tendsto_natCast_atTop_atTop.eventually_ge_atTop B,
          hy.eventually_ge_atTop B] with n h1 h2 using le_min h1 h2)
    by_cases h : n * (p n).1.1 ≤ y n
    · simp only [p', ite_eq_left h, one, mul_one]
      exact min_le_left _ _
    · simp only [p', ite_eq_right h]
      exact (min_le_right _ _).trans (not_le.mp h).le
  have h1 := limsup_scale_large hp' hc
  have h2 := (tendsto_smallBound (2 * Real.log 20)).comp hy
  rw [level_eq] at h1 h2
  refine le_of_forall_gt_imp_ge_of_dense fun β hβ ↦ limsup_le_of_le (by isBoundedDefault) ?_
  filter_upwards [eventually_lt_of_limsup_lt (h1.trans_lt hβ), h2.eventually_lt_const hβ,
    eventually_ge_atTop 2, hy.eventually_ge_atTop 2] with n h3 h4 hn hyn
  by_cases h : n * (p n).1.1 ≤ y n
  · exact (measure_scale_small (p n) hn hc hyn (hy4 n) h).trans h4.le
  · have h5 : p' n = p n := ite_eq_right h
    rw [h5] at h3
    exact h3.le

/-- A lower bound for the statistic of the scale. It is useful if the sample mean is far below the
true mean. -/
private theorem le_stat_scale (p : Truth) (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (hw : 0 < logRatio x) {B : ℝ} (hB : 0 ≤ B)
    (h1 : B ≤ 2 * n * shape (logRatio x) *
      -Real.log (ratio p x * (p.1.1 / shape (logRatio x)))) :
    ENNReal.ofReal (n * Real.log (1 + B / n) - 2 * n * shape (logRatio x)) ≤
      stat Prod.snd n p x := by
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hs := shape_pos hw
  have hα := p.shape_pos
  have hr := ratio_pos p hn hx
  refine le_stat _ p hn hx hw fun q hq hφ ↦ ?_
  have hq1 : 0 < q.1 := hq.1
  have h2 := half_h_le_prof_gap hw hq1
  have hφ' : q.2 = p.1.2 := hφ
  have hθ := p.scale_pos
  set a := shape (logRatio x) with ha
  set ρ := ratio p x * (p.1.1 / a) with hρ
  have hρ0 : 0 < ρ := mul_pos hr (div_pos hα hs)
  set u := q.1 / a with hu
  have hu0 : 0 < u := div_pos hq1 hs
  have e1 : q.1 = u * a := by rw [hu, div_mul_cancel₀ _ hs.ne']
  have e2 : avg x / (q.1 * q.2) = ρ / u := by
    rw [hφ', hρ, hu, ratio]
    field_simp
  rw [loss, e2, ← ha]
  have e3 : u * h (ρ / u) = ρ - u - u * Real.log ρ + u * Real.log u := by
    rw [h, Real.log_div hρ0.ne' hu0.ne']
    field_simp
    ring
  have e4 : q.1 * h (ρ / u) = a * (ρ - u - u * Real.log ρ + u * Real.log u) := by
    rw [e1, ← e3]
    ring
  rw [e4]
  have h3 : 0 < 1 + B / n := by positivity
  have h4 := mul_nonneg hn'.le (h_nonneg (mul_pos hu0 h3))
  rw [h, Real.log_mul hu0.ne' h3.ne'] at h4
  have e5 : (n : ℝ) * (u * (1 + B / n) - 1 - (Real.log u + Real.log (1 + B / n))) =
      n * (u - 1 - Real.log u) + u * B - n * Real.log (1 + B / n) := by
    field_simp
    ring
  rw [e5] at h4
  have h5 : u - 1 ≤ u * Real.log u := by
    have := Real.one_sub_inv_le_log_of_pos hu0
    have h6 := mul_le_mul_of_nonneg_left this hu0.le
    rwa [mul_sub, mul_one, mul_inv_cancel₀ hu0.ne'] at h6
  have h6 := mul_le_mul_of_nonneg_left h1 hu0.le
  have h7 := mul_le_mul_of_nonneg_left h2 hn'.le
  rw [h] at h7
  have h8 : 0 ≤ 2 * n * a := by positivity
  have h9 : 2 * n * a * (u * -Real.log ρ - 1) ≤
      2 * n * a * (ρ - u - u * Real.log ρ + u * Real.log u) := by
    gcongr
    linarith
  nlinarith

/-- No cutoff below `2 log 20` is uniformly valid for the scale. -/
theorem not_valid_scale {c : ℝ≥0∞} (hc : c < ENNReal.ofReal (2 * Real.log 20)) :
    ¬ Valid sampleLaw (stat Prod.snd) 20⁻¹ c := by
  have hc' := (hc.trans ENNReal.ofReal_lt_top).ne
  have h1 : c.toReal < 2 * Real.log 20 := (ENNReal.lt_ofReal_iff_toReal_lt hc').mp hc
  have hc0 := ENNReal.toReal_nonneg (a := c)
  obtain ⟨b, hcb, hbc⟩ := exists_between h1
  obtain ⟨c', hbc', hc2⟩ := exists_between hbc
  have hb0 : 0 < b := hc0.trans_lt hcb
  have hc'0 : 0 < c' := hb0.trans hbc'
  set η := min (1 / 2) (c' / b - 1) with hηdef
  have hη : 0 < η := lt_min (by norm_num) (by rw [sub_pos, one_lt_div hb0]; exact hbc')
  have hη1 : η ≤ 1 / 2 := min_le_left _ _
  have hη2 : b * (1 + η) ≤ c' := by
    have h2 : 1 + η ≤ c' / b := by linarith [min_le_right (1 / 2) (c' / b - 1)]
    rwa [le_div_iff₀ hb0, mul_comm] at h2
  have hlev : (20⁻¹ : ℝ≥0∞) < ENNReal.ofReal (Real.exp (-c' / 2)) := by
    rw [← level_eq, ENNReal.ofReal_lt_ofReal_iff (Real.exp_pos _), Real.exp_lt_exp]
    linarith
  obtain ⟨β, hβ, hβ'⟩ := exists_between hlev
  have hlim : Tendsto (fun n : ℕ ↦ (n : ℝ) * Real.log (1 + b / n) -
      4 * (n * (cornerTruth n).1.1)) atTop (𝓝 b) := by
    have h2 := (Real.tendsto_mul_log_one_add_div_atTop b).comp tendsto_natCast_atTop_atTop
    simpa using h2.sub (tendsto_cornerTruth.const_mul 4)
  refine not_valid_of_eventually cornerTruth hβ ?_
  filter_upwards [eventually_lt_corner_ratio tendsto_cornerTruth hc'0.le hη hβ',
    hlim.eventually_const_lt hcb, eventually_ge_atTop 2] with n h2 h3 hn
  refine h2.le.trans (measure_mono_ae ?_)
  filter_upwards [ae_sample (cornerTruth n) hn] with x hx hxs
  obtain ⟨h4, h5⟩ := hxs
  have hn' : (0 : ℝ) < n := by exact_mod_cast (show 0 < n by omega)
  have hs := shape_pos hx.2
  have hα := (cornerTruth n).shape_pos
  have hr := ratio_pos (cornerTruth n) (by omega) hx.1
  have h6 := Real.log_le_log h4.1 h4.2
  rw [Real.log_exp] at h6
  set α := (cornerTruth n).1.1
  set a := shape (logRatio x) with ha
  have hv0 : 0 < α / a := div_pos hα hs
  obtain ⟨hv1, hv2⟩ := abs_lt.mp h5
  have h7 := Real.log_le_sub_one_of_pos hv0
  have h8 : c' / (2 * (n * α)) ≤ -Real.log (ratio (cornerTruth n) x * (α / a)) := by
    rw [Real.log_mul hr.ne' hv0.ne']
    linarith
  have h9 : b ≤ 2 * n * a * -Real.log (ratio (cornerTruth n) x * (α / a)) := by
    refine le_trans ?_ (mul_le_mul_of_nonneg_left h8 (by positivity))
    have e : 2 * n * a * (c' / (2 * (n * α))) = c' / (α / a) := by field_simp
    rw [e, le_div_iff₀ hv0]
    refine le_trans ?_ hη2
    gcongr
    linarith
  have h10 : 2 * n * a ≤ 4 * (n * α) := by
    have h11 : 1 / 2 ≤ α / a := by linarith
    rw [le_div_iff₀ hs] at h11
    nlinarith
  refine lt_of_lt_of_le ?_ (le_stat_scale (cornerTruth n) (by omega) hx.1 hx.2 hb0.le h9)
  rw [← ENNReal.ofReal_toReal hc', ENNReal.ofReal_lt_ofReal_iff_of_nonneg hc0]
  linarith

/-- **The sharp uniform cutoff for the scale.** With shape and scale both unknown, the smallest
cutoff for the likelihood ratio statistic of the scale that is valid at level `0.05` uniformly over
all truths is `2 log 20`, the `0.95` quantile of `χ²₂`. -/
theorem cStar_scale : cStar sampleLaw (stat Prod.snd) 20⁻¹ =
    ENNReal.ofReal (2 * Real.log 20) :=
  cStar_eq_of_valid (aemeasurable_stat _) valid_scale fun _ ↦ not_valid_scale

end GammaCorner

end Asymptotics.Uniform

end
