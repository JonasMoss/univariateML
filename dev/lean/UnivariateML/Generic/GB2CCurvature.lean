module

public import Mathlib.Analysis.SpecialFunctions.ExpDeriv
public import Mathlib.Analysis.Convex.Deriv
public import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
public import Mathlib.MeasureTheory.Integral.DominatedConvergence

import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform comparison of the GB2 modal curvature factor -/

@[expose] public section

open Real Filter Set MeasureTheory
open scoped Topology

namespace UnivariateML.GB2CCurvature

/-- For either endpoint of the shape-ratio interval and all ratios between
them, the dimensionless curvature factor is uniformly positive and bounded
on each bounded interval of scaled distances from the mode. -/
theorem curvature_factor_bounds {r t R : ℝ} (hr : 0 ≤ r) (hr' : r ≤ 1)
    (ht : |t| ≤ R) :
    exp (-3 * R) ≤ exp t / (1 - r + r * exp t) ^ 2 ∧
      exp t / (1 - r + r * exp t) ^ 2 ≤ exp (3 * R) := by
  have hR := (abs_nonneg t).trans ht
  have hl : exp (-R) ≤ exp t := exp_le_exp.mpr ((abs_le.mp ht).1)
  have hu : exp t ≤ exp R := exp_le_exp.mpr ((le_abs_self t).trans ht)
  have hl₁ : exp (-R) ≤ 1 := by
    rw [← exp_zero]
    exact exp_le_exp.mpr (neg_nonpos.mpr hR)
  have hu₁ : 1 ≤ exp R := by
    rw [← exp_zero]
    exact exp_le_exp.mpr hR
  let d := 1 - r + r * exp t
  have h₁ : exp (-R) ≤ d := by
    dsimp [d]
    nlinarith only [mul_nonneg (sub_nonneg.mpr hr') (sub_nonneg.mpr hl₁),
      mul_nonneg hr (sub_nonneg.mpr hl)]
  have h₂ : d ≤ exp R := by
    dsimp [d]
    nlinarith only [mul_nonneg (sub_nonneg.mpr hr') (sub_nonneg.mpr hu₁),
      mul_nonneg hr (sub_nonneg.mpr hu)]
  have hd : 0 < d := (exp_pos _).trans_le h₁
  change exp (-3 * R) ≤ exp t / d ^ 2 ∧ exp t / d ^ 2 ≤ exp (3 * R)
  constructor
  · apply (le_div_iff₀ (sq_pos_of_pos hd)).mpr
    calc
      exp (-3 * R) * d ^ 2 ≤ exp (-3 * R) * exp R ^ 2 :=
        mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hd.le h₂ 2) (exp_pos _).le
      _ = exp (-R) := by rw [pow_two, ← exp_add, ← exp_add]; congr 1; ring
      _ ≤ exp t := hl
  · apply (div_le_iff₀ (sq_pos_of_pos hd)).mpr
    calc
      exp t ≤ exp R := hu
      _ = exp (3 * R) * exp (-R) ^ 2 := by
        rw [pow_two, ← exp_add, ← exp_add]
        congr 1; ring
      _ ≤ exp (3 * R) * d ^ 2 :=
        mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (exp_pos _).le h₁ 2) (exp_pos _).le

/-- In the finite-power modal chart, the derivative of the potential
slope is the modal curvature times the dimensionless factor. -/
theorem potential_slope_deriv {a C r d : ℝ} (ha : 0 < a)
    (hr : 0 ≤ r) (hr' : r ≤ 1) :
    HasDerivAt (fun x : ℝ ↦ C * ((exp (a * x) - 1) / a) /
        (1 - r + r * exp (a * x)))
      (C * (exp (a * d) / (1 - r + r * exp (a * d)) ^ 2)) d := by
  have he := ((hasDerivAt_id d).const_mul a).exp
  have hden : 0 < 1 - r + r * exp (a * d) := by
    rcases eq_or_lt_of_le hr' with h | h
    · simp [h, exp_pos]
    · exact add_pos_of_pos_of_nonneg (sub_pos.mpr h) (mul_nonneg hr (exp_pos _).le)
  have h := ((he.sub_const 1).div_const a |>.const_mul C).div
    ((he.const_mul r).const_add (1 - r)) hden.ne'
  convert h using 1
  · funext x
    simp only [Pi.div_apply, id_eq]
  · simp only [id_eq, mul_one]
    field_simp [ha.ne', hden.ne']
    ring

/-- At positive distance from the mode, the reciprocal slope is written
in terms of the two reciprocal tail rates and a decaying exponential. -/
theorem inverse_slope_eq {a A D d : ℝ} (ha : 0 < a) (hA : 0 < A)
    (hD : 0 < D) (hd : 0 < d) :
    (A * D * (exp (a * d) - 1) / (D + A * exp (a * d)))⁻¹ =
      (D⁻¹ + exp (-(a * d)) / A) / (1 - exp (-(a * d))) := by
  have h₁ : 1 < exp (a * d) := by
    rw [← exp_zero]
    exact exp_lt_exp.mpr (mul_pos ha hd)
  rw [exp_neg]
  have h₂ : 0 < 1 - (exp (a * d))⁻¹ :=
    sub_pos.mpr (inv_lt_one_of_one_lt₀ h₁)
  field_simp [hA.ne', hD.ne', (exp_pos (a * d)).ne', (sub_pos.mpr h₁).ne',
    h₂.ne', (add_pos hD (mul_pos hA (exp_pos (a * d)))).ne']
  ring

/-- Large power makes the reciprocal slope on the right converge to the
limiting reciprocal right rate, including zero for an infinite rate. -/
theorem inverse_slope_large_power {ι : Type*} {l : Filter ι} {a A D : ι → ℝ}
    {d u v : ℝ} (hd : 0 < d) (ha : Tendsto a l atTop)
    (hA₀ : ∀ᶠ j in l, 0 < A j) (hD₀ : ∀ᶠ j in l, 0 < D j)
    (hA : Tendsto (fun j ↦ (A j)⁻¹) l (𝓝 u))
    (hD : Tendsto (fun j ↦ (D j)⁻¹) l (𝓝 v)) :
    Tendsto (fun j ↦
      (A j * D j * (exp (a j * d) - 1) / (D j + A j * exp (a j * d)))⁻¹)
      l (𝓝 v) := by
  have ht : Tendsto (fun j ↦ exp (-(a j * d))) l (𝓝 0) :=
    tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp (ha.atTop_mul_const hd))
  have h := (hD.add (ht.mul hA)).div (ht.const_sub 1) (by norm_num)
  simp only [zero_mul, add_zero, sub_zero, div_one] at h
  apply h.congr'
  filter_upwards [ha.eventually (eventually_gt_atTop 0), hA₀, hD₀] with j haj hAj hDj
  rw [inverse_slope_eq haj hAj hDj hd, div_eq_mul_inv (exp _) (A j)]
  rfl

/-- Convexity converts outward slopes to two-sided bounds on the
potential. A slope at half the distance suffices to force divergence,
and a slope at an arbitrarily small positive distance gives the lower
linear envelope when the right rate has a finite limit. -/
theorem potential_secant_bounds {U : ℝ → ℝ} {δ d sδ sd : ℝ}
    (hU : ConvexOn ℝ univ U) (hU₀ : U 0 = 0) (hmin : 0 ≤ U δ)
    (hδ : 0 < δ) (hδd : δ < d) (hsδ : HasDerivAt U sδ δ)
    (hsd : HasDerivAt U sd d) :
    (d - δ) * sδ ≤ U d ∧ U d ≤ d * sd := by
  have hd : 0 < d := hδ.trans hδd
  have hlo := hU.le_slope_of_hasDerivAt (mem_univ δ) (mem_univ d) hδd hsδ
  rw [slope_def_field] at hlo
  have hup := hU.slope_le_of_hasDerivAt (mem_univ 0) (mem_univ d) hd hsd
  rw [slope_def_field, hU₀, sub_zero, sub_zero] at hup
  exact ⟨(mul_comm _ _).le.trans
    (((le_div_iff₀ (sub_pos.mpr hδd)).mp hlo).trans (sub_le_self _ hmin)),
    ((div_le_iff₀ hd).mp hup).trans_eq (mul_comm _ _)⟩

/-- Convergence of the outward slopes to a positive finite rate at
every positive distance yields a linear potential on that side. -/
theorem potential_finite_rate {ι : Type*} {l : Filter ι} {U s : ι → ℝ → ℝ}
    {d D : ℝ} (hd : 0 < d) (hD : 0 < D)
    (hconv : ∀ᶠ j in l, ConvexOn ℝ univ (U j) ∧ U j 0 = 0 ∧ ∀ x, 0 ≤ U j x)
    (hderiv : ∀ x > 0, ∀ᶠ j in l, HasDerivAt (U j) (s j x) x)
    (hlim : ∀ x > 0, Tendsto (fun j ↦ s j x) l (𝓝 D)) :
    Tendsto (fun j ↦ U j d) l (𝓝 (d * D)) := by
  apply tendsto_order.2
  constructor
  · intro b hb
    let δ := min (d / 2) ((d * D - b) / (2 * D))
    have hδ : 0 < δ := lt_min (half_pos hd) (div_pos (sub_pos.mpr hb) (by positivity))
    have hδd : δ < d := (min_le_left _ _).trans_lt (half_lt_self hd)
    have hδD : δ * (2 * D) ≤ d * D - b :=
      (le_div_iff₀ (mul_pos (by norm_num) hD)).mp (min_le_right _ _)
    have hgap : b < (d - δ) * D := by nlinarith only [hδD, hb]
    have he := ((hlim δ hδ).const_mul (d - δ)).eventually (Ioi_mem_nhds hgap)
    filter_upwards [hconv, hderiv δ hδ, hderiv d hd, he] with j hj hsδ hsd ht
    exact ht.trans_le (potential_secant_bounds hj.1 hj.2.1 (hj.2.2 δ) hδ hδd hsδ hsd).1
  · intro b hb
    have he := ((hlim d hd).const_mul d).eventually (Iio_mem_nhds hb)
    filter_upwards [hconv, hderiv (d / 2) (half_pos hd), hderiv d hd, he]
      with j hj hsδ hsd ht
    exact (potential_secant_bounds hj.1 hj.2.1 (hj.2.2 _) (half_pos hd)
      (half_lt_self hd) hsδ hsd).2.trans_lt ht

/-- An infinite limiting outward rate makes the potential diverge at
every positive distance on that side. -/
theorem potential_infinite_rate {ι : Type*} {l : Filter ι} {U s : ι → ℝ → ℝ}
    {d : ℝ} (hd : 0 < d)
    (hconv : ∀ᶠ j in l, ConvexOn ℝ univ (U j) ∧ U j 0 = 0 ∧ ∀ x, 0 ≤ U j x)
    (hderiv : ∀ x > 0, ∀ᶠ j in l, HasDerivAt (U j) (s j x) x)
    (hlim : Tendsto (fun j ↦ s j (d / 2)) l atTop) :
    Tendsto (fun j ↦ U j d) l atTop := by
  have hδd : d / 2 < d := half_lt_self hd
  apply tendsto_atTop_mono' _ _ (hlim.const_mul_atTop (sub_pos.mpr hδd))
  filter_upwards [hconv, hderiv (d / 2) (half_pos hd), hderiv d hd]
    with j hj hsδ hsd
  exact (potential_secant_bounds hj.1 hj.2.1 (hj.2.2 _) (half_pos hd) hδd hsδ hsd).1

/-- In the vanishing-power chart, the full modal slope tends to the
normal slope, even if the beta-shape ratio tends to an endpoint. -/
theorem normal_seam_slope {ι : Type*} {l : Filter ι} {a C r : ι → ℝ}
    {C₀ r₀ d : ℝ} (ha : Tendsto a l (𝓝 0))
    (ha₀ : ∀ᶠ j in l, 0 < a j) (hC : Tendsto C l (𝓝 C₀))
    (hr : Tendsto r l (𝓝 r₀)) :
    Tendsto (fun j ↦ C j * ((exp (a j * d) - 1) / a j) /
      (1 - r j + r j * exp (a j * d))) l (𝓝 (C₀ * d)) := by
  have hderiv : HasDerivAt (fun t : ℝ ↦ exp (t * d)) d 0 := by
    simpa using (((hasDerivAt_id (0 : ℝ)).mul_const d).exp)
  have hs : Tendsto (fun t : ℝ ↦ (exp (t * d) - 1) / t) (𝓝[≠] 0) (𝓝 d) := by
    simpa [div_eq_mul_inv, mul_comm] using hderiv.tendsto_slope_zero
  have ha' : Tendsto a l (𝓝[≠] 0) :=
    tendsto_nhdsWithin_iff.mpr ⟨ha, ha₀.mono fun _ h ↦ h.ne'⟩
  have hx := (ha.mul_const d).rexp
  rw [zero_mul, exp_zero] at hx
  have hn := (hr.const_sub 1).add (hr.mul hx)
  rw [mul_one, sub_add_cancel] at hn
  have ht := (hC.mul (hs.comp ha')).div hn one_ne_zero
  rw [div_one] at ht
  apply ht.congr
  intro j
  rfl

/-- At positive finite power, the left ratio endpoint gives the slope
of the right-oriented log transformed-gamma potential. -/
theorem gamma_seam_slope {ι : Type*} {l : Filter ι} {a C r : ι → ℝ}
    {a₀ C₀ d : ℝ} (ha₀ : 0 < a₀) (ha : Tendsto a l (𝓝 a₀))
    (hC : Tendsto C l (𝓝 C₀)) (hr : Tendsto r l (𝓝 0)) :
    Tendsto (fun j ↦ C j * ((exp (a j * d) - 1) / a j) /
      (1 - r j + r j * exp (a j * d))) l
      (𝓝 (C₀ * ((exp (a₀ * d) - 1) / a₀))) := by
  have hx := (ha.mul_const d).rexp
  have hn := (hr.const_sub 1).add (hr.mul hx)
  rw [zero_mul, add_zero, sub_zero] at hn
  have ht := (hC.mul ((hx.sub_const 1).div ha ha₀.ne')).div hn one_ne_zero
  rw [div_one] at ht
  apply ht.congr
  intro j
  rfl

private theorem convex_tail_lower {F : ℝ → ℝ} {δ x : ℝ}
    (hF : ConvexOn ℝ univ F) (hF₀ : F 0 = 0) (hl : δ ≤ F (-1)) (hr : δ ≤ F 1)
    (hx : 1 ≤ |x|) :
    δ * |x| ≤ F x := by
  have hpos : 0 < |x| := zero_lt_one.trans_le hx
  let b := |x|⁻¹
  have hb : 0 ≤ b := (inv_pos.mpr hpos).le
  have hb₁ : b ≤ 1 := (inv_le_one₀ hpos).mpr hx
  have hconv := hF.2 (mem_univ (0 : ℝ)) (mem_univ x) (sub_nonneg.mpr hb₁) hb
    (show 1 - b + b = 1 by ring)
  simp only [smul_eq_mul, hF₀, mul_zero, zero_add] at hconv
  have hsign : δ ≤ F (b * x) := by
    rcases le_or_gt 0 x with h | h
    · have he : b * x = 1 := by
        dsimp [b]
        rw [abs_of_nonneg h, inv_mul_cancel₀]
        simpa only [abs_of_nonneg h] using hpos.ne'
      simpa only [he] using hr
    · have he : b * x = -1 := by
        dsimp [b]
        rw [abs_of_neg h, inv_neg, neg_mul, inv_mul_cancel₀ h.ne]
      simpa only [he] using hl
  exact (le_div_iff₀ hpos).mp (by simpa only [b, div_eq_inv_mul] using hsign.trans hconv)

private theorem integrable_two_sided_exp {δ : ℝ} (hδ : 0 < δ) :
    Integrable (fun x : ℝ ↦ exp (-δ * |x|)) volume := by
  have hl : IntegrableOn (fun x : ℝ ↦ exp (-δ * |x|)) (Iic 0) := by
    apply (integrableOn_exp_mul_Iic hδ 0).congr
    filter_upwards [ae_restrict_mem measurableSet_Iic] with x hx
    rw [abs_of_nonpos hx, neg_mul_neg]
  have hr : IntegrableOn (fun x : ℝ ↦ exp (-δ * |x|)) (Ioi 0) := by
    apply (integrableOn_exp_mul_Ioi (neg_neg_of_pos hδ) 0).congr
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
    rw [abs_of_pos hx]
  simpa only [Iic_union_Ioi, integrableOn_univ] using hl.union hr

/-- A uniform positive loss at unit distance on both sides of a centered
convex potential supplies one integrable envelope. Once the pointwise
kernel limits are known, their normalizing integrals converge. -/
theorem normalizing_integral_limit {ι : Type*} {l : Filter ι}
    [l.IsCountablyGenerated] {U : ι → ℝ → ℝ} {g : ℝ → ℝ}
    {δ : ℝ} (hδ : 0 < δ)
    (hU : ∀ᶠ j in l, ConvexOn ℝ univ (U j) ∧ U j 0 = 0 ∧
      (∀ x, 0 ≤ U j x) ∧ δ ≤ U j (-1) ∧ δ ≤ U j 1)
    (hM : ∀ᶠ j in l, AEStronglyMeasurable (fun x ↦ exp (-U j x)) volume)
    (ht : ∀ᵐ x ∂volume, Tendsto (fun j ↦ exp (-U j x)) l (𝓝 (g x))) :
    Tendsto (fun j ↦ ∫ x, exp (-U j x)) l (𝓝 (∫ x, g x)) := by
  let b (x : ℝ) := exp δ * exp (-δ * |x|)
  refine tendsto_integral_filter_of_dominated_convergence b hM ?_
    ((integrable_two_sided_exp hδ).const_mul _) ht
  filter_upwards [hU] with j hj
  apply ae_of_all
  intro x
  rw [Real.norm_eq_abs, abs_of_pos (exp_pos _)]
  dsimp [b]
  rw [← exp_add]
  apply exp_le_exp.mpr
  by_cases hx : 1 ≤ |x|
  · have h := convex_tail_lower hj.1 hj.2.1 hj.2.2.2.1 hj.2.2.2.2 hx
    linarith only [h, hδ]
  · have h := mul_le_mul_of_nonneg_left (le_of_not_ge hx) hδ.le
    linarith only [h, hj.2.2.1 x]

end UnivariateML.GB2CCurvature
end
