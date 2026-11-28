module

public import UnivariateML.Family.Beta
public import Mathlib.Analysis.Convex.Function
public import Mathlib.Analysis.Convex.SpecificFunctions.Basic
public import Mathlib.Analysis.SpecialFunctions.Log.Basic
public import Mathlib.MeasureTheory.Function.JacobianOneDim
public import Mathlib.MeasureTheory.Measure.Lebesgue.Basic

import Mathlib.Tactic

/-!
# Normalized densities and concentration

A normalized log-concave density with diverging value at a site puts
vanishing probability outside any fixed-radius neighborhood of the site.
-/

@[expose] public section

open Set Real MeasureTheory

namespace UnivariateML.GB3Concentration

noncomputable def poweredBetaLogDensity (p q a y : ℝ) : ℝ :=
  log a - Beta.logBeta (p, q) - p * a * y + (q - 1) * log (1 - exp (-(a*y)))

private theorem kernel_integral {p q : ℝ} (hp : 0 < p) (hq : 0 < q) :
    let f := fun z : ℝ ↦ z ^ (p - 1) * (1 - z) ^ (q - 1)
    IntegrableOn f (Ioo 0 1) ∧ (∫ z in Ioo (0 : ℝ) 1, f z) = Beta.normalizer (p, q) := by
  intro f
  let g := fun z : ℝ ↦ (z : ℂ) ^ ((p : ℂ) - 1) * (1 - (z : ℂ)) ^ ((q : ℂ) - 1)
  have he (z : ℝ) (hz : z ∈ Ioo (0 : ℝ) 1) : (f z : ℂ) = g z := by
    dsimp [f, g]
    rw [Complex.ofReal_mul, Complex.ofReal_cpow hz.1.le,
      Complex.ofReal_cpow (sub_nonneg.mpr hz.2.le)]
    push_cast
    rfl
  have hg := Complex.betaIntegral_convergent
    (show 0 < (p : ℂ).re from hp) (show 0 < (q : ℂ).re from hq)
  refine ⟨(Integrable.iff_ofReal (𝕜 := ℂ)).mpr ((hg.1.mono_set Ioo_subset_Ioc_self).congr
      ((ae_restrict_mem measurableSet_Ioo).mono fun z hz ↦ (he z hz).symm)), ?_⟩
  rw [← integral_Ioc_eq_integral_Ioo, ← intervalIntegral.integral_of_le zero_le_one]
  apply Complex.ofReal_injective
  rw [← intervalIntegral.integral_ofReal]
  calc
    _ = Complex.betaIntegral p q :=
      intervalIntegral.integral_congr_Ioo_of_le zero_le_one he
    _ = _ := by
      rw [Complex.betaIntegral_eq_Gamma_mul_div _ _
        (show 0 < (p : ℂ).re from hp) (show 0 < (q : ℂ).re from hq)]
      rw [← Complex.ofReal_add]
      simp only [Beta.normalizer, Complex.Gamma_ofReal, Complex.ofReal_div, Complex.ofReal_mul]

theorem powered_beta_normalized {p q a : ℝ} (hp : 0 < p) (hq : 0 < q) (ha : 0 < a) :
    let f := fun y ↦ exp (poweredBetaLogDensity p q a y)
    IntegrableOn f (Ioi 0) ∧ (∫ y in Ioi (0 : ℝ), f y) = 1 := by
  intro f
  let u (y : ℝ) := exp (-(a * y))
  let B := Beta.normalizer (p, q)
  let K (z : ℝ) := z ^ (p - 1) * (1 - z) ^ (q - 1)
  have hB : 0 < B := div_pos (mul_pos (Gamma_pos_of_pos hp) (Gamma_pos_of_pos hq))
    (Gamma_pos_of_pos (add_pos hp hq))
  have hder (y : ℝ) : HasDerivWithinAt u (-a * u y) (Ioi 0) y := by
    apply HasDerivAt.hasDerivWithinAt
    exact (((hasDerivAt_id y).const_mul a).neg.exp).congr_deriv (by simp [u, mul_comm])
  have hu (y : ℝ) (hy : y ∈ Ioi 0) : u y ∈ Ioo (0 : ℝ) 1 :=
    ⟨exp_pos _, exp_lt_one_iff.mpr (neg_neg_of_pos (mul_pos ha hy))⟩
  have hinj : InjOn u (Ioi 0) := by
    intro x _ y _ h
    exact mul_left_cancel₀ ha.ne' (neg_injective (Real.exp_injective h))
  have hImage : u '' Ioi 0 = Ioo 0 1 := by
    ext z
    constructor
    · rintro ⟨y, hy, rfl⟩
      exact hu _ hy
    · intro hz
      refine ⟨-log z / a, div_pos (neg_pos.mpr (log_neg hz.1 hz.2)) ha, ?_⟩
      unfold u
      rw [show -(a * (-log z / a)) = log z by field_simp]
      exact exp_log hz.1
  have hid (y : ℝ) (hy : y ∈ Ioi 0) : |(-a * u y)| • (B⁻¹ * K (u y)) = f y := by
    have h₁ := (hu y hy).1
    have h₂ : 0 < 1 - u y := sub_pos.mpr (hu y hy).2
    rw [neg_mul, abs_neg, abs_of_pos (mul_pos ha h₁), smul_eq_mul]
    dsimp [K, f, poweredBetaLogDensity]
    change a * u y * (B⁻¹ * (u y ^ (p - 1) * (1 - u y) ^ (q - 1))) =
      exp (log a - log B - p * a * y + (q - 1) * log (1 - u y))
    rw [rpow_def_of_pos h₁, rpow_def_of_pos h₂, exp_add, exp_sub, exp_sub,
      exp_log ha, exp_log hB]
    rw [show p * a * y = -(log (u y) + log (u y) * (p - 1)) by
      dsimp [u]
      rw [log_exp]
      ring, exp_neg, div_inv_eq_mul, exp_add, exp_log h₁]
    rw [mul_comm (q - 1)]
    ring
  have hchange := integrableOn_image_iff_integrableOn_abs_deriv_smul
    (measurableSet_Ioi (a := (0 : ℝ))) (fun y _ ↦ hder y) hinj (fun z ↦ B⁻¹ * K z)
  rw [hImage] at hchange
  have hk := kernel_integral hp hq
  refine ⟨(hchange.mp (hk.1.const_mul B⁻¹)).congr
    ((ae_restrict_mem measurableSet_Ioi).mono fun y hy ↦ hid y hy), ?_⟩
  have h := integral_image_eq_integral_abs_deriv_smul
    (measurableSet_Ioi (a := (0 : ℝ))) (fun y _ ↦ hder y) hinj (fun z ↦ B⁻¹ * K z)
  rw [hImage, integral_const_mul, hk.2, inv_mul_cancel₀ hB.ne'] at h
  exact ((integral_congr_ae ((ae_restrict_mem measurableSet_Ioi).mono
    fun y hy ↦ hid y hy)).symm.trans h.symm)

theorem powered_beta_log_concave {p q a : ℝ} (hq : 1 ≤ q) (ha : 0 < a) :
    ConcaveOn ℝ (Ioi 0) (poweredBetaLogDensity p q a) := by
  refine ⟨convex_Ioi _, ?_⟩
  intro x hx y hy b c hb hc hbc
  change 0 < x at hx
  change 0 < y at hy
  have hu (z : ℝ) (hz : 0 < z) : 0 < 1 - exp (-(a*z)) :=
    sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos (mul_pos ha hz)))
  have hm : 0 < b * x + c * y := by
    rcases hb.lt_or_eq with hb' | hb'
    · exact add_pos_of_pos_of_nonneg (mul_pos hb' hx) (mul_nonneg hc hy.le)
    · rw [← hb', zero_mul, zero_add]
      exact mul_pos (by linarith) hy
  have hE := convexOn_exp.2 (mem_univ (-(a*x))) (mem_univ (-(a*y))) hb hc hbc
  change exp (b * -(a*x) + c * -(a*y)) ≤ b * exp (-(a*x)) + c * exp (-(a*y)) at hE
  rw [show b * -(a*x) + c * -(a*y) = -(a * (b*x+c*y)) by ring] at hE
  have hJ := strictConcaveOn_log_Ioi.concaveOn.2 (hu x hx) (hu y hy) hb hc hbc
  change b * log (1 - exp (-(a*x))) + c * log (1 - exp (-(a*y))) ≤
    log (b * (1 - exp (-(a*x))) + c * (1 - exp (-(a*y)))) at hJ
  have hpos : 0 < b * (1 - exp (-(a*x))) + c * (1 - exp (-(a*y))) := by
    rcases hb.lt_or_eq with hb' | hb'
    · exact add_pos_of_pos_of_nonneg (mul_pos hb' (hu x hx)) (mul_nonneg hc (hu y hy).le)
    · rw [← hb', zero_mul, zero_add]
      exact mul_pos (by linarith) (hu y hy)
  have hU := log_le_log hpos
    (show b * (1 - exp (-(a*x))) + c * (1 - exp (-(a*y))) ≤
      1 - exp (-(a*(b*x+c*y))) by linarith)
  have hh := mul_le_mul_of_nonneg_left (hJ.trans hU) (sub_nonneg.mpr hq)
  simp only [poweredBetaLogDensity, smul_eq_mul]
  calc
    _ = (b + c) * (log a - Beta.logBeta (p, q)) - p * a * (b*x+c*y) +
        (q - 1) * (b * log (1 - exp (-(a*x))) + c * log (1 - exp (-(a*y)))) := by ring
    _ ≤ _ := by rw [hbc, one_mul]; linarith only [hh]

private theorem interval_bound {D : Set ℝ} {f : ℝ → ℝ} {x y : ℝ}
    (hc : ConcaveOn ℝ D f) (hx : x ∈ D) (hy : y ∈ D)
    (hi : IntegrableOn (fun z ↦ exp (f z)) D) (hI : (∫ z in D, exp (f z)) = 1) :
    |y - x| * min (exp (f x)) (exp (f y)) ≤ 1 := by
  let S := Icc (min x y) (max x y)
  have hS : S ⊆ D := by
    rcases le_total x y with h | h
    · simpa [S, min_eq_left h, max_eq_right h] using hc.1.ordConnected.out hx hy
    · simpa [S, min_eq_right h, max_eq_left h] using hc.1.ordConnected.out hy hx
  have hpoint (z : ℝ) (hz : z ∈ S) : min (exp (f x)) (exp (f y)) ≤ exp (f z) := by
    by_cases he : x = y
    · subst y
      have : z = x := by simpa [S] using hz
      simp [this]
    let u := (z - x) / (y - x)
    have hu : 0 ≤ u ∧ u ≤ 1 := by
      rcases lt_or_gt_of_ne he with h | h
      · have hz' : x ≤ z ∧ z ≤ y := by simpa [S, min_eq_left h.le, max_eq_right h.le] using hz
        exact ⟨div_nonneg (sub_nonneg.mpr hz'.1) (sub_nonneg.mpr h.le),
          (div_le_iff₀ (sub_pos.mpr h)).mpr (by linarith [hz'.2])⟩
      · have hz' : y ≤ z ∧ z ≤ x := by simpa [S, min_eq_right h.le, max_eq_left h.le] using hz
        exact ⟨div_nonneg_of_nonpos (sub_nonpos.mpr hz'.2) (sub_nonpos.mpr h.le),
          (div_le_iff_of_neg (sub_neg.mpr h)).mpr (by linarith [hz'.1])⟩
    have he' : (1 - u) * x + u * y = z := by
      dsimp [u]
      field_simp [sub_ne_zero.mpr (Ne.symm he)]
      ring
    have h := hc.2 hx hy (sub_nonneg.mpr hu.2) hu.1 (by ring : 1 - u + u = 1)
    change (1 - u) * f x + u * f y ≤ f ((1 - u) * x + u * y) at h
    rw [he'] at h
    have h₁ := mul_le_mul_of_nonneg_left (min_le_left (f x) (f y)) (sub_nonneg.mpr hu.2)
    have h₂ := mul_le_mul_of_nonneg_left (min_le_right (f x) (f y)) hu.1
    have hl : min (f x) (f y) ≤ f z := by nlinarith only [h, h₁, h₂]
    rcases le_total (f x) (f y) with hd | hd
    · simpa [min_eq_left hd, min_eq_left (exp_le_exp.mpr hd)] using exp_le_exp.mpr hl
    · simpa [min_eq_right hd, min_eq_right (exp_le_exp.mpr hd)] using exp_le_exp.mpr hl
  have hle := setIntegral_mono_on (μ := volume)
    (integrableOn_const (by simp [S] : volume S ≠ ⊤)) (hi.mono_set hS)
    measurableSet_Icc hpoint
  have hle' := hle.trans (setIntegral_mono_set hi
    (ae_of_all _ fun z ↦ (exp_pos (f z)).le) (ae_of_all _ hS))
  rw [setIntegral_const, measureReal_def, volume_Icc,
    ENNReal.toReal_ofReal (sub_nonneg.mpr (le_trans (min_le_left _ _) (le_max_left _ _))),
    max_sub_min_eq_abs, smul_eq_mul, hI] at hle'
  exact hle'

/-- A high density at any site of a normalized log-concave density
forces quantitative concentration around that site. -/
theorem tail_bound {D : Set ℝ} (hD : MeasurableSet D) {f : ℝ → ℝ} {x ε : ℝ}
    (hc : ConcaveOn ℝ D f) (hx : x ∈ D) (hε : 0 < ε)
    (hi : IntegrableOn (fun z ↦ exp (f z)) D) (hI : (∫ z in D, exp (f z)) = 1)
    (hH : ε⁻¹ < exp (f x)) :
    (∫ z in D ∩ {z | ε ≤ |z - x|}, exp (f z)) ≤
      2 / exp ((f x + log ε) / 2) := by
  let S := D ∩ {z | ε ≤ |z - x|}
  let m (z : ℝ) := (x + z) / 2
  let H := exp ((f x + log ε) / 2)
  have hS : MeasurableSet S := hD.inter (isClosed_le continuous_const
    (continuous_id.sub continuous_const).abs).measurableSet
  have hA : ∀ z ∈ S, exp (f z) ≤ ε⁻¹ := by
    intro z hz
    have h := interval_bound hc hx hz.1 hi hI
    have hl : ε * min (exp (f x)) (exp (f z)) ≤ 1 :=
      (mul_le_mul_of_nonneg_right hz.2 (le_min (exp_pos _).le (exp_pos _).le)).trans h
    have hle : min (exp (f x)) (exp (f z)) ≤ ε⁻¹ := by
      rw [← one_div, le_div_iff₀ hε]
      simpa only [mul_comm] using hl
    exact (min_le_iff.mp hle).resolve_left hH.not_ge
  have hs (z : ℝ) (hz : z ∈ D) : m z ∈ D := by
    have hh := hc.1 hx hz (by norm_num : 0 ≤ (1/2 : ℝ)) (by norm_num : 0 ≤ (1/2 : ℝ))
      (by norm_num : (1/2 : ℝ) + 1/2 = 1)
    change (1/2)*x+(1/2)*z ∈ D at hh
    convert hh using 1
    dsimp [m]
    ring
  have hpoint (z : ℝ) (hz : z ∈ S) : H * exp (f z) ≤ exp (f (m z)) := by
    have h := hc.2 hx hz.1 (by norm_num : 0 ≤ (1/2 : ℝ)) (by norm_num : 0 ≤ (1/2 : ℝ))
      (by norm_num : (1/2 : ℝ) + 1/2 = 1)
    change 1/2 * f x + 1/2 * f z ≤ f (1/2*x + 1/2*z) at h
    rw [show 1/2*x + 1/2*z = m z by dsimp [m]; ring] at h
    have hz' := log_le_log (exp_pos _) (hA z hz)
    rw [log_exp, log_inv] at hz'
    change exp ((f x + log ε) / 2) * _ ≤ _
    rw [← exp_add]
    exact exp_le_exp.mpr (by linarith)
  have hder (z : ℝ) : HasDerivWithinAt m (1/2) S z := by
    apply HasDerivAt.hasDerivWithinAt
    simpa [m] using ((hasDerivAt_id z).const_add x).div_const (2 : ℝ)
  have hinj : InjOn m S := by
    intro z _ w _ hz
    dsimp [m] at hz
    linarith
  let g := fun z ↦ exp (f z)
  have hsub : m '' S ⊆ D := by
    rintro _ ⟨z,hz,rfl⟩
    exact hs z hz.1
  have hchange := integrableOn_image_iff_integrableOn_abs_deriv_smul hS (fun z _ ↦ hder z) hinj g
  have hchange' := integral_image_eq_integral_abs_deriv_smul hS (fun z _ ↦ hder z) hinj g
  simp only [abs_of_nonneg (by norm_num : 0 ≤ (1/2 : ℝ)), smul_eq_mul] at hchange hchange'
  have hle := setIntegral_mono_on (μ := volume)
    ((hi.mono_set inter_subset_left).const_mul (H / 2)) (hchange.mp (hi.mono_set hsub)) hS
    (fun z hz ↦ by
      dsimp [g]
      linarith only [hpoint z hz])
  rw [integral_const_mul, ← hchange'] at hle
  have hb := hle.trans ((setIntegral_mono_set hi (ae_of_all _ fun _ ↦ (exp_pos _).le)
    (ae_of_all _ hsub)).trans_eq hI)
  apply (le_div_iff₀ (exp_pos _)).mpr
  change (∫ z in S, exp (f z)) * H ≤ 2
  linarith only [hb]

end UnivariateML.GB3Concentration

end
